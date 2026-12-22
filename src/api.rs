use anyhow::{Context, Result, bail, ensure};
use curlman_core::{
    dsl,
    flow::{self, Flow},
    store::{self, Data},
    transfer,
};
use serde_json::{Value as V, json};
use std::{
    io::{self, BufRead},
    sync::atomic::AtomicBool,
};
fn field<'a>(a: &'a V, k: &str) -> Result<&'a str> {
    a[k].as_str().with_context(|| format!("missing {k}"))
}
fn import(d: &mut Data, a: &V, by: &str) -> Result<()> {
    let doc: V = serde_yaml::from_str(field(a, "document")?)?;
    let collection = field(a, "collection")?;
    let base = doc["servers"][0]["url"]
        .as_str()
        .filter(|url| url.starts_with("https://") || url.starts_with("http://"))
        .unwrap_or("${BASE_URL}");
    let before = d.next;
    for (path, item) in doc["paths"].as_object().context("expected OpenAPI paths")? {
        for m in [
            "get", "post", "put", "patch", "head", "delete", "options", "trace",
        ] {
            let op = &item[m];
            if !op.is_object() {
                continue;
            }
            let mut headers = String::new();
            let mut url = format!("{}{}", base.trim_end_matches('/'), path);
            for param in [item, op]
                .iter()
                .flat_map(|x| x["parameters"].as_array().into_iter().flatten())
            {
                if let Some(k) = param["name"].as_str() {
                    if param["in"] == "header" && param["required"] == true {
                        ensure!(
                            k.bytes()
                                .all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_'),
                            "invalid header name"
                        );
                        let var = k.replace('-', "_").to_ascii_uppercase();
                        d.keys.insert(var.clone());
                        headers.push_str(&format!(" -H '{k}: ${{{var}}}'"));
                    }
                    if param["in"] == "query" && param["required"] == true {
                        url.push(if url.contains('?') { '&' } else { '?' });
                        url.push_str(&format!("{k}={{{k}}}"))
                    }
                }
            }
            let mut target = String::new();
            for (i, s) in url.split('{').enumerate() {
                if i == 0 {
                    target.push_str(s);
                    continue;
                }
                let (k, tail) = s.split_once('}').context("invalid URL template")?;
                ensure!(dsl::key(k), "invalid parameter {k}");
                d.keys.insert(k.into());
                if !target.ends_with('$') {
                    target.push('$')
                }
                target.push_str(&format!("{{{k}}}{tail}"));
            }
            let title = format!("{} {path}", m.to_uppercase());
            let mut source = format!(
                "curl -X {} '{}'",
                m.to_uppercase(),
                target.replace('\'', "'\"'\"'")
            );
            source.push_str(&headers);
            let body = &op["requestBody"]["content"]["application/json"];
            if body.is_object() {
                let ex = body
                    .get("example")
                    .or_else(|| body["schema"].get("example"))
                    .cloned()
                    .unwrap_or(json!({}));
                source.push_str(&format!(
                    " --json '{}'",
                    ex.to_string().replace('\'', "'\"'\"'")
                ))
            }
            d.add(
                collection,
                op["summary"].as_str().unwrap_or(&title),
                &source,
                by,
            );
        }
    }
    ensure!(before != d.next, "no operations");
    Ok(())
}
fn allowed(name: &str) -> bool {
    std::env::var(format!("CURLMAN_ALLOW_{name}")).as_deref() == Ok("1")
}
fn tool(name: &str, description: &str, properties: V, required: &[&str]) -> V {
    json!({
        "name": name,
        "description": description,
        "inputSchema": {
            "type": "object", "properties": properties, "required": required,
            "additionalProperties": false
        }
    })
}

fn flow_tools() -> Vec<V> {
    let id = json!({"type": "integer", "minimum": 1, "description": "Saved flow ID"});
    let id_only = json!({"id": id});
    let settings = json!({
        "name": {"type": "string", "minLength": 1},
        "steps": {
            "type": "array", "minItems": 1,
            "description": "Ordered steps. All requests in the same step run in parallel.",
            "items": {
                "type": "object",
                "properties": {
                    "requests": {"type": "array", "minItems": 1, "items": {"type": "integer", "minimum": 1},
                        "description": "Saved request IDs. An ID may appear more than once."},
                    "continue_on_error": {"type": "boolean", "default": false}
                },
                "required": ["requests"], "additionalProperties": false
            }
        },
        "environment": {"type": ["string", "null"], "description": "Pinned environment name, or null to use the active environment"},
        "local_only": {"type": "boolean", "default": false, "description": "Keep assignments within the current iteration"},
        "iterations": {"type": "integer", "minimum": 1, "default": 1},
        "concurrency": {"type": "integer", "minimum": 1, "default": 1, "description": "Maximum simultaneous iterations"}
    });
    let mut with_id = settings.clone();
    with_id["id"] = id.clone();
    let mut tools = vec![
        tool(
            "list_flows",
            "List saved flows and flow deletion requests",
            json!({}),
            &[],
        ),
        tool(
            "get_flow",
            "Get a saved flow by ID",
            id_only.clone(),
            &["id"],
        ),
        tool(
            "create_flow",
            "Save an ordered flow of requests",
            settings,
            &["name", "steps"],
        ),
        tool(
            "update_flow",
            "Update the supplied fields of a saved flow",
            with_id.clone(),
            &["id"],
        ),
        tool(
            "validate_flow",
            "Validate a saved or draft flow and report conflicts. With an ID, apply any supplied fields for validation only.",
            with_id,
            &[],
        ),
        tool(
            "delete_flow",
            "Request user approval to delete a saved flow",
            id_only.clone(),
            &["id"],
        ),
    ];
    if allowed("EXECUTE") {
        tools.push(tool(
            "run_flow",
            "Run a saved flow and return status metadata",
            id_only,
            &["id"],
        ));
    }
    if allowed("HISTORY") {
        tools.push(tool(
            "flow_history",
            "List recent flow runs grouped by run and step",
            json!({}),
            &[],
        ));
    }
    tools
}

fn saved_flow(d: &Data, id: u64) -> Result<&Flow> {
    d.flows.iter().find(|f| f.id == id).context("unknown flow")
}

fn flow_settings(a: &V, mut flow: Flow) -> Result<Flow> {
    if a.get("name").is_some() {
        flow.name = field(a, "name")?.trim().into();
    }
    if let Some(steps) = a.get("steps") {
        flow.steps = serde_json::from_value(steps.clone()).context("invalid flow steps")?;
    }
    if let Some(environment) = a.get("environment") {
        flow.environment =
            serde_json::from_value(environment.clone()).context("invalid environment")?;
    }
    if let Some(local_only) = a.get("local_only") {
        flow.local_only = local_only.as_bool().context("invalid local_only")?;
    }
    if let Some(iterations) = a.get("iterations") {
        flow.iterations =
            serde_json::from_value(iterations.clone()).context("invalid iterations")?;
    }
    if let Some(concurrency) = a.get("concurrency") {
        flow.concurrency =
            serde_json::from_value(concurrency.clone()).context("invalid concurrency")?;
    }
    Ok(flow)
}

fn call_flow(name: &str, a: &V) -> Result<V> {
    let parse_id = || {
        a["id"]
            .as_u64()
            .filter(|id| *id > 0)
            .context("a positive flow ID is required")
    };
    match name {
        "list_flows" => {
            let d = store::read()?;
            Ok(json!({"flows": d.flows, "pending_deletions": d.pending_flow_deletions}))
        }
        "get_flow" => Ok(json!(saved_flow(&store::read()?, parse_id()?)?)),
        "validate_flow" => {
            let d = store::read()?;
            let base = if a.get("id").is_some() {
                saved_flow(&d, parse_id()?)?.clone()
            } else {
                Flow::default()
            };
            let flow = flow_settings(a, base)?;
            let warnings = flow::validate(&flow, &d)?;
            Ok(json!({"valid": true, "warnings": warnings}))
        }
        "create_flow" | "update_flow" => {
            let mut id = if name == "update_flow" {
                parse_id()?
            } else {
                0
            };
            let mut warnings = Vec::new();
            let d = store::change(|d| {
                let base = if id == 0 {
                    Flow::default()
                } else {
                    saved_flow(d, id)?.clone()
                };
                let flow = flow_settings(a, base)?;
                warnings = flow::validate(&flow, d)?;
                if id == 0 {
                    id = d.add_flow(flow);
                } else if let Some(saved) = d.flows.iter_mut().find(|f| f.id == id) {
                    *saved = flow;
                }
                Ok(())
            })?;
            Ok(json!({"flow": saved_flow(&d, id)?, "warnings": warnings}))
        }
        "delete_flow" => {
            let id = parse_id()?;
            store::change(|d| {
                saved_flow(d, id)?;
                d.pending_flow_deletions.insert(id);
                Ok(())
            })?;
            Ok(json!({"id": id, "pending": true}))
        }
        "run_flow" => {
            let d = store::read()?;
            let flow = saved_flow(&d, parse_id()?)?;
            let run = flow::run(flow, None, &AtomicBool::new(false), |_| {})?;
            Ok(json!(run.summary))
        }
        "flow_history" => Ok(json!(store::read()?.flow_history)),
        _ => bail!("unknown operation"),
    }
}

fn tools() -> Vec<V> {
    let mut list = vec![];
    for (name, desc, params) in [
        ("list", "List collections and requests", ""),
        (
            "create",
            "Create a request in a flat collection",
            "collection name source",
        ),
        ("update", "Update a request by ID", "id name source"),
        ("validate", "Parse curl and jq pipeline syntax", "source"),
        ("define", "Declare a variable without a value", "key"),
        (
            "import",
            "Import OpenAPI JSON or YAML",
            "collection document",
        ),
        (
            "execute",
            "Run a request using the active environment",
            "id",
        ),
        ("history", "List recent transfers", ""),
        (
            "delete",
            "Request user approval to delete a collection",
            "collection",
        ),
    ] {
        if matches!(name, "execute" | "history") && !allowed(&name.to_uppercase()) {
            continue;
        }
        let mut props = json!({});
        let keys = params.split_whitespace().collect::<Vec<_>>();
        for k in &keys {
            props[k] = json!({"type":if *k=="id"{"integer"}else{"string"}})
        }
        list.push(tool(name, desc, props, &keys));
    }
    list.extend(flow_tools());
    list
}
pub fn call(name: &str, a: &V, by: &str) -> Result<V> {
    ensure!(
        tools().iter().any(|t| t["name"] == name),
        "unknown or disabled operation"
    );
    if name.ends_with("_flow") || matches!(name, "list_flows" | "flow_history") {
        return call_flow(name, a);
    }
    let id = a["id"].as_u64().unwrap_or(0);
    match name {
        "validate" => {
            let p = dsl::parse(field(a, "source")?, None)?;
            curlman_core::validate(&p)?;
            return Ok(json!({"urls":p.urls,"filters":p.filters,"warnings":p.warnings}));
        }
        "history" => return Ok(json!(store::read()?.history)),
        "execute" => {
            let d = store::read()?;
            let r = d
                .requests
                .iter()
                .find(|r| r.id == id)
                .context("unknown request")?;
            let result = transfer::run(r, &d.active, &AtomicBool::new(false))?;
            return Ok(json!({"status":result.status,"ms":result.total}));
        }
        _ => {}
    }
    let d = if name == "list" {
        store::read()?
    } else {
        store::change(|d| {
            match name {
                "create" => {
                    d.add(
                        field(a, "collection")?,
                        field(a, "name")?,
                        field(a, "source")?,
                        by,
                    );
                }
                "update" => {
                    let r = d
                        .requests
                        .iter_mut()
                        .find(|r| r.id == id)
                        .context("unknown request")?;
                    r.name = field(a, "name")?.into();
                    r.source = field(a, "source")?.into()
                }
                "define" => {
                    let k = field(a, "key")?;
                    ensure!(dsl::key(k), "invalid key");
                    d.keys.insert(k.into());
                }
                "import" => import(d, a, by)?,
                "delete" => {
                    let group = field(a, "collection")?;
                    ensure!(
                        d.requests.iter().any(|r| r.collection == group),
                        "unknown collection"
                    );
                    d.delete_requests.insert(group.into());
                }
                _ => bail!("unknown operation"),
            }
            Ok(())
        })?
    };
    Ok(json!({"requests":d.requests,"keys":d.keys,"pending_deletions":d.delete_requests}))
}
pub fn mcp() -> Result<()> {
    for line in io::stdin().lock().lines() {
        let Ok(msg) = serde_json::from_str::<V>(&line?) else {
            continue;
        };
        let Some(id) = msg.get("id") else { continue };
        let p = &msg["params"];
        let result = match msg["method"].as_str().unwrap_or("") {
            "initialize" => {
                json!({"protocolVersion":"2025-06-18","capabilities":{"tools":{}},"serverInfo":{"name":"curlman","version":env!("CARGO_PKG_VERSION")}})
            }
            "ping" => json!({}),
            "tools/list" => json!({"tools":tools()}),
            "tools/call" => {
                let result = call(p["name"].as_str().unwrap_or(""), &p["arguments"], "mcp");
                json!({"isError":result.is_err(),"content":[{"type":"text","text":match result{Ok(v)=>v.to_string(),Err(e)=>e.to_string()}}]})
            }
            _ => {
                println!(
                    "{}",
                    json!({"jsonrpc":"2.0","id":id,"error":{"code":-32601,"message":"unknown method"}})
                );
                continue;
            }
        };
        println!("{}", json!({"jsonrpc":"2.0","id":id,"result":result}));
    }
    Ok(())
}
pub fn serve() -> Result<()> {
    let token = std::env::var("CURLMAN_API_TOKEN").context("set CURLMAN_API_TOKEN")?;
    ensure!(!token.is_empty(), "empty token");
    let server = tiny_http::Server::http("127.0.0.1:7319").map_err(|e| anyhow::anyhow!("{e}"))?;
    for mut req in server.incoming_requests() {
        let (code, v) = if !req.headers().iter().any(|h| {
            h.field.equiv("Authorization") && h.value.as_str() == format!("Bearer {token}")
        }) {
            (401, json!("Unauthorized"))
        } else if req.url() == "/openapi.json" {
            let mut paths = json!({});
            for tool in tools() {
                paths[format!("/{}", tool["name"].as_str().unwrap())] = json!({"post":{"operationId":tool["name"],"description":tool["description"],"requestBody":{"content":{"application/json":{"schema":tool["inputSchema"]}}},"responses":{"200":{"description":"Result"}}}})
            }
            (
                200,
                json!({"openapi":"3.1.0","info":{"title":"Curlman","version":"1"},"paths":paths,"components":{"securitySchemes":{"token":{"type":"http","scheme":"bearer"}}},"security":[{"token":[]}]}),
            )
        } else if req.method() != &tiny_http::Method::Post {
            (405, json!("POST required"))
        } else {
            let args: Result<V, _> =
                serde_json::from_reader(std::io::Read::take(req.as_reader(), 8_388_608));
            match args
                .map_err(anyhow::Error::from)
                .and_then(|a| call(req.url().trim_start_matches('/'), &a, "http server"))
            {
                Ok(v) => (200, v),
                Err(e) => (400, json!({"error":e.to_string()})),
            }
        };
        let _ = req.respond(
            tiny_http::Response::from_string(v.to_string())
                .with_status_code(code)
                .with_header(
                    tiny_http::Header::from_bytes("Content-Type", "application/json").unwrap(),
                ),
        );
    }
    Ok(())
}
