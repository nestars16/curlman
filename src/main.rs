mod api;
mod ui;
mod vim;
use anyhow::{Context, Result, bail, ensure};
use curlman_core::{
    flow::{self, Flow, Outcome},
    store, transfer,
};
use std::sync::atomic::AtomicBool;

fn find_flow<'a>(flows: &'a [Flow], key: &str) -> Result<&'a Flow> {
    if let Ok(id) = key.parse::<u64>()
        && let Some(flow) = flows.iter().find(|f| f.id == id)
    {
        return Ok(flow);
    }
    let mut named = flows.iter().filter(|f| f.name == key);
    let flow = named.next().context("unknown flow")?;
    ensure!(
        named.next().is_none(),
        "flow name is ambiguous · use its ID"
    );
    Ok(flow)
}

fn flow_command(mut args: impl Iterator<Item = String>) -> Result<()> {
    let usage = "usage: curlman flow list | curlman flow run NAME_OR_ID [--env X] [--iterations N] [--concurrency N] [--json]";
    match args.next().as_deref() {
        Some("list") => {
            ensure!(args.next().is_none(), "{usage}");
            for flow in store::read()?.flows {
                println!("{}	{}	{} steps", flow.id, flow.name, flow.steps.len());
            }
        }
        Some("run") => {
            let key = args.next().context(usage)?;
            let data = store::read()?;
            let mut flow = find_flow(&data.flows, &key)?.clone();
            let mut json = false;
            while let Some(flag) = args.next() {
                match flag.as_str() {
                    "--env" => {
                        let name = args.next().context("--env requires a name")?;
                        ensure!(!name.trim().is_empty(), "--env requires a name");
                        flow.environment = Some(name);
                    }
                    "--iterations" | "--concurrency" => {
                        let count = args
                            .next()
                            .with_context(|| format!("{flag} requires a positive integer"))?
                            .parse::<usize>()
                            .with_context(|| format!("{flag} requires a positive integer"))?;
                        ensure!(count > 0, "{flag} requires a positive integer");
                        if flag == "--iterations" {
                            flow.iterations = count;
                        } else {
                            flow.concurrency = count;
                        }
                    }
                    "--json" => json = true,
                    _ => bail!(
                        "unknown flow option {flag}
{usage}"
                    ),
                }
            }
            let summary = flow::run(&flow, None, &AtomicBool::new(false), |_| {})?.summary;
            if json {
                println!("{}", serde_json::to_string(&summary)?);
            } else {
                println!(
                    "{} · {:?} · {} succeeded, {} failed, {} cancelled · {:.0} ms",
                    summary.flow_name,
                    summary.outcome,
                    summary.stats.succeeded,
                    summary.stats.failed,
                    summary.stats.cancelled,
                    summary.elapsed_ms
                );
                for occurrence in &summary.occurrences {
                    let id = occurrence.id;
                    let status = occurrence
                        .status
                        .map_or(String::new(), |code| format!(" · {code}"));
                    println!(
                        "Iteration {} · step {}.{} · {} / {} · {:?}{status} · {:.0} ms",
                        id.iteration + 1,
                        id.step + 1,
                        id.position + 1,
                        occurrence.collection,
                        occurrence.name,
                        occurrence.outcome,
                        occurrence.elapsed_ms
                    );
                }
                for warning in &summary.warnings {
                    eprintln!("Warning: {warning}");
                }
            }
            ensure!(
                summary.outcome == Outcome::Succeeded,
                "flow did not succeed"
            );
        }
        _ => bail!("{usage}"),
    }
    Ok(())
}
fn main() -> Result<()> {
    let mut args = std::env::args().skip(1);
    match args.next().as_deref() {
        Some("serve") => api::serve(),
        Some("mcp") => api::mcp(),
        Some("flow") => flow_command(args),
        Some("run") => {
            let id = args.next().context("run requires one request ID")?;
            ensure!(
                args.next().is_none(),
                "run accepts one request ID. Use curlman flow run for grouped requests."
            );
            let d = store::read()?;
            let r = d
                .requests
                .iter()
                .find(|r| r.id.to_string() == id)
                .context("unknown request")?;
            let result = transfer::run(r, &d.active, &AtomicBool::new(false))?;
            println!("{}", result.output);
            eprintln!("{}  {:.2} ms", result.status, result.total);
            for line in result
                .diagnostics
                .lines()
                .filter(|x| x.starts_with("Warning:") || x.starts_with("jq error"))
            {
                eprintln!("{line}");
            }
            ensure!(
                result.filter_error.is_none() && result.status < 400,
                "request failed"
            );
            Ok(())
        }
        Some("list") => {
            println!(
                "{}",
                api::call("list", &serde_json::json!({}), "interface")?
            );
            Ok(())
        }
        Some("import") => {
            let file = args.next().context("provide an OpenAPI file")?;
            api::call(
                "import",
                &serde_json::json!({"collection":args.next().unwrap_or("OpenAPI".into()),"document":std::fs::read_to_string(file)?}),
                "interface",
            )?;
            Ok(())
        }
        _ => {
            #[cfg(target_os = "windows")]
            if std::env::var_os("RUNE_PAINT_KEEP").is_none() {
                // SAFETY: Setting an environment variable is safe on Windows.
                unsafe { std::env::set_var("RUNE_PAINT_KEEP", "0") };
            }
            ui::launch();
            Ok(())
        }
    }
}
