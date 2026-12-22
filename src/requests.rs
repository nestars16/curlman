use super::*;

#[derive(Default)]
pub(super) struct Summary {
    pub(super) method: String,
    pub(super) url: String,
    query: Vec<String>,
}

// Keep variable references literal. Building the list never looks up secrets or reads @files.
pub(super) fn summarize(source: &str) -> Summary {
    let Ok(plan) = curlman_core::dsl::parse(source, None) else {
        return Summary::default();
    };
    let url = plan.urls[0].split('#').next().unwrap_or_default();
    let (url, params) = url.split_once('?').unwrap_or((url, ""));
    let mut query: Vec<String> = params
        .split('&')
        .filter(|p| !p.is_empty())
        .map(String::from)
        .collect();
    let has = |flag: &str| plan.flags.iter().any(|(k, _)| k == flag);
    let mut method = None;
    let mut body = false;
    for (flag, value) in &plan.flags {
        match flag.as_str() {
            "request" => method = Some(value.as_str()),
            "url-query" => query.push(value.strip_prefix('+').unwrap_or(value).into()),
            "data" | "data-ascii" | "data-binary" | "data-raw" | "data-urlencode" | "json" => {
                body = true;
            }
            _ => {}
        }
    }
    let get = has("get");
    if get {
        for (flag, value) in &plan.flags {
            match flag.as_str() {
                "data-urlencode" | "json" => query.push(value.clone()),
                "data" | "data-binary" | "data-ascii" | "data-raw" => {
                    query.extend(value.split('&').map(String::from))
                }
                _ => {}
            }
        }
    }
    let method = method.unwrap_or_else(|| {
        if has("head") {
            "HEAD"
        } else if has("upload-file") {
            "PUT"
        } else if !get && (body || has("form") || has("form-string")) {
            "POST"
        } else {
            "GET"
        }
    });
    Summary {
        method: method.into(),
        url: url.into(),
        query,
    }
}

pub(super) fn method_color(name: &str) -> u32 {
    match name {
        "GET" => 0x9ee77a,
        "POST" => 0xf5a742,
        "DELETE" => 0xef6c6c,
        "PUT" | "PATCH" => 0x7699fe,
        _ => 0xc5b1ef,
    }
}

fn columns(method: El, url: El, query: El, status: El) -> El {
    row()
        .w_full()
        .h_full()
        .center_y()
        .gap(16.)
        .px(12.)
        .child(method.w(58.).truncate())
        .child(url.w(0.).grow(1.4).truncate_middle())
        .child(query.w(0.).grow(1.).truncate())
        .child(status.w(120.).truncate())
}

fn builder_columns(number: El, name: El, method: El, url: El) -> El {
    row()
        .w_full()
        .h_full()
        .center_y()
        .gap(12.)
        .px(12.)
        .child(number.w(66.).truncate())
        .child(name.w(0.).grow(1.).truncate())
        .child(method.w(54.).truncate())
        .child(url.w(0.).grow(1.2).truncate_middle())
}

fn pending_delete(group: &str) -> El {
    let k = kit();
    let mut prompt = row()
        .h(34.)
        .w_full()
        .gap(16.)
        .center_y()
        .px(12.)
        .fill(paint(0xef6c6c).alpha(0.08))
        .child(
            text(format!("An agent asked to delete the collection {group}"))
                .font(k.ty.text_small)
                .color(k.c.text_base)
                .grow(1.)
                .truncate(),
        );
    for (label, approve) in [("Keep", false), ("Delete", true)] {
        let name = group.to_owned();
        prompt = prompt.child(
            text(label)
                .font(k.ty.text_small_medium)
                .color(paint(if approve { 0xef6c6c } else { 0x9ee77a }))
                .role("button")
                .label(label)
                .focusable(true)
                .on_press(move |s: &mut State| {
                    if s.update(|d| d.review_delete(&name, approve))
                        && approve
                        && !s.d.requests.iter().any(|r| r.id == s.id)
                    {
                        s.select(0);
                    }
                }),
        );
    }
    prompt
}

pub(super) fn list(s: &State) -> El {
    let k = kit();
    let heading = |v: &'static str| text(v).font(k.ty.text_xsmall_medium).color(k.c.text_faint);
    let builder = s.builder.as_ref();
    let positions = builder.map(builder::Builder::positions);
    let header = row().h(30.).w_full().child(if builder.is_some() {
        builder_columns(
            heading("STEP"),
            heading("REQUEST"),
            heading("METHOD"),
            heading("URL"),
        )
    } else {
        columns(
            heading("METHOD"),
            heading("URL"),
            heading("QUERY"),
            heading("STATUS"),
        )
    });
    let mut rows = col().key("request-list").w_full();
    if builder.is_none() {
        for name in &s.d.delete_requests {
            rows = rows.child(pending_delete(name));
        }
    }
    for r in &s.d.requests {
        let id = r.id;
        let active = id == s.id;
        let info = summarize(&r.source);
        let (status, tint) = if s.jobs.contains_key(&id) {
            ("sending…".to_owned(), k.c.text_muted)
        } else {
            match s.results.get(&id) {
                Some(Ok(v)) => (
                    format!("{}  {:.0} ms", v.status, v.total),
                    paint(if v.status >= 400 { 0xef6c6c } else { 0x9ee77a }),
                ),
                Some(Err(_)) => ("error".to_owned(), paint(0xef6c6c)),
                _ => (String::new(), k.c.text_faint),
            }
        };
        let mono = |v: String, color| text(v).font(k.ty.mono).color(color);
        let blank = info.url.is_empty();
        let method = text(if blank { "" } else { info.method.as_str() })
            .font(k.ty.text_small_medium)
            .color(paint(method_color(&info.method)));
        let url = if blank {
            mono(
                if r.source.trim().is_empty() {
                    "new request"
                } else {
                    "incomplete request"
                }
                .into(),
                k.c.text_faint,
            )
        } else {
            mono(
                info.url,
                if active {
                    k.c.text_base
                } else {
                    k.c.text_muted
                },
            )
        };
        let query = mono(info.query.join("  &  "), k.c.text_faint);
        let mut line = row()
            .key(format!("req{id}"))
            .role("row")
            .focus_selected(active)
            .w_full()
            .h(32.)
            .fill(if active {
                k.c.layer_03
            } else {
                Color::TRANSPARENT
            })
            .hover(if active { k.c.layer_03 } else { k.c.layer_01 })
            .on_press(move |s: &mut State, tx: &mut Tx| {
                if s.builder.is_some() {
                    builder::pick_request(s, id);
                    builder::scroll_step(s, tx);
                    if !builder::name_is_open(s) {
                        tx.blur();
                    }
                } else {
                    if s.id != id && s.save() {
                        s.select(id)
                    }
                    s.pane = Pane::List;
                    tx.blur()
                }
            })
            .child(if let Some(positions) = &positions {
                let index = positions
                    .get(&id)
                    .map(Vec::as_slice)
                    .unwrap_or_default()
                    .join(", ");
                builder_columns(
                    caption(index, k.c.text_accent),
                    caption(
                        &r.name,
                        if active {
                            k.c.text_base
                        } else {
                            k.c.text_muted
                        },
                    ),
                    method,
                    url,
                )
            } else {
                columns(method, url, query, mono(status, tint))
            });
        if active {
            line = line.child(
                el().absolute(0., 6.)
                    .size(2., 20.)
                    .radius(1.)
                    .fill(k.c.text_accent),
            )
        }
        rows = rows.child(line)
    }
    col()
        .w_full()
        .min_h(0.)
        .fill(k.c.bg_base)
        .child(header)
        .child(el().h(1.).w_full().fill(k.c.border_muted))
        .child(rows.scroll(ScrollSpec::default()).min_h(0.).grow(1.))
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn query_fields() {
        let info = summarize(
            "curl -sG 'https://${HOST}/users?sort=asc#ignored' -d 'a=b&limit=1' --url-query '+x=1' --data-urlencode 'filter=a&b' | jq .",
        );
        assert_eq!(info.url, "https://${HOST}/users");
        assert_eq!(info.method, "GET");
        assert_eq!(
            info.query,
            ["sort=asc", "x=1", "a=b", "limit=1", "filter=a&b"]
        );
    }
    #[test]
    fn method_precedence() {
        for (flags, expected) in [
            ("--json '{}'", "POST"),
            ("-F x=a", "POST"),
            ("-T file", "PUT"),
            ("-I", "HEAD"),
            ("-X PATCH -d body", "PATCH"),
            ("-d body -G", "GET"),
        ] {
            let info = summarize(&format!("curl {flags} --url https://example.test"));
            assert_eq!(info.method, expected)
        }
        assert_eq!(summarize("DELETE https://example.test").method, "DELETE");
    }
}
