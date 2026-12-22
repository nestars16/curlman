use super::*;
use rune_kit::CodeView;

pub(super) const TABS: [&str; 9] = [
    "Body",
    "Headers",
    "Raw",
    "Sent",
    "Cookies",
    "Redirects",
    "Timings",
    "Connection",
    "Log",
];
const OK: u32 = 0x9ee77a;
const WARN: u32 = 0xf5a742;
const ERR: u32 = 0xef6c6c;

/// Underlined text tabs: the active one bold in base text, the rest muted.
fn tabs(current: usize, summary: El) -> El {
    let k = kit();
    let mut strip = row()
        .key("response-tabs")
        .role("tablist")
        .label("Response")
        .h_full()
        .px(4.);
    for (i, name) in TABS.iter().copied().enumerate() {
        let active = i == current;
        strip = strip.child(
            col()
                .key(format!("response-tab-{i}"))
                .role("tab")
                .label(name)
                .focusable(true)
                .focus_selected(active)
                .h_full()
                .px(9.)
                .on_press(move |s: &mut State, tx: &mut Tx| {
                    s.tab = i;
                    s.pane = Pane::Response;
                    tx.blur()
                })
                .child(el().grow(1.))
                .child(
                    text(name)
                        .font(if active {
                            k.ty.text_small_medium
                        } else {
                            k.ty.text_small
                        })
                        .color(if active {
                            k.c.text_base
                        } else {
                            k.c.text_muted
                        }),
                )
                .child(el().grow(1.))
                .child(el().w_full().h(2.).radius(1.).fill(if active {
                    k.c.text_base
                } else {
                    Color::TRANSPARENT
                })),
        );
    }
    row()
        .w_full()
        .h(40.)
        .center_y()
        .child(strip.scroll(ScrollSpec::default()).w(0.).grow(1.))
        .child(summary.px(12.))
}

fn timings(r: &Response) -> El {
    let k = kit();
    let mut graph = col().gap(12.).padding(16.);
    for (phase, ms) in &r.timings {
        let fraction = (*ms / r.total.max(0.001)).clamp(0., 1.) as f32;
        graph = graph.child(
            row()
                .center_y()
                .gap(14.)
                .child(caption(phase, k.c.text_muted).w(90.))
                .child(
                    row()
                        .w(0.)
                        .grow(1.)
                        .h(6.)
                        .radius(3.)
                        .fill(k.c.layer_02)
                        .child(
                            el().h_full()
                                .radius(3.)
                                .grow(fraction.max(0.002))
                                .fill(paint(0x7699fe)),
                        )
                        .child(el().grow(1. - fraction)),
                )
                .child(
                    text(format!("{ms:.2} ms"))
                        .font(k.ty.mono)
                        .color(k.c.text_base)
                        .w(90.),
                ),
        );
    }
    graph
}

fn size(bytes: impl Into<f64>) -> String {
    let b = bytes.into();
    if b < 1024. {
        format!("{b:.0} B")
    } else if b < 1024. * 1024. {
        format!("{:.1} KB", b / 1024.)
    } else {
        format!("{:.1} MB", b / 1024. / 1024.)
    }
}

pub(super) fn pane(s: &State) -> El {
    let k = kit();
    let result = s.results.get(&s.id);
    let running = s.jobs.contains_key(&s.id);
    let mut summary = row().gap(10.).center_y();
    if let Some(Ok(r)) = result.filter(|_| !running) {
        let color = match r.status {
            200..300 => OK,
            300..400 => WARN,
            _ => ERR,
        };
        summary = summary
            .child(
                text(r.status.to_string())
                    .font(k.ty.text_small_medium)
                    .color(paint(color)),
            )
            .child(caption(format!("{:.0} ms", r.total), k.c.text_muted))
            .child(caption(size(r.bytes as f64), k.c.text_muted));
        if r.diagnostics.contains("Warning:") {
            summary = summary.child(caption("warnings in Log", paint(WARN)))
        }
    }
    let pane = col()
        .key("response")
        .min_w(0.)
        .min_h(0.)
        .radius(k.radius.md)
        .fill(k.c.bg_base)
        .child(tabs(s.tab, summary))
        .child(el().h(1.).w_full().fill(k.c.border_muted));
    let Some(result) = result.filter(|_| !running) else {
        return pane.child(
            col()
                .w_full()
                .grow(1.)
                .center()
                .gap(8.)
                .child(caption(
                    if running {
                        "Sending…"
                    } else {
                        "No response yet"
                    },
                    k.c.text_muted,
                ))
                .child(if running {
                    el()
                } else {
                    hints(&[("ctrl+enter", "send")])
                }),
        );
    };
    let content = match result {
        Err(e) => col().padding(16.).child(
            text(e.clone())
                .font(k.ty.mono)
                .color(paint(ERR))
                .wrap_anywhere()
                .selectable(true),
        ),
        Ok(r) if s.tab == 6 => timings(r),
        Ok(r) => {
            let (body, lang) = match s.tab {
                0 => formatted(&r.output, &r.headers),
                1 => (r.headers.clone(), Some("http")),
                2 => (r.raw.clone(), None),
                3 => (r.sent.clone(), Some("http")),
                4 => (r.cookies.clone(), None),
                5 => (r.redirects.clone(), None),
                7 => (r.connection.clone(), None),
                _ => (r.diagnostics.clone(), None),
            };
            let body = body.trim_end().to_owned();
            if body.trim().is_empty() {
                col().padding(16.).child(caption("Empty", k.c.text_faint))
            } else {
                col().w_full().child(
                    CodeView::new(&body)
                        .language_opt(lang.map(String::from))
                        .wrap_anywhere(true)
                        .padding(12., 10.)
                        .cache_key((s.id, s.tab))
                        .build(super::code_kit()),
                )
            }
        }
    };
    pane.child(
        content
            .key(format!("body-{}-{}", s.id, s.tab))
            .role("tabpanel")
            .label(TABS[s.tab])
            .w_full()
            .scroll(ScrollSpec::default())
            .on_scroll_offset_state(|s: &mut State, at: rune::ScrollPos, tx: &mut Tx| {
                s.body = [at.offset[1], at.max[1], at.viewport[1]];
                tx.live_only();
            })
            .grow(1.)
            .min_h(0.),
    )
}

fn content_type(headers: &str) -> String {
    headers
        .lines()
        .rev()
        .find_map(|l| {
            let (k, v) = l.split_once(':')?;
            k.trim()
                .eq_ignore_ascii_case("content-type")
                .then(|| v.trim().to_ascii_lowercase())
        })
        .unwrap_or_default()
}

/// The response body ready to read: JSON pretty printed, HTML and XML indented, each with
/// the language the highlighter should use.
pub(super) fn formatted(source: &str, headers: &str) -> (String, Option<&'static str>) {
    let input = source.trim();
    let kind = content_type(headers);
    if input.starts_with('<') {
        let xml = input.starts_with("<?xml") || kind.contains("xml") && !kind.contains("html");
        return (markup(input, xml), Some(if xml { "xml" } else { "html" }));
    }
    let mut stream = serde_json::Deserializer::from_str(input).into_iter::<serde_json::Value>();
    let mut body = String::new();
    while let Some(Ok(value)) = stream.next() {
        if !body.is_empty() {
            body.push('\n')
        }
        body.push_str(&serde_json::to_string_pretty(&value).unwrap());
    }
    if body.is_empty() || stream.byte_offset() != input.len() {
        let lang = if kind.contains("css") {
            Some("css")
        } else if kind.contains("javascript") {
            Some("javascript")
        } else if kind.contains("yaml") {
            Some("yaml")
        } else {
            None
        };
        return (source.to_owned(), lang);
    }
    (body, Some("json"))
}

fn markup(mut input: &str, xml: bool) -> String {
    let mut out = String::new();
    let mut depth = 0usize;
    let mut last_open = false;
    while let Some(start) = input.find('<') {
        let between = &input[..start];
        input = &input[start..];
        let end = if input.starts_with("<!--") {
            input.find("-->").map(|i| i + 3)
        } else if input.starts_with("<![CDATA[") {
            input.find("]]>").map(|i| i + 3)
        } else {
            let mut quote = None;
            input.char_indices().find_map(|(i, c)| {
                if quote == Some(c) {
                    quote = None
                } else if quote.is_none() {
                    if matches!(c, '"' | '\'') {
                        quote = Some(c)
                    } else if c == '>' {
                        return Some(i + 1);
                    }
                }
                None
            })
        };
        let Some(end) = end else {
            out.push_str(between);
            break;
        };
        let tag = &input[..end];
        input = &input[end..];
        let close = tag.starts_with("</");
        let special = tag.starts_with("<!") || tag.starts_with("<?");
        let prefix = if close { 2 } else { 1 };
        let name = tag[prefix..]
            .split([' ', '/', '>', '\n', '\t', '\r'])
            .next()
            .unwrap();
        let lower = name.to_ascii_lowercase();
        if close {
            depth = depth.saturating_sub(1)
        }
        if !between.trim().is_empty() {
            out.push_str(between)
        } else if !out.is_empty() && !(close && last_open) {
            out.push('\n');
            out.push_str(&"  ".repeat(depth.min(48)));
        }
        out.push_str(tag);
        if special {
            last_open = false;
            continue;
        }
        let void = !xml
            && matches!(
                lower.as_str(),
                "area"
                    | "base"
                    | "br"
                    | "col"
                    | "embed"
                    | "hr"
                    | "img"
                    | "input"
                    | "link"
                    | "meta"
                    | "param"
                    | "source"
                    | "track"
                    | "wbr"
            );
        last_open = !close && !void && !tag.ends_with("/>");
        if last_open {
            depth += 1;
            if !xml
                && matches!(lower.as_str(), "script" | "style" | "pre" | "textarea")
                && let Some(end) = input.find(&format!("</{name}"))
            {
                out.push_str(&input[..end]);
                input = &input[end..];
            }
        }
    }
    out.push_str(input);
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn multiple_json_values() {
        let (body, lang) = formatted("{\"a\":true}\n{\"b\":42}", "");
        assert_eq!(body, "{\n  \"a\": true\n}\n{\n  \"b\": 42\n}");
        assert_eq!(lang, Some("json"));
        assert_eq!(formatted("42 broken", "").0, "42 broken");
    }
    #[test]
    fn html_void_and_attribute() {
        let (body, lang) = formatted("<p><img alt='猫 > dog'><br></p>", "Content-Type: text/html");
        assert_eq!(body, "<p>\n  <img alt='猫 > dog'>\n  <br>\n</p>");
        assert_eq!(lang, Some("html"));
    }
    #[test]
    fn xml_nested() {
        let (body, lang) = formatted(
            "<items><item>é</item><item/></items>",
            "Content-Type: application/xml",
        );
        assert_eq!(body, "<items>\n  <item>é</item>\n  <item/>\n</items>");
        assert_eq!(lang, Some("xml"));
    }
    #[test]
    fn xhtml_is_html() {
        assert_eq!(
            formatted("<html></html>", "content-type: application/xhtml+xml").1,
            Some("html")
        );
    }
}
