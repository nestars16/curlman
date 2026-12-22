use anyhow::{Context, Result, bail, ensure};
use std::collections::BTreeMap;
pub type Vars = BTreeMap<String, String>;
#[derive(Debug)]
pub(crate) struct UndefinedVariable(pub String);

impl std::fmt::Display for UndefinedVariable {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "undefined variable {}", self.0)
    }
}

impl std::error::Error for UndefinedVariable {}

#[derive(Debug, Default)]
pub struct Plan {
    pub flags: Vec<(String, String)>,
    pub urls: Vec<String>,
    pub filters: Vec<Vec<String>>,
    pub assign: Option<String>,
    pub warnings: Vec<String>,
}
pub fn key(k: &str) -> bool {
    !k.is_empty() && k.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
}
fn stages(input: &str, vars: Option<&Vars>) -> Result<Vec<Vec<String>>> {
    let input = input.replace("\r\n", "\n");
    let mut scan = input.chars().peekable();
    let mut result = vec![];
    let mut words = vec![];
    let mut word = String::new();
    let mut quote = None;
    let mut started = false;
    while let Some(c) = scan.next() {
        if c == '\\' && quote != Some('\'') {
            let n = scan.next().context("unfinished escape")?;
            if n == '\n' {
                continue;
            }
            if quote == Some('"') && !matches!(n, '"' | '$' | '\\' | '`') {
                word.push(c)
            }
            word.push(n);
            started = true;
            continue;
        }
        if c == '$' && scan.peek() == Some(&'{') {
            scan.next();
            let mut k = String::new();
            loop {
                let ch = scan.next().context("missing }")?;
                if ch == '}' {
                    break;
                }
                k.push(ch)
            }
            ensure!(key(&k), "invalid variable name");
            if let Some(v) = vars {
                word.push_str(v.get(&k).ok_or_else(|| UndefinedVariable(k.clone()))?)
            } else {
                word.push_str(&format!("${{{k}}}"))
            }
            started = true;
            continue;
        }
        if let Some(q) = quote {
            if c == q {
                quote = None
            } else {
                word.push(c)
            }
            continue;
        }
        match c {
            '"' | '\'' => {
                quote = Some(c);
                started = true
            }
            '#' if !started => {
                for n in scan.by_ref() {
                    if n == '\n' {
                        break;
                    }
                }
            }
            '|' | ' ' | '\t' | '\n' => {
                if started {
                    words.push(std::mem::take(&mut word));
                    started = false
                }
                if c == '|' {
                    ensure!(!words.is_empty(), "empty pipeline stage");
                    result.push(std::mem::take(&mut words))
                }
            }
            ';' | '`' | '<' => bail!("shell commands are unsupported"),
            _ => {
                started = true;
                word.push(c)
            }
        }
    }
    ensure!(quote.is_none(), "unclosed quote");
    if started {
        words.push(word)
    }
    ensure!(!words.is_empty(), "empty command");
    result.push(words);
    Ok(result)
}
pub fn parse(input: &str, vars: Option<&Vars>) -> Result<Plan> {
    let mut p = Plan::default();
    let input = input.trim();
    let input = if input.starts_with("===") {
        input
            .split_once('\n')
            .context("expected request below title")?
            .1
    } else {
        input
    };
    let mut parts = stages(input, vars)?;
    if let Some(last) = parts.last_mut()
        && last.len() >= 2
        && last[last.len() - 2] == "=>"
    {
        let name = last.pop().unwrap();
        ensure!(key(&name), "invalid assignment");
        last.pop();
        p.assign = Some(name)
    }

    let mut args = parts.remove(0).into_iter().peekable();
    if let Some(first) = args.peek() {
        match first.as_str() {
            "curl" | "curl.exe" => {
                args.next();
            }
            "GET" | "PUT" | "HEAD" | "POST" | "OPTIONS" | "DELETE" | "PATCH" | "TRACE" => {
                let m = args.next().unwrap();
                p.flags
                    .push((if m == "HEAD" { "head" } else { "request" }.into(), m))
            }
            _ => {}
        }
    }
    let mut positional = false;
    while let Some(arg) = args.next() {
        if positional || !arg.starts_with('-') {
            p.urls.push(arg);
            continue;
        }
        if arg == "--" {
            positional = true;
            continue;
        }
        let long = arg.starts_with("--");
        let mut rest = &arg[if long { 2 } else { 1 }..];
        while !rest.is_empty() {
            let (name, tail) = if long {
                rest.split_once('=').unwrap_or((rest, ""))
            } else {
                rest.split_at(rest.chars().next().unwrap().len_utf8())
            };
            let info = include_str!("options.txt").lines().find_map(|line| {
                let mut it = line.split_whitespace();
                let full = it.next()?;
                let short = it.next()?;
                ((long && full == name) || (!long && short != "_" && short == name))
                    .then(|| (full, it.next() == Some("arg"), line.ends_with(" warn")))
            });
            let (full, takes, warn) = info.unwrap_or((name, false, true));
            if warn {
                p.warnings.push(format!("ignored --{full}"))
            }
            let value = if takes {
                if !tail.is_empty() || (long && rest.contains('=')) {
                    tail.into()
                } else {
                    args.next()
                        .with_context(|| format!("missing argument for {name}"))?
                }
            } else {
                String::new()
            };
            if full == "url" {
                p.urls.push(value)
            } else {
                p.flags.push((full.into(), value))
            }
            if takes || long {
                break;
            }
            rest = tail;
        }
    }
    ensure!(!p.urls.is_empty(), "missing URL");
    for mut stage in parts {
        if stage.first().is_some_and(|s| s == "jq" || s == "jq.exe") {
            stage.remove(0);
        } else {
            stage = vec![stage.join(" ")]
        }
        ensure!(!stage.is_empty(), "missing jq filter");
        p.filters.push(stage)
    }
    Ok(p)
}
