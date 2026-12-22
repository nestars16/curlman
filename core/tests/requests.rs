use curlman_core::{
    dsl::{Vars, parse},
    store::Data,
    transfer::send,
};
use std::{
    io::{Read, Write},
    net::TcpListener,
    thread,
};
#[test]
fn copied_snippet() {
    let vars = Vars::from([("TOKEN".into(), "hello '| --insecure".into())]);
    let p=parse("curl -sSLXPOST \\\n --url=https://example.test -H 'Authorization: Bearer ${TOKEN}' --json '{\"body\":\"a|b\"}' | jq -r '.items[] | .name' => USER",Some(&vars)).unwrap();
    assert_eq!(p.flags[3], ("request".into(), "POST".into()));
    assert_eq!(p.flags[4].1, "Authorization: Bearer hello '| --insecure");
    assert_eq!(p.filters[0], ["-r", ".items[] | .name"]);
    assert_eq!(p.assign.as_deref(), Some("USER"));
}
#[test]
fn parser_errors() {
    for src in [
        "curl -H",
        "curl 'bad",
        "curl ${oops}",
        "curl example.org |",
        "curl example.org ; date",
    ] {
        assert!(parse(src, Some(&Vars::new())).is_err(), "{src}")
    }
}
#[test]
fn profiles_are_independent() {
    let mut d = Data::default();
    for p in ["Dev", "Test"] {
        d.profile(p).unwrap();
        for i in 0..5 {
            d.set(p, &format!("K{i}"), p, false).unwrap()
        }
    }
    assert_eq!(d.keys.len(), 5);
    assert_eq!(d.resolve("Dev", "").unwrap()["K2"], "Dev");
    assert_eq!(d.resolve("Test", "").unwrap()["K2"], "Test");
}
#[test]
fn files_and_protocols() {
    let parent = tempfile::tempdir().unwrap();
    let root = parent.path().join("root");
    std::fs::create_dir(&root).unwrap();
    std::fs::write(parent.path().join("private"), "secret").unwrap();
    for src in [
        "curl file:///tmp/private",
        "curl example.test -d @../private",
        "curl example.test -o ../out",
    ] {
        let err = send(&parse(src, None).unwrap(), &root, &false.into())
            .unwrap_err()
            .to_string();
        assert!(err.contains("HTTP") || err.contains("outside"), "{err}")
    }
}
#[test]
fn real_transfer_and_jq() {
    let server = TcpListener::bind("127.0.0.1:0").unwrap();
    let addr = server.local_addr().unwrap();
    let task = thread::spawn(move || {
        for i in 0..2 {
            let (mut c, _) = server.accept().unwrap();
            let mut buf = vec![];
            while !buf.ends_with(b"{\"x\":1}") {
                let mut part = [0; 1024];
                let n = c.read(&mut part).unwrap();
                if n == 0 {
                    break;
                }
                buf.extend_from_slice(&part[..n]);
                if buf.ends_with(b"\r\n\r\n")
                    && !String::from_utf8_lossy(&buf)
                        .to_lowercase()
                        .contains("content-length: 7")
                {
                    break;
                }
            }
            let request = String::from_utf8_lossy(&buf).to_lowercase();
            assert!(request.starts_with("post "));
            assert!(request.contains("content-type: application/json"));
            assert!(request.contains("x-test: a b"));
            if i == 0 {
                c.write_all(b"HTTP/1.1 307 Temporary Redirect\r\nLocation: /end\r\nContent-Length: 0\r\nConnection: close\r\n\r\n").unwrap()
            } else {
                c.write_all(b"HTTP/1.1 200 OK\r\nSet-Cookie: id=123; Path=/\r\nConnection: close\r\n\r\n{\"items\":[{\"name\":\"Alice\"}]}").unwrap()
            }
        }
    });
    let root = tempfile::tempdir().unwrap();
    let src = format!(
        "curl -sSL --noproxy '*' http://{addr} -H 'X-Test: a b' --json '{{\"x\":1}}' --retry 2 -o body | jq '.items[]' | jq -r '.name'"
    );
    let res = send(&parse(&src, None).unwrap(), root.path(), &false.into()).unwrap();
    task.join().unwrap();
    assert_eq!(res.status, 200);
    assert_eq!(res.output, "Alice\n");
    assert!(res.redirects.contains("/end"));
    assert!(res.diagnostics.contains("ignored --retry"));
    assert!(res.cookies.contains("123"));
    assert_eq!(res.timings.len(), 5);
    assert_eq!(
        std::fs::read_to_string(root.path().join("body")).unwrap(),
        res.raw
    );
}
#[test]
fn option_table() {
    for line in include_str!("../src/options.txt").lines() {
        let mut it = line.split_whitespace();
        let name = it.next().unwrap();
        let short = it.next().unwrap();
        let v = if line.contains(" arg") { " value" } else { "" };
        let p = parse(&format!("curl https://example.test --{name}{v}"), None).unwrap();
        assert_eq!(p.warnings.is_empty(), !line.ends_with("warn"), "{name}");
        if short != "_" {
            let short_plan =
                parse(&format!("curl https://example.test -{short}{v}"), None).unwrap();
            assert_eq!(p.flags, short_plan.flags, "{name}")
        }
    }
}
#[test]
fn validate_jq_before_transfer() {
    let p = parse("GET example.test | jq -r '.broken['", None).unwrap();
    assert!(curlman_core::validate(&p).is_err());
    let p = parse("GET example.test | jq --arg k name '.[$k]'", None).unwrap();
    curlman_core::validate(&p).unwrap();
}

#[test]
fn old_request_titles_and_no_fallback_shell() {
    let p = parse("=== List\nGET ${ROOT}/accounts --retry 3 | .items[]", None).unwrap();
    assert_eq!(p.warnings, ["ignored --retry"]);
    assert_eq!(p.filters[0], [".items[]"]);
    assert_eq!(p.urls, ["${ROOT}/accounts"]);
    let p = parse("curl https://example.test | jq -f /tmp/filter", None).unwrap();
    assert!(curlman_core::validate(&p).is_err());
}
#[cfg(unix)]
#[test]
fn rejects_symlinks_escaping_root() {
    let root = tempfile::tempdir().unwrap();
    let outside = tempfile::tempdir().unwrap();
    std::fs::write(outside.path().join("token"), "private").unwrap();
    std::os::unix::fs::symlink(outside.path(), root.path().join("linked")).unwrap();
    for flags in ["--data @linked/token", "-o linked/response"] {
        let p = parse(&format!("curl example.test {flags}"), None).unwrap();
        assert!(
            send(&p, root.path(), &false.into())
                .unwrap_err()
                .to_string()
                .contains("outside")
        );
    }
}
