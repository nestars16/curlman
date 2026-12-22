use crate::{
    dsl::{self, Plan},
    filter,
    store::{self, Request},
};
use anyhow::{Context, Result, bail, ensure};
use curl::easy::{
    Auth, Easy, Form, HttpVersion, InfoType, IpResolve, List, PostRedirections, ProxyType, SslOpt,
    SslVersion,
};
use std::{
    fs,
    path::{Path, PathBuf},
    sync::atomic::{AtomicBool, Ordering},
    time::{Duration, SystemTime, UNIX_EPOCH},
};
#[derive(Debug, Default, Clone, serde::Serialize)]
pub struct Response {
    pub status: u32,
    pub filter_error: Option<String>,
    pub raw: String,
    pub output: String,
    pub headers: String,
    pub sent: String,
    pub cookies: String,
    pub redirects: String,
    pub connection: String,
    pub diagnostics: String,
    pub timings: Vec<(String, f64)>,
    pub total: f64,
    pub bytes: usize,
}
pub fn run(req: &Request, profile: &str, cancel: &AtomicBool) -> Result<Response> {
    let d = store::read()?;
    let plan = dsl::parse(&req.source, Some(&d.resolve(profile, &req.source)?))?;

    ensure!(
        plan.assign.is_none() || d.profiles.contains_key(profile),
        "select an environment before assigning"
    );
    let mut response = match send(&plan, &d.directory()?, cancel) {
        Ok(v) => v,
        Err(err) => {
            let stamp = SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs();
            store::change(|d| {
                d.record(format!(
                    "{stamp}   Failed   {} / {}",
                    req.collection, req.name
                ));
                Ok(())
            })?;
            return Err(err);
        }
    };
    let stamp = SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs();
    store::change(|d| {
        d.record(format!(
            "{stamp}   {}   {:.1} ms   {} B   {} / {}",
            response.status, response.total, response.bytes, req.collection, req.name
        ));
        if let Some(k) = &plan.assign
            && can_assign(&response)
        {
            d.set(profile, k, response.output.trim_end(), true)?;
            response
                .diagnostics
                .push_str(&format!("\nSaved {k} to keyring"));
        }
        Ok(())
    })?;
    Ok(response)
}
pub(crate) fn can_assign(response: &Response) -> bool {
    (200..400).contains(&response.status) && response.filter_error.is_none()
}
fn scoped(root: &Path, name: &str, write: bool) -> Result<PathBuf> {
    ensure!(!name.is_empty() && name != "-", "expected a filename");
    let path = root.join(name);
    let path = if write {
        ensure!(
            path.symlink_metadata().is_err() || path.is_file() && !path.is_symlink(),
            "unsafe output"
        );
        path.parent()
            .context("missing parent")?
            .canonicalize()?
            .join(path.file_name().context("missing name")?)
    } else {
        path.canonicalize()?
    };
    ensure!(path.starts_with(root), "path outside working directory");
    if write {
        ensure!(
            path.file_name()
                .is_some_and(|n| n != store::FILE && n != ".curlman.lock" && n != ".curlman"),
            "reserved workspace file"
        );
    }
    Ok(path)
}
fn save_file(path: &Path, bytes: &[u8]) -> Result<()> {
    use std::io::Write;
    let mut file = tempfile::NamedTempFile::new_in(path.parent().context("missing directory")?)?;
    file.write_all(bytes)?;
    file.persist(path)?;
    Ok(())
}
fn seconds(v: &str) -> Result<Duration> {
    Ok(Duration::try_from_secs_f64(v.parse()?)?)
}
fn encode(s: &str) -> String {
    url::form_urlencoded::byte_serialize(s.as_bytes())
        .collect::<String>()
        .replace('+', "%20")
}
fn rate(v: &str) -> Result<u64> {
    let (value, mul) = match v.as_bytes().last().map(u8::to_ascii_lowercase) {
        Some(b'k') => (&v[..v.len() - 1], 1024),
        Some(b'm') => (&v[..v.len() - 1], 1024 * 1024),
        Some(b'g') => (&v[..v.len() - 1], 1024 * 1024 * 1024),
        _ => (v, 1),
    };
    value
        .parse::<u64>()?
        .checked_mul(mul)
        .context("size too large")
}
// These CURLOPTs take a C long. Keep pointer and callback options out of this adapter.
fn number(e: &mut Easy, option: curl_sys::CURLoption, value: std::ffi::c_long) -> Result<()> {
    ensure!(
        option < curl_sys::CURLOPTTYPE_OBJECTPOINT,
        "expected long option"
    );
    // SAFETY: this easy handle is exclusively borrowed and the variadic argument matches CURLOPTTYPE_LONG.
    let code = unsafe { curl_sys::curl_easy_setopt(e.raw(), option, value) };
    ensure!(
        code == curl_sys::CURLE_OK,
        "libcurl option {option}: {}",
        curl::Error::new(code)
    );
    Ok(())
}
pub fn send(p: &Plan, root: &Path, cancel: &AtomicBool) -> Result<Response> {
    send_inner(p, root, cancel, false)
}
pub(crate) fn send_flow(p: &Plan, root: &Path, cancel: &AtomicBool) -> Result<Response> {
    // Keep HTTP error responses available to the flow result and classify them in the engine.
    send_inner(p, root, cancel, true)
}
fn send_inner(
    p: &Plan,
    root: &Path,
    cancel: &AtomicBool,
    report_http_error: bool,
) -> Result<Response> {
    crate::validate(p)?;
    let mut e = Easy::new();
    let mut res = Response::default();
    let mut headers = vec![];
    let mut cookies = vec![];
    let mut data = vec![];
    let mut query = vec![];
    let mut json = false;
    let mut get = false;
    let mut method = None;
    let mut form = Form::new();
    let mut multipart = false;
    let mut auth = Auth::new();
    let mut has_auth = false;
    let mut output = None;
    let mut dump = None;
    let mut upload = None;
    let mut head = false;
    let mut url = p.urls.first().context("missing URL")?.clone();
    if !url.contains("://") {
        url = format!("http://{url}")
    }
    let parsed = url::Url::parse(&url)?;
    ensure!(
        matches!(parsed.scheme(), "http" | "https"),
        "only HTTP(S) URLs are supported"
    );
    let protocols = (curl_sys::CURLPROTO_HTTP | curl_sys::CURLPROTO_HTTPS).into();
    number(&mut e, curl_sys::CURLOPT_PROTOCOLS, protocols)?;
    number(&mut e, curl_sys::CURLOPT_REDIR_PROTOCOLS, protocols)?;
    let mut post = PostRedirections::new();
    let mut proxy_auth = Auth::new();
    let mut use_proxy_auth = false;
    let mut ssl = SslOpt::new();
    let mut use_ssl = false;
    let mut tls_min = SslVersion::Default;
    let mut tls_max = None;
    let mut resolve = List::new();
    let mut connect = List::new();
    let mut proxy_headers = List::new();
    e.verbose(true)?;
    e.progress(true)?;
    e.cookie_file("")?;
    e.timeout(Duration::from_secs(120))?;
    e.useragent(concat!("curlman/", env!("CARGO_PKG_VERSION")))?;
    for (flag, val) in &p.flags {
        let v = val.as_str();
        match flag.as_str() {
            "header" => {
                if let Some(path) = v.strip_prefix('@') {
                    headers.extend(
                        fs::read_to_string(scoped(root, path, false)?)?
                            .lines()
                            .map(String::from),
                    )
                } else {
                    headers.push(val.clone())
                }
            }
            "request" => method = Some(v),
            "head" => head = true,
            "get" => get = true,
            "data" | "data-ascii" | "data-binary" | "data-raw" | "json" | "data-urlencode" => {
                let mut chunk = if flag == "data-urlencode" {
                    if let Some((k, s)) = v.split_once('=') {
                        if k.is_empty() {
                            encode(s)
                        } else {
                            format!("{k}={}", encode(s))
                        }
                    } else if let Some((k, path)) = v.split_once('@') {
                        let bytes = fs::read(scoped(root, path, false)?)?;
                        let encoded = e.url_encode(&bytes);
                        if k.is_empty() {
                            encoded
                        } else {
                            format!("{k}={encoded}")
                        }
                    } else {
                        encode(v)
                    }
                    .into_bytes()
                } else if flag != "data-raw" && v.starts_with('@') {
                    fs::read(scoped(root, &v[1..], false)?)?
                } else {
                    v.as_bytes().to_vec()
                };
                if matches!(flag.as_str(), "data" | "data-ascii") && v.starts_with('@') {
                    chunk.retain(|b| !matches!(b, 0 | 10 | 13))
                }
                if !data.is_empty() && flag != "json" {
                    data.push(b'&')
                }
                data.extend(chunk);
                json |= flag == "json";
            }
            "url-query" => query.push(if let Some(s) = v.strip_prefix('+') {
                s.into()
            } else if let Some((k, x)) = v.split_once('=') {
                format!("{k}={}", encode(x))
            } else {
                encode(v)
            }),
            "form" | "form-string" => {
                let (k, x) = v.split_once('=').context("expected field=value")?;
                let path;
                let mut part = form.part(k);
                if flag == "form" && x.starts_with('@') {
                    let mut opts = x[1..].split(';');
                    path = scoped(root, opts.next().unwrap(), false)?;
                    part.file(&path);
                    for opt in opts {
                        if let Some(t) = opt.strip_prefix("type=") {
                            part.content_type(t);
                        } else if let Some(n) = opt.strip_prefix("filename=") {
                            part.filename(n);
                        }
                    }
                } else {
                    part.contents(x.as_bytes());
                }
                part.add()?;
                multipart = true
            }
            "upload-file" => upload = Some(fs::read(scoped(root, v, false)?)?),
            "output" => output = Some(scoped(root, v, true)?),
            "remote-name" => {
                output = Some(scoped(
                    root,
                    parsed.path().rsplit('/').next().unwrap(),
                    true,
                )?)
            }
            "dump-header" => dump = Some(scoped(root, v, true)?),
            "user" => {
                let (u, pw) = v.split_once(':').unwrap_or((v, ""));
                e.username(u)?;
                e.password(pw)?
            }
            "oauth2-bearer" => headers.push(format!("Authorization: Bearer {v}")),
            "basic" | "digest" | "ntlm" | "anyauth" | "negotiate" => {
                has_auth = true;
                match flag.as_str() {
                    "basic" => auth.basic(true),
                    "digest" => auth.digest(true),
                    "ntlm" => auth.ntlm(true),
                    "negotiate" => auth.gssnegotiate(true),
                    _ => auth.auto(true),
                };
            }
            "cookie" => {
                if v.contains('=') {
                    cookies.push(v)
                } else {
                    e.cookie_file(scoped(root, v, false)?)?
                }
            }
            "cookie-jar" => e.cookie_jar(scoped(root, v, true)?)?,
            "junk-session-cookies" => e.cookie_session(true)?,
            "user-agent" => e.useragent(v)?,
            "referer" => e.referer(v)?,
            "range" => e.range(v)?,
            "location" | "follow" | "location-trusted" => {
                e.follow_location(true)?;
                if flag == "location-trusted" {
                    e.unrestricted_auth(true)?
                }
            }
            "max-redirs" => e.max_redirections(v.parse()?)?,
            "compressed" => e.accept_encoding("")?,
            "insecure" => {
                e.ssl_verify_peer(false)?;
                e.ssl_verify_host(false)?
            }
            "cacert" => e.cainfo(scoped(root, v, false)?)?,
            "cert" => e.ssl_cert(scoped(root, v, false)?)?,
            "key" => e.ssl_key(scoped(root, v, false)?)?,
            "proxy" => e.proxy(v)?,
            "noproxy" => e.noproxy(v)?,
            "proxy-user" => {
                let (u, pw) = v.split_once(':').unwrap_or((v, ""));
                e.proxy_username(u)?;
                e.proxy_password(pw)?
            }
            "connect-timeout" => e.connect_timeout(seconds(v)?)?,
            "max-time" => e.timeout(seconds(v)?)?,
            "speed-limit" => e.low_speed_limit(v.parse()?)?,
            "speed-time" => e.low_speed_time(seconds(v)?)?,
            "keepalive-time" => {
                e.tcp_keepalive(true)?;
                e.tcp_keepidle(seconds(v)?)?;
                e.tcp_keepintvl(seconds(v)?)?
            }
            "no-keepalive" => e.tcp_keepalive(false)?,
            "tcp-nodelay" => e.tcp_nodelay(true)?,
            "interface" => e.interface(v)?,
            "fail" => e.fail_on_error(true)?,
            "path-as-is" => e.path_as_is(true)?,
            "http0.9" => e.http_09_allowed(true)?,
            "http3" => {
                if let Err(err) = e.http_version(HttpVersion::V3) {
                    res.diagnostics
                        .push_str(&format!("Warning: --http3 {err}\n"))
                }
            }
            "raw" => {
                e.http_content_decoding(false)?;
                e.http_transfer_decoding(false)?
            }
            "ipv4" => e.ip_resolve(IpResolve::V4)?,
            "ipv6" => e.ip_resolve(IpResolve::V6)?,
            "post301" => {
                post.redirect_301(true);
            }
            "post302" => {
                post.redirect_302(true);
            }
            "post303" => {
                post.redirect_303(true);
            }
            "limit-rate" => {
                let n = rate(v)?;
                e.max_recv_speed(n)?;
                e.max_send_speed(n)?
            }
            "max-filesize" => e.max_filesize(rate(v)?)?,
            "continue-at" => e.resume_from(v.parse()?)?,
            "ignore-content-length" => e.ignore_content_length(true)?,
            "tr-encoding" => e.transfer_encoding(true)?,
            "aws-sigv4" => e.aws_sigv4(v)?,
            "expect100-timeout" => number(
                &mut e,
                curl_sys::CURLOPT_EXPECT_100_TIMEOUT_MS,
                seconds(v)?.as_millis().try_into()?,
            )?,
            "request-target"
            | "tls13-ciphers"
            | "proxy-tls13-ciphers"
            | "curves"
            | "sigalgs"
            | "haproxy-clientip"
            | "service-name"
            | "proxy-service-name"
            | "dns-interface"
            | "dns-ipv4-addr"
            | "dns-ipv6-addr"
            | "login-options"
            | "sasl-authzid" => {
                let option = match flag.as_str() {
                    "request-target" => 266,
                    "tls13-ciphers" => 276,
                    "proxy-tls13-ciphers" => 277,
                    "curves" => 298,
                    "sigalgs" => 328,
                    "haproxy-clientip" => 323,
                    "service-name" => 236,
                    "proxy-service-name" => 235,
                    "dns-interface" => 221,
                    "dns-ipv4-addr" => 222,
                    "dns-ipv6-addr" => 223,
                    "login-options" => 224,
                    "sasl-authzid" => 289,
                    _ => unreachable!(),
                };
                let string = std::ffi::CString::new(v)?;
                // SAFETY: only the CURLOPTTYPE_STRINGPOINT options above are accepted. Per
                // curl.h each copies the NUL-terminated string during curl_easy_setopt.
                let code = unsafe {
                    curl_sys::curl_easy_setopt(
                        e.raw(),
                        curl_sys::CURLOPTTYPE_OBJECTPOINT + option,
                        string.as_ptr(),
                    )
                };
                if code != curl_sys::CURLE_OK {
                    res.diagnostics
                        .push_str(&format!("Warning: --{flag}: {}\n", curl::Error::new(code)))
                }
            }
            "local-port" => {
                let (lo, hi) = v.split_once('-').unwrap_or((v, v));
                let lo = lo.parse::<u16>()?;
                let hi = hi.parse::<u16>()?;
                ensure!(hi >= lo && lo > 0, "invalid port range");
                e.set_local_port(lo)?;
                e.local_port_range(hi - lo + 1)?
            }
            "haproxy-protocol" => number(&mut e, 274, 1)?,
            "sasl-ir" => number(&mut e, 218, 1)?,
            "disallow-username-in-url" => number(&mut e, 278, 1)?,
            "happy-eyeballs-timeout-ms" => number(&mut e, 271, v.parse()?)?,
            "proxy-basic" | "proxy-anyauth" | "proxy-digest" | "proxy-negotiate" | "proxy-ntlm" => {
                use_proxy_auth = true;
                match flag.as_str() {
                    "proxy-basic" => proxy_auth.basic(true),
                    "proxy-digest" => proxy_auth.digest(true),
                    "proxy-negotiate" => proxy_auth.gssnegotiate(true),
                    "proxy-ntlm" => proxy_auth.ntlm(true),
                    _ => proxy_auth.auto(true),
                };
            }
            "socks4" | "socks4a" | "socks5" | "socks5-hostname" | "proxy1.0" => {
                e.proxy(v)?;
                e.proxy_type(match flag.as_str() {
                    "socks4" => ProxyType::Socks4,
                    "socks4a" => ProxyType::Socks4a,
                    "socks5" => ProxyType::Socks5,
                    "proxy1.0" => ProxyType::Http1,
                    _ => ProxyType::Socks5Hostname,
                })?
            }
            "proxy-capath" => e.proxy_capath(scoped(root, v, false)?)?,
            "proxy-crlfile" => e.proxy_crlfile(scoped(root, v, false)?)?,
            "proxy-cert" => e.proxy_sslcert(
                scoped(root, v, false)?
                    .to_str()
                    .context("certificate path")?,
            )?,
            "proxy-key" => e.proxy_sslkey(scoped(root, v, false)?.to_str().context("key path")?)?,
            "proxy-key-type" => e.proxy_sslkey_type(v)?,
            "proxy-cert-type" => e.proxy_sslcert_type(v)?,
            "proxy-ciphers" => e.proxy_ssl_cipher_list(v)?,
            "proxy-pass" => e.proxy_key_password(v)?,
            "proxy-tlsv1" => e.proxy_ssl_version(SslVersion::Tlsv1)?,
            "ca-native"
            | "ssl-no-revoke"
            | "ssl-revoke-best-effort"
            | "ssl-allow-beast"
            | "ssl-auto-client-cert" => {
                use_ssl = true;
                match flag.as_str() {
                    "ca-native" => ssl.native_ca(true),
                    "ssl-no-revoke" => ssl.no_revoke(true),
                    "ssl-revoke-best-effort" => ssl.revoke_best_effort(true),
                    "ssl-allow-beast" => ssl.allow_beast(true),
                    _ => ssl.auto_client_cert(true),
                };
            }
            "tls-max" => {
                tls_max = Some(match v {
                    "1.0" => SslVersion::Tlsv10,
                    "1.1" => SslVersion::Tlsv11,
                    "1.2" => SslVersion::Tlsv12,
                    "1.3" => SslVersion::Tlsv13,
                    "default" => SslVersion::Default,
                    _ => bail!("unknown TLS version"),
                })
            }
            "keepalive-cnt" => {
                e.tcp_keepalive(true)?;
                if let Err(err) = number(&mut e, 326, v.parse()?) {
                    res.diagnostics
                        .push_str(&format!("Warning: --keepalive-cnt {err}\n"))
                }
            }
            "resolve" => resolve.append(v)?,
            "connect-to" => connect.append(v)?,
            "proxy-header" => proxy_headers.append(v)?,
            "proxytunnel" => e.http_proxy_tunnel(true)?,
            "proxy-insecure" => {
                e.proxy_ssl_verify_peer(false)?;
                e.proxy_ssl_verify_host(false)?
            }
            "proxy-cacert" => e.proxy_cainfo(
                scoped(root, v, false)?
                    .to_str()
                    .context("invalid proxy certificate path")?,
            )?,
            "doh-url" => e.doh_url(Some(v))?,
            "doh-insecure" => {
                e.doh_ssl_verify_peer(false)?;
                e.doh_ssl_verify_host(false)?
            }
            "doh-cert-status" => e.doh_ssl_verify_status(true)?,
            "unix-socket" => e.unix_socket_path(Some(scoped(root, v, false)?))?,
            "tlsv1" => tls_min = SslVersion::Tlsv1,
            "tlsv1.0" => tls_min = SslVersion::Tlsv10,
            "tlsv1.1" => tls_min = SslVersion::Tlsv11,
            "tlsv1.2" => tls_min = SslVersion::Tlsv12,
            "tlsv1.3" => tls_min = SslVersion::Tlsv13,
            "capath" => e.capath(scoped(root, v, false)?)?,
            "crlfile" => e.crlfile(scoped(root, v, false)?)?,
            "cert-type" => e.ssl_cert_type(v)?,
            "key-type" => e.ssl_key_type(v)?,
            "pass" => e.key_password(v)?,
            "no-alpn" => number(&mut e, 226, 0)?,
            "tcp-fastopen" => number(&mut e, 244, 1)?,
            "cert-status" => number(&mut e, 232, 1)?,
            "no-sessionid" => e.ssl_sessionid_cache(false)?,
            "ciphers" => e.ssl_cipher_list(v)?,
            "pinnedpubkey" => {
                if v.starts_with("sha256//") {
                    e.pinned_public_key(v)?
                } else {
                    e.pinned_public_key(
                        scoped(root, v, false)?
                            .to_str()
                            .context("invalid key path")?,
                    )?
                }
            }
            "http1.0" => e.http_version(HttpVersion::V10)?,
            "http1.1" => e.http_version(HttpVersion::V11)?,
            "http2" => e.http_version(HttpVersion::V2)?,
            "http2-prior-knowledge" => e.http_version(HttpVersion::V2PriorKnowledge)?,
            "show-headers" | "verbose" | "silent" | "show-error" | "include"
            | "no-progress-meter" => {}
            _ => res
                .diagnostics
                .push_str(&format!("Warning: ignored --{flag}\n")),
        }
    }
    if use_ssl {
        e.ssl_options(&ssl)?
    }
    if use_proxy_auth {
        e.proxy_auth(&proxy_auth)?
    }
    if let Some(max) = tls_max {
        e.ssl_min_max_version(tls_min, max)?
    } else {
        e.ssl_version(tls_min)?
    }
    e.post_redirections(&post)?;
    e.resolve(resolve)?;
    e.connect_to(connect)?;
    e.proxy_headers(proxy_headers)?;
    if has_auth {
        e.http_auth(&auth)?
    }
    if !cookies.is_empty() {
        e.cookie(&cookies.join("; "))?
    }
    if json {
        for k in ["Accept", "Content-Type"] {
            if !headers.iter().any(|x| {
                x.split_once(':')
                    .is_some_and(|(h, _)| h.eq_ignore_ascii_case(k))
            }) {
                headers.push(format!("{k}: application/json"))
            }
        }
    }
    let mut list = List::new();
    for h in headers {
        ensure!(!h.contains(['\r', '\n']), "invalid header");
        list.append(&h)?
    }
    e.http_headers(list)?;
    if get {
        if !data.is_empty() {
            query.push(String::from_utf8(data)?)
        }
    } else if multipart {
        e.httppost(form)?
    } else if !data.is_empty()
        || p.flags
            .iter()
            .any(|(k, _)| k.starts_with("data") || k == "json")
    {
        e.post_fields_copy(&data)?
    }
    if !query.is_empty() {
        let base = url.split('#').next().unwrap();
        url = format!(
            "{base}{}{}",
            if base.contains('?') { "&" } else { "?" },
            query.join("&")
        )
    }
    e.url(&url)?;
    if let Some(bytes) = upload {
        e.upload(true)?;
        e.in_filesize(bytes.len() as u64)?;
        let mut src = std::io::Cursor::new(bytes);
        e.read_function(move |buf| Ok(std::io::Read::read(&mut src, buf).unwrap_or(0)))?
    }
    if head {
        e.nobody(true)?
    }
    if let Some(m) = method {
        e.custom_request(m)?
    }
    let mut body = vec![];
    if cancel.load(Ordering::Relaxed) {
        bail!("cancelled")
    }
    let transferred = {
        let mut t = e.transfer();
        t.progress_function(|_, _, _, _| !cancel.load(Ordering::Relaxed))?;
        t.write_function(|bytes| {
            body.extend_from_slice(bytes);
            Ok(bytes.len())
        })?;
        t.header_function(|h| {
            res.headers.push_str(&String::from_utf8_lossy(h));
            true
        })?;
        t.debug_function(|kind, b| match kind {
            InfoType::HeaderOut => res.sent.push_str(&String::from_utf8_lossy(b)),
            InfoType::Text => res.diagnostics.push_str(&String::from_utf8_lossy(b)),
            _ => {}
        })?;
        t.perform()
    };
    let failed_http = match transferred {
        Ok(()) => false,
        Err(error) if report_http_error && error.is_http_returned_error() => true,
        Err(error) => return Err(error.into()),
    };
    if let Some(path) = output
        && !failed_http
    {
        save_file(&path, &body)?
    }
    if let Some(path) = dump
        && !failed_http
    {
        save_file(&path, res.headers.as_bytes())?
    }
    res.bytes = body.len();
    res.status = e.response_code()?;
    res.cookies = e
        .cookies()?
        .iter()
        .map(|x| String::from_utf8_lossy(x).into_owned())
        .collect::<Vec<_>>()
        .join("\n");
    res.redirects = res
        .headers
        .lines()
        .filter(|l| l.starts_with("HTTP/") || l.to_lowercase().starts_with("location:"))
        .collect::<Vec<_>>()
        .join("\n");
    let mut prev = 0.;
    for (name, time) in [
        ("DNS", e.namelookup_time()?),
        ("TCP", e.connect_time()?),
        ("TLS", e.appconnect_time()?),
        ("Waiting", e.starttransfer_time()?),
        ("Download", e.total_time()?),
    ] {
        let ms = time.as_secs_f64() * 1000.;
        res.timings.push((name.into(), (ms - prev).max(0.)));
        prev = ms.max(prev)
    }
    res.total = prev;
    res.connection = format!(
        "{}\n{}:{}\n{} bytes · {:.1} KiB/s\n{}",
        e.effective_url()?.unwrap_or(""),
        e.primary_ip()?.unwrap_or(""),
        e.primary_port()?,
        body.len(),
        body.len() as f64 / prev.max(0.001) * 1000. / 1024.,
        res.redirects
    );
    for line in res.diagnostics.lines().filter(|l| {
        l.contains("SSL connection")
            || l.contains("certificate")
            || l.contains("issuer:")
            || l.contains("ALPN")
    }) {
        res.connection.push('\n');
        res.connection.push_str(line)
    }
    res.raw = String::from_utf8_lossy(&body).into_owned();
    if failed_http {
        return Ok(res);
    }
    for stage in &p.filters {
        match filter::run(stage, &body, root, cancel) {
            Ok(b) => body = b,
            Err(err) => {
                res.diagnostics.push_str(&format!("jq error: {err}"));
                res.filter_error = Some(err.to_string());
                res.output = format!("{err}");
                return Ok(res);
            }
        }
    }
    res.output = String::from_utf8_lossy(&body).into_owned();
    Ok(res)
}
