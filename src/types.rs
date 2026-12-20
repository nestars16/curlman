use crate::{editor::CurlmanWidget, error::Error, keys, parser, AppState};
use curl::easy::{Easy, Form};
use http::method::Method;
use nom_locate::LocatedSpan;
use std::{os::raw::c_long, str::FromStr, time::Duration};
use url::{form_urlencoded, Url};

pub struct LayoutParent {
    pub layout_idx: u32,
    pub layout_pos_idx: usize,
}

impl LayoutParent {
    pub fn new(layout_idx: u32, layout_pos_idx: usize) -> Self {
        Self {
            layout_pos_idx,
            layout_idx,
        }
    }
}

#[derive(Clone, Debug)]
pub struct TargetId(pub usize);

#[derive(Clone, Debug)]
pub struct DirectionArray(pub [Option<TargetId>; 4]);

impl DirectionArray {
    pub const NONE: Self = DirectionArray([None, None, None, None]);
}

pub struct PaneWidget {
    pub widget: Box<dyn CurlmanWidget<State = AppState>>,
    pub layout_idx: usize,
    pub available_directions: DirectionArray,
}

impl PaneWidget {
    pub fn new(
        widget: Box<dyn CurlmanWidget<State = AppState>>,
        layout_id: usize,
        available_directions: DirectionArray,
    ) -> Self {
        PaneWidget {
            widget,
            layout_idx: layout_id,
            available_directions,
        }
    }
}

pub struct Pane {
    pub layout_parent: Option<LayoutParent>,
    pub layout_id: u32,
    pub available_directions: DirectionArray,
    pub widgets: Vec<PaneWidget>,
}

impl Pane {
    pub fn new(
        widgets: Vec<PaneWidget>,
        parent: Option<LayoutParent>,
        layout_id: u32,
        available_directions: DirectionArray,
    ) -> Self {
        Pane {
            widgets,
            layout_parent: parent,
            layout_id,
            available_directions,
        }
    }

    pub fn get_next_widget_idx(
        &self,
        current_widget_idx: usize,
        direction_to_move: keys::Direction,
    ) -> Option<usize> {
        let widget = self.widgets.get(current_widget_idx)?;

        let new_widget_id = widget.available_directions.0[direction_to_move as usize].clone()?;

        Some(new_widget_id.0)
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum RequestAuthType {
    Basic,
    Digest,
}

#[derive(Clone, Debug, PartialEq)]
pub struct RequestInfoBuilder {
    pub headers: Vec<String>,
    pub url: Option<String>,
    pub method: Method,
    pub regular_data: Option<Vec<u8>>,
    pub user: Option<String>,
    pub flags: Vec<CurlFlag>,
    pub auth_type: Option<RequestAuthType>,
    pub url_queries: Option<Vec<String>>,
    pub form_chunks: Option<Vec<String>>,
}

impl Default for RequestInfoBuilder {
    fn default() -> Self {
        Self {
            url: None,
            url_queries: None,
            headers: Vec::new(),
            method: Method::GET,
            flags: vec![],
            form_chunks: None,
            regular_data: None,
            user: None,
            auth_type: None,
        }
    }
}

impl RequestInfoBuilder {
    fn append_url_queries(url_queries: &[String], url: &mut String) {
        if url.contains('?') && !url.ends_with('&') {
            url.push('&');
        } else {
            url.push('?');
        }

        for query in url_queries {
            url.push_str(&query)
        }
    }

    pub fn build(self) -> Result<RequestInfo, Error> {
        let Some(mut url) = self.url else {
            return Err(Error::MissingUrl);
        };

        if let Some(queries) = self.url_queries {
            Self::append_url_queries(&queries, &mut url);
        }

        let mut body = RequestPayload::None;

        if let Some(data) = self.regular_data {
            body = RequestPayload::Raw(data)
        }

        let mut username: Option<String> = None;
        let mut password: Option<String> = None;

        if let Some(user) = self.user {
            if let Some((username_s, password_s)) = user.split_once('.') {
                username = Some(username_s.to_string());
                password = Some(password_s.to_string());
            }
        }

        let (mut flags, inline_cookies, cookie_file) =
            self.flags
                .into_iter()
                .fold((Vec::new(), Vec::new(), None), |mut acc, flag| {
                    match flag {
                        CurlFlag {
                            flag_type: CurlFlagType::SetCookie,
                            value: Some(cookie),
                        } if cookie.contains('=') => acc.1.push(cookie),
                        CurlFlag {
                            flag_type: CurlFlagType::SetCookie,
                            value: Some(cookie),
                        } => acc.2 = Some(cookie),
                        other => acc.0.push(other),
                    }
                    acc
                });

        if let Some(file_cookie_source) = cookie_file {
            flags.push(CurlFlag::new(
                CurlFlagType::SetCookie,
                Some(file_cookie_source),
            ));
        } else if !inline_cookies.is_empty() {
            flags.push(CurlFlag::new(
                CurlFlagType::SetCookie,
                Some(inline_cookies.join("; ")),
            ));
        }

        if let Some(form_chunks) = self.form_chunks {
            let form_data: Vec<(String, FormChunkType)> = form_chunks
                .into_iter()
                .flat_map(|chunk| {
                    chunk.split_once('=').map(|(name, content)| {
                        let value = content
                            .strip_prefix('@')
                            .or_else(|| content.strip_prefix('<'))
                            .map(|path| FormChunkType::File(path.to_string()))
                            .unwrap_or_else(|| FormChunkType::Raw(content.to_string()));

                        (name.to_string(), value)
                    })
                })
                .collect();

            if !form_data.is_empty() {
                body = RequestPayload::Form(form_data);
            }
        }

        let output = RequestInfo {
            headers: self.headers,
            method: self.method,
            url,
            body,
            flags,
            username,
            password,
        };

        Ok(output)
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum FormChunkType {
    Raw(String),
    File(String),
}

#[derive(Clone, Debug, PartialEq)]
pub enum RequestPayload {
    None,
    Raw(Vec<u8>),
    Form(Vec<(String, FormChunkType)>),
}

#[derive(Clone, Debug, PartialEq)]
pub struct RequestInfo {
    pub headers: Vec<String>,
    pub url: String,
    pub method: Method,
    pub body: RequestPayload,
    pub flags: Vec<CurlFlag>,
    pub username: Option<String>,
    pub password: Option<String>,
}

impl RequestInfo {
    pub fn default_with_url(url: String) -> Self {
        Self {
            url: url,
            ..Default::default()
        }
    }
}

impl Default for RequestInfo {
    fn default() -> Self {
        Self {
            headers: Vec::new(),
            method: Method::GET,
            url: "".to_string(),
            body: RequestPayload::None,
            flags: vec![],
            username: None,
            password: None,
        }
    }
}

#[derive(PartialEq, Debug, Clone)]
pub enum CurlFlagType {
    IgnoreContentLength,
    Get,
    Compressed,
    Head,
    Insecure,
    UserAgent,
    Method,
    Header,
    Data,
    Json,
    ConnectionTimeout,
    BasicAuth,
    SetCookie,
    WriteCookie,
    DataBinary,
    DataRaw,
    Raw,
    DataUrlEncode,
    Referer,
    Digest,
    User,
    Follow,
    Form,
    FormEscape,
    FormString,
    Http09,
    Http1,
    Http11,
    Http2,
    Http2PriorKnowledge,
    Http3,
    KeepAliveTime,
    Interface,
    LimitRate,
    SpeedLimit,
    Location,
    LocationTrusted,
    MaxTime,
    Oauth2Bearer,
    RetryDelay,
    RetryMaxTime,
    SpeedTime,
    Url,
    UrlQuery,
    MaxRedirs,
}

impl CurlFlagType {
    pub fn needs_value(&self) -> bool {
        match self {
            CurlFlagType::Insecure => false,
            CurlFlagType::Method => true,
            CurlFlagType::Header => true,
            CurlFlagType::Data => true,
            CurlFlagType::Json => true,
            CurlFlagType::ConnectionTimeout => true,
            CurlFlagType::BasicAuth => false,
            CurlFlagType::SetCookie => true,
            CurlFlagType::WriteCookie => true,
            CurlFlagType::DataBinary => true,
            CurlFlagType::DataRaw => true,
            CurlFlagType::Raw => false,
            CurlFlagType::DataUrlEncode => true,
            CurlFlagType::Digest => false,
            CurlFlagType::User => true,
            CurlFlagType::Follow => false,
            CurlFlagType::Form => true,
            CurlFlagType::FormEscape => true,
            CurlFlagType::FormString => true,
            CurlFlagType::Head => false,
            CurlFlagType::Http09 => false,
            CurlFlagType::Http1 => false,
            CurlFlagType::Http11 => false,
            CurlFlagType::Http2 => false,
            CurlFlagType::Http2PriorKnowledge => false,
            CurlFlagType::Http3 => false,
            CurlFlagType::KeepAliveTime => true,
            CurlFlagType::Interface => true,
            CurlFlagType::LimitRate => true,
            CurlFlagType::SpeedLimit => true,
            CurlFlagType::Location => false,
            CurlFlagType::LocationTrusted => false,
            CurlFlagType::MaxTime => true,
            CurlFlagType::Oauth2Bearer => true,
            CurlFlagType::RetryDelay => true,
            CurlFlagType::RetryMaxTime => true,
            CurlFlagType::SpeedTime => true,
            CurlFlagType::Url => true,
            CurlFlagType::UrlQuery => true,
            CurlFlagType::Referer => true,
            CurlFlagType::UserAgent => true,
            CurlFlagType::MaxRedirs => true,
            CurlFlagType::Get => false,
            CurlFlagType::Compressed => false,
            CurlFlagType::IgnoreContentLength => false,
        }
    }
}

#[derive(PartialEq, Debug, Clone)]
pub struct CurlFlag {
    pub flag_type: CurlFlagType,
    pub value: Option<String>,
}

impl CurlFlag {
    fn set_follow_mode(handle: &Easy, mode: c_long) -> curl_sys::CURLcode {
        unsafe { curl_sys::curl_easy_setopt(handle.raw(), curl_sys::CURLOPT_FOLLOWLOCATION, mode) }
    }

    pub fn new(flag_type: CurlFlagType, value: Option<String>) -> Self {
        Self { flag_type, value }
    }

    pub fn modify_curl_handle(self, handle: &mut Easy) {
        match &self.flag_type {
            CurlFlagType::Insecure => {
                let _ = handle.ssl_verify_host(false);
                let _ = handle.ssl_verify_peer(false);
            }
            CurlFlagType::ConnectionTimeout => {
                if let Some(Ok(timeout_val)) = self.value.as_deref().map(FromStr::from_str) {
                    let _ = handle.connect_timeout(Duration::from_secs(timeout_val));
                }
            }
            CurlFlagType::Compressed => {
                let _ = handle.accept_encoding("");
            }
            CurlFlagType::WriteCookie => {
                if let Some(value) = self.value {
                    let _ = handle.cookie_jar(value);
                }
            }
            CurlFlagType::Http09 => {
                let _ = handle.http_09_allowed(true);
            }
            CurlFlagType::Http1 => {
                let _ = handle.http_version(curl::easy::HttpVersion::V10);
            }
            CurlFlagType::Http11 => {
                let _ = handle.http_version(curl::easy::HttpVersion::V11);
            }
            CurlFlagType::Http2 => {
                let _ = handle.http_version(curl::easy::HttpVersion::V2);
            }
            CurlFlagType::Http2PriorKnowledge => {
                let _ = handle.http_version(curl::easy::HttpVersion::V2PriorKnowledge);
            }
            CurlFlagType::Http3 => {
                let _ = handle.http_version(curl::easy::HttpVersion::V3);
            }
            CurlFlagType::KeepAliveTime => {
                let _ = handle.tcp_keepalive(true);
                if let Some(Ok(keepalive_time)) = self.value.as_deref().map(FromStr::from_str) {
                    let _ = handle.tcp_keepidle(Duration::from_secs(keepalive_time));
                }
            }
            CurlFlagType::Interface => {
                if let Some(value) = self.value {
                    let _ = handle.interface(&value);
                }
            }
            CurlFlagType::LimitRate => {
                if let Some(value) = self.value {
                    if let Ok((_, speed)) = parser::parse_limit_rate_speed(&value) {
                        let _ = handle.max_recv_speed(speed);
                        let _ = handle.max_send_speed(speed);
                    }
                }
            }
            CurlFlagType::SpeedTime => {
                if let Some(Ok(time_limit)) = self.value.as_deref().map(FromStr::from_str) {
                    let _ = handle.low_speed_time(Duration::from_secs(time_limit));
                }
            }
            CurlFlagType::SpeedLimit => {
                if let Some(Ok(speed_limit)) = self.value.as_deref().map(FromStr::from_str) {
                    let _ = handle.low_speed_limit(speed_limit);
                }
            }
            CurlFlagType::Follow => {
                // CURLOPT_FOLLOWLOCATION mode 2 maps to curl --follow semantics
                let response = Self::set_follow_mode(handle, 2);
                if response != curl_sys::CURLE_OK {
                    let _ = handle.follow_location(true);
                }
            }
            CurlFlagType::Location => {
                let _ = handle.follow_location(true);
            }
            CurlFlagType::LocationTrusted => {
                let _ = handle.follow_location(true);
                let _ = handle.unrestricted_auth(true);
            }
            CurlFlagType::MaxTime => {
                if let Some(Ok(timeout_val)) = self.value.as_deref().map(FromStr::from_str) {
                    let _ = handle.timeout(Duration::from_secs(timeout_val));
                }
            }
            CurlFlagType::MaxRedirs => {
                if let Some(Ok(max_redirections)) = self.value.as_deref().map(FromStr::from_str) {
                    let _ = handle.max_redirections(max_redirections);
                }
            }
            CurlFlagType::UserAgent => {
                if let Some(user_agent) = self.value {
                    let _ = handle.useragent(&user_agent);
                }
            }
            CurlFlagType::SetCookie => {
                //TODO make this handle multiple cookies
                if let Some(cookie) = self.value {
                    let _ = handle.cookie(&cookie);
                }
            }
            CurlFlagType::Referer => {
                if let Some(referer) = self.value {
                    let _ = handle.referer(&referer);
                }
            }
            CurlFlagType::Raw => {
                let _ = handle.http_content_decoding(false);
                let _ = handle.http_transfer_decoding(false);
            }
            CurlFlagType::IgnoreContentLength => {
                let _ = handle.ignore_content_length(true);
            }

            _ => {}
        }
    }
}

impl FromStr for CurlFlagType {
    type Err = String;
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        match s {
            "--basic" => Ok(CurlFlagType::BasicAuth),
            "--connect-timeout" => Ok(CurlFlagType::ConnectionTimeout),
            "--compressed" => Ok(CurlFlagType::Compressed),
            "--raw" => Ok(CurlFlagType::Raw),
            "--ignore-content-length" => Ok(CurlFlagType::IgnoreContentLength),
            "-b" | "--cookie" => Ok(CurlFlagType::SetCookie),
            "-c" | "--cookie-jar" => Ok(CurlFlagType::WriteCookie),
            "-d" | "--data" | "--data-ascii" => Ok(Self::Data),

            "--data-binary" => Ok(Self::DataBinary),
            "--max-redirs" => Ok(Self::MaxRedirs),
            "--data-raw" => Ok(Self::DataRaw),
            "--data-urlencode" => Ok(Self::DataUrlEncode),
            "--digest" => Ok(Self::Digest),
            "--follow" => Ok(Self::Follow),
            "-F" | "--form" => Ok(Self::Form),
            "--form-escape" => Ok(Self::FormEscape),
            "--form-string" => Ok(Self::FormString),

            "-H" | "--header" => Ok(Self::Header),
            "--http0.9" => Ok(Self::Http09),
            "-0" | "--http1.0" => Ok(Self::Http1),
            "--http1.1" => Ok(Self::Http11),
            "--http2" => Ok(Self::Http2),
            "--http2-prior-knowledge" => Ok(Self::Http2PriorKnowledge),
            "--http3" => Ok(Self::Http3),
            "--insecure" | "-k" => Ok(CurlFlagType::Insecure),
            "--interface" => Ok(Self::Interface),
            "--json" => Ok(Self::Json),
            "--keepalive-time" => Ok(Self::KeepAliveTime),
            "--limit-rate" => Ok(Self::LimitRate),
            "-L" | "--location" => Ok(Self::Location),
            "--location-trusted" => Ok(Self::LocationTrusted),
            "-m" | "--max-time" => Ok(Self::MaxTime),
            "--oauth2-bearer" => Ok(Self::Oauth2Bearer),
            "-e" | "--referer" => Ok(Self::Referer),
            "-X" | "--request" => Ok(Self::Method),
            "--retry-delay" => Ok(Self::RetryDelay),
            "--retry-max-time" => Ok(Self::RetryMaxTime),
            "-Y" | "--speed-limit" => Ok(Self::SpeedLimit),
            "-y" | "--speed-time" => Ok(Self::SpeedTime),
            "-A" | "--user-agent" => Ok(Self::UserAgent),
            "--url" => Ok(Self::Url),
            "--url-query" => Ok(Self::UrlQuery),
            "-u" | "--user" => Ok(Self::User),
            _ => Err(s.to_string()),
        }
    }
}

pub type Span<'a> = LocatedSpan<&'a str>;

#[derive(Debug, PartialEq)]
pub struct CurlmanToken<'a> {
    pub token_type: CurlmanTokenType,
    pub lexeme: &'a str,
    pub span: Span<'a>,
}

#[derive(Debug, PartialEq)]
pub enum CurlmanIr {
    Flag {
        flag_token_idx: usize,
        value_token_idx: Option<usize>,
        value: CurlFlag,
    },
    Url {
        token_idx: usize,
        value: Url,
    },
}

impl CurlmanIr {
    fn ensure_header(req: &mut RequestInfoBuilder, header_name: &str, header_value: &str) {
        let header_prefix = format!("{}:", header_name.to_ascii_lowercase());
        let has_header = req
            .headers
            .iter()
            .any(|header| header.to_ascii_lowercase().starts_with(&header_prefix));
        if !has_header {
            req.headers.push(format!("{header_name}: {header_value}"));
        }
    }

    fn append_to_data(req: &mut RequestInfoBuilder, value: String) {
        let mut bytes = value.into_bytes();
        match req.regular_data.as_mut() {
            Some(body) => {
                if !body.is_empty() {
                    body.push(b'&');
                }
                body.append(&mut bytes);
            }
            None => {
                req.regular_data = Some(bytes);
            }
        }
    }

    pub fn modify_request_builder(self, req: &mut RequestInfoBuilder) {
        match self {
            Self::Url { value, .. } => req.url = Some(value.to_string()),
            CurlmanIr::Flag { value: flag, .. } => match flag.flag_type {
                CurlFlagType::Insecure
                | CurlFlagType::ConnectionTimeout
                | CurlFlagType::WriteCookie
                | CurlFlagType::Follow
                | CurlFlagType::Http09
                | CurlFlagType::Http1
                | CurlFlagType::Http11
                | CurlFlagType::Http2
                | CurlFlagType::Http2PriorKnowledge
                | CurlFlagType::Http3
                | CurlFlagType::KeepAliveTime
                | CurlFlagType::Interface
                | CurlFlagType::LimitRate
                | CurlFlagType::SpeedLimit
                | CurlFlagType::Location
                | CurlFlagType::LocationTrusted
                | CurlFlagType::MaxTime
                | CurlFlagType::RetryDelay
                | CurlFlagType::RetryMaxTime
                | CurlFlagType::SpeedTime
                | CurlFlagType::MaxRedirs
                | CurlFlagType::UserAgent
                | CurlFlagType::SetCookie
                | CurlFlagType::Referer
                | CurlFlagType::Compressed
                | CurlFlagType::Raw
                | CurlFlagType::IgnoreContentLength => {
                    req.flags.push(flag);
                }
                CurlFlagType::Get => {
                    req.method = Method::GET;
                }
                CurlFlagType::Head => {
                    req.method = Method::HEAD;
                }
                CurlFlagType::User => {
                    if let Some(value) = flag.value {
                        req.user = Some(value.to_string())
                    }
                }
                CurlFlagType::Method => {
                    let method_string = flag.value.unwrap_or("GET".to_string());
                    req.method = Method::from_str(&method_string).unwrap_or(Method::GET);
                }
                CurlFlagType::Header => {
                    if let Some(header) = flag.value {
                        req.headers.push(header)
                    }
                }
                CurlFlagType::Data => {
                    if let Some(value) = flag.value {
                        Self::ensure_header(
                            req,
                            "Content-Type",
                            "application/x-www-form-urlencoded",
                        );

                        let processed_value = if let Some(filename) = value.strip_prefix("@") {
                            std::fs::read_to_string(filename)
                                .unwrap_or("".to_string())
                                .replace("\r\n", "")
                                .replace("\n", "")
                                .replace("\0", "")
                        } else {
                            value
                        };

                        Self::append_to_data(req, processed_value);
                    }
                }
                CurlFlagType::DataBinary => {
                    if let Some(value) = flag.value {
                        Self::ensure_header(
                            req,
                            "Content-Type",
                            "application/x-www-form-urlencoded",
                        );

                        let processed_value = if let Some(filename) = value.strip_prefix("@") {
                            std::fs::read_to_string(filename).unwrap_or("".to_string())
                        } else {
                            value
                        };

                        Self::append_to_data(req, processed_value);
                    }
                }
                CurlFlagType::DataRaw => {
                    if let Some(value) = flag.value {
                        Self::ensure_header(
                            req,
                            "Content-Type",
                            "application/x-www-form-urlencoded",
                        );

                        Self::append_to_data(req, value);
                    }
                }
                CurlFlagType::DataUrlEncode => {
                    if let Some(value) = flag.value {
                        Self::ensure_header(
                            req,
                            "Content-Type",
                            "application/x-www-form-urlencoded",
                        );

                        let (name, content) = parser::parse_data_urlencode_name_and_content(value);

                        let encoded_content: String =
                            form_urlencoded::byte_serialize(content.as_bytes()).collect();

                        let encoded = match name {
                            Some(name) => format!("{name}={encoded_content}"),
                            None => encoded_content,
                        };

                        Self::append_to_data(req, encoded);
                    }
                }
                CurlFlagType::Json => {
                    Self::ensure_header(req, "Content-Type", "application/json");
                    Self::ensure_header(req, "Accept", "application/json");

                    let value = flag.value.unwrap_or_default();
                    match req.regular_data.as_mut() {
                        Some(body) => body.extend_from_slice(value.as_bytes()),
                        None => req.regular_data = Some(value.into_bytes()),
                    }
                }
                CurlFlagType::Form | CurlFlagType::FormEscape | CurlFlagType::FormString => {
                    if let Some(val) = flag.value {
                        match &mut req.form_chunks {
                            Some(form_chunks) => form_chunks.push(val),
                            None => req.form_chunks = Some(vec![val]),
                        }
                    }
                }
                CurlFlagType::Oauth2Bearer => {
                    if let Some(value) = flag.value {
                        req.headers.push(format!("Authorization: Bearer {value}"))
                    }
                }
                CurlFlagType::Url => {
                    if let Some(value) = flag.value {
                        req.url = Some(value)
                    }
                }
                CurlFlagType::BasicAuth => req.auth_type = Some(RequestAuthType::Basic),
                CurlFlagType::Digest => req.auth_type = Some(RequestAuthType::Digest),
                CurlFlagType::UrlQuery => {
                    if let Some(val) = flag.value {
                        match &mut req.url_queries {
                            Some(queries) => queries.push(val),
                            None => req.url_queries = Some(vec![val]),
                        }
                    }
                }
            },
        }
    }
}

impl<'a> CurlmanToken<'a> {
    pub fn from_span(input: Span<'a>, token_type: CurlmanTokenType) -> Self {
        let s: &str = *input.fragment();

        Self {
            token_type,
            lexeme: s,
            span: input,
        }
    }
}

#[derive(Debug, PartialEq)]
pub enum CurlmanTokenType {
    Flag,
    ShortFlag,
    Word,
    String,
}

#[derive(Debug)]
pub enum EditorParserState<'a> {
    ExpectingCurl,
    ExpectingUrl,
    ExpectingParamKey,
    ExpectingParamValueStart,
    ExpectingParamValueEnd(&'a str),
}
