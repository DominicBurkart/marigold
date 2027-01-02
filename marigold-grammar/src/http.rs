//! Code generation for `std.net.http`. The runtime is in `marigold_impl::net::http`, so the
//! generated code only describes a configuration.

use pest::iterators::Pair;
use pest::Parser;

use crate::nodes::{
    InputCount, InputFunctionNode, InputVariability, OutputFunctionNode, StreamFunctionKind,
    StreamFunctionNode,
};
use crate::parser::{MarigoldPestParser, Rule};

const SERVER: &str = "::marigold::marigold_impl::net::http::server";
const CLIENT: &str = "::marigold::marigold_impl::net::http::client";
const GET: &str = "std.net.http.get";
const POST: &str = "std.net.http.post";

fn first<'a>(pair: Pair<'a, Rule>, name: &str) -> Result<Pair<'a, Rule>, String> {
    pair.into_inner()
        .next()
        .ok_or_else(|| format!("{name}: incomplete syntax"))
}

fn positive(name: &str, option: &str, value: &str) -> Result<u64, String> {
    match value.parse::<u64>() {
        Ok(number) if number > 0 && number <= u64::from(u32::MAX) => Ok(number),
        _ => Err(format!(
            "{name}: {option} must be between 1 and {}",
            u32::MAX
        )),
    }
}

/// A `Duration` expression for `30s` or `500ms`.
fn duration(name: &str, value: &str) -> Result<String, String> {
    let (number, constructor) = match value.strip_suffix("ms") {
        Some(number) => (number, "from_millis"),
        None => (value.trim_end_matches('s'), "from_secs"),
    };
    let number = positive(name, "timeout", number)?;
    Ok(format!("::std::time::Duration::{constructor}({number}u64)"))
}

/// The number of bytes of `100`, `64kb` or `1mb`.
fn byte_size(name: &str, value: &str) -> Result<u64, String> {
    let (number, unit) = match (value.strip_suffix("kb"), value.strip_suffix("mb")) {
        (Some(number), _) => (number, 1024),
        (_, Some(number)) => (number, 1024 * 1024),
        _ => (value, 1),
    };
    let bytes = positive(name, "max", number)?.saturating_mul(unit);
    positive(name, "max", &bytes.to_string())
}

/// The configuration calls for the options of `serve`, `publish`, `get` or `post`.
fn options<'a>(name: &str, pairs: impl Iterator<Item = Pair<'a, Rule>>) -> Result<String, String> {
    let mut config = String::new();
    let mut seen = Vec::new();
    for option in pairs {
        let option = first(option, name)?;
        let rule = option.as_rule();
        let text = option.as_str();
        let option_name = text.split('=').next().unwrap_or(text).trim();
        if seen.contains(&rule) {
            return Err(format!("{name}: {option_name} is given twice"));
        }
        seen.push(rule);
        let mut values = option.into_inner().map(|value| value.as_str());
        let value = values
            .next()
            .ok_or_else(|| format!("{name}: {option_name} has no value"))?;
        let call = match rule {
            Rule::http_version => {
                let version = match value {
                    "1" | "1.1" => "Http1",
                    "2" => "Http2",
                    "3" => "Http3",
                    other => return Err(format!("{name}: unsupported version {other}")),
                };
                format!(".version(::marigold::marigold_impl::net::http::Version::{version})")
            }
            Rule::http_tls => {
                let key = values
                    .next()
                    .ok_or_else(|| format!("{name}: cert_files needs a key"))?;
                format!(".tls({value}, {key})")
            }
            Rule::http_max_requests => {
                format!(".max_requests({}u64)", positive(name, option_name, value)?)
            }
            Rule::http_max_in_flight => format!(
                ".max_in_flight({}usize)",
                positive(name, option_name, value)?
            ),
            Rule::http_ca => format!(".ca({value})"),
            Rule::http_timeout => format!(".timeout({})", duration(name, value)?),
            Rule::http_max if name == GET => {
                format!(".max_bytes({}usize)", byte_size(name, value)?)
            }
            Rule::http_max => format!(".max_body_bytes({}usize)", byte_size(name, value)?),
            Rule::http_callers => {
                format!(".callers({}usize)", positive(name, option_name, value)?)
            }
            other => return Err(format!("{name}: unknown option {other:?}")),
        };
        config.push_str(&call);
    }
    let listens = name != GET && name != POST;
    if listens && config.contains("Version::Http3)") && !seen.contains(&Rule::http_tls) {
        return Err(format!(
            "{name}: version=3 needs tls=std.net.tls.cert_files(..)"
        ));
    }
    Ok(config)
}

fn path<'a>(name: &str, value: &'a str) -> Result<&'a str, String> {
    if value.starts_with("\"/") {
        Ok(value)
    } else {
        Err(format!("{name}: a path must start with '/'"))
    }
}

/// `std.net.http.serve(..).METHOD(..)[.ack()]`
pub(crate) fn server_input(pair: Pair<Rule>) -> Result<InputFunctionNode, String> {
    const NAME: &str = "std.net.http.serve";
    let mut address = None;
    let mut method = None;
    let mut route = None;
    let mut codec = None;
    let mut ack = false;
    let mut config_options = Vec::new();
    for part in pair.into_inner() {
        match part.as_rule() {
            Rule::quoted_string if address.is_none() => address = Some(part.as_str()),
            Rule::quoted_string => route = Some(path(NAME, part.as_str())?),
            Rule::http_route_method => method = Some(part.as_str().to_uppercase()),
            Rule::http_body_codec => codec = Some(part),
            Rule::http_ack => ack = true,
            _ => config_options.push(part),
        }
    }
    let (Some(address), Some(method), Some(route), Some(codec)) = (address, method, route, codec)
    else {
        return Err(format!("{NAME}: incomplete route"));
    };
    let (format, item) = body_codec(codec);
    let function = match (ack, format) {
        (true, format) => format!("ingest_{format}"),
        (false, "csv") => {
            return Err(format!(
                "{NAME}: a csv body holds many records, so it cannot be answered one to one; \
                 add .ack() after the route"
            ))
        }
        (false, format) => format!("exchange_{format}"),
    };
    let config = options(NAME, config_options.into_iter())?;
    Ok(InputFunctionNode {
        variability: InputVariability::Variable,
        input_count: InputCount::Unknown,
        code: format!(
            "{SERVER}::{function}{item}({SERVER}::Config::new({address})\
             .route(\"{method}\", {route}){config}).await"
        ),
        layout: Vec::new(),
        request: !ack,
    })
}

/// The body codec as a format and, for a typed one, its turbofish.
fn body_codec(codec: Pair<Rule>) -> (&'static str, String) {
    let mut format = "raw";
    let mut item = String::new();
    for part in codec.into_inner() {
        match part.as_rule() {
            Rule::http_codec_name if part.as_str() == "json" => format = "json",
            Rule::http_codec_name => format = "csv",
            Rule::http_codec_type => item = format!("::<{}>", part.as_str()),
            _ => {}
        }
    }
    (format, item)
}

/// `client::Request::new(url)` with its options.
fn request<'a>(
    name: &str,
    url: &str,
    pairs: impl Iterator<Item = Pair<'a, Rule>>,
) -> Result<String, String> {
    let config = options(name, pairs)?;
    if config.contains("Version::Http3)") && !url.starts_with("\"https://") {
        return Err(format!("{name}: version=3 needs an https URL"));
    }
    Ok(format!("{CLIENT}::Request::new({url}){config}"))
}

/// `std.net.http.get(url, codec[, option]*)`
pub(crate) fn get(pair: Pair<Rule>) -> Result<InputFunctionNode, String> {
    let mut inner = pair.into_inner();
    let (Some(url), Some(codec)) = (inner.next(), inner.next()) else {
        return Err(format!("{GET}: incomplete arguments"));
    };
    let (format, item) = body_codec(codec);
    let request = request(GET, url.as_str(), inner)?;
    Ok(InputFunctionNode {
        variability: InputVariability::Variable,
        input_count: InputCount::Unknown,
        code: format!("{request}.get_{format}{item}()"),
        layout: Vec::new(),
        request: false,
    })
}

/// `std.net.http.post(url, format[, option]*)`
pub(crate) fn post(pair: Pair<Rule>) -> Result<OutputFunctionNode, String> {
    let mut inner = pair.into_inner();
    let (Some(url), Some(format)) = (inner.next(), inner.next()) else {
        return Err(format!("{POST}: incomplete arguments"));
    };
    let format = match format.as_str() {
        "json" => "json",
        "csv" => "csv",
        _ => "raw",
    };
    let request = request(POST, url.as_str(), inner)?;
    Ok(OutputFunctionNode {
        stream_prefix: "{ let stream_to_write = ".to_string(),
        stream_postfix: format!("; {CLIENT}::post_{format}(stream_to_write, {request}) }}"),
        returning: false,
    })
}

/// A stage on a stream of requests. Only `map` keeps one answer for each request.
pub(crate) fn request_stage(pair: Pair<Rule>) -> Result<StreamFunctionNode, String> {
    let stage = first(pair, "stream function")?;
    if stage.as_rule() != Rule::map_fn {
        let text = stage.as_str();
        return Err(format!(
            "{}: every request must be answered, so only map may come before respond; \
             to process requests without answering them one to one, add .ack() after the route",
            text.split('(').next().unwrap_or(text)
        ));
    }
    let function = first(stage, "map")?.as_str();
    Ok(StreamFunctionNode {
        kind: StreamFunctionKind::Map,
        code: format!("map(|exchange| exchange.map({function}))"),
    })
}

/// `respond` ends a stream of requests, and nothing else does.
pub(crate) fn check_output(request: bool, output: &Pair<Rule>) -> Result<(), String> {
    let responds = output
        .clone()
        .into_inner()
        .next()
        .is_some_and(|out| out.as_rule() == Rule::net_http_respond_fn);
    match (request, responds) {
        (true, false) => Err(
            "a stream of requests must end in respond; add .ack() after the route to \
             process requests without answering them one to one"
                .to_string(),
        ),
        (false, true) => Err(
            "respond needs the requests of a std.net.http.serve route without .ack()".to_string(),
        ),
        _ => Ok(()),
    }
}

pub(crate) fn reject_requests(input: &InputFunctionNode, place: &str) -> Result<(), String> {
    if input.request {
        return Err(format!(
            "std.net.http.serve without .ack() cannot be used in {place}"
        ));
    }
    Ok(())
}

fn sink(call: String) -> OutputFunctionNode {
    OutputFunctionNode {
        stream_prefix: "{ let stream_to_write = ".to_string(),
        stream_postfix: format!("; {SERVER}::{call} }}"),
        returning: false,
    }
}

/// `respond(format[, status=N])`
pub(crate) fn respond(pair: Pair<Rule>) -> Result<OutputFunctionNode, String> {
    let mut inner = pair.into_inner();
    let format = match inner.next().map(|format| format.as_str()) {
        Some("json") => "json",
        _ => "raw",
    };
    let status = match inner.next() {
        None => 200,
        Some(status) => {
            let value = first(status, "respond")?.as_str();
            match value.parse::<u16>() {
                Ok(status @ 200..=599) => status,
                _ => {
                    return Err(format!(
                        "respond: status {value} is not between 200 and 599"
                    ))
                }
            }
        }
    };
    Ok(sink(format!(
        "respond_{format}(stream_to_write, {status}u16)"
    )))
}

/// `std.net.http.publish(address, format[, option]*)`
pub(crate) fn publish(pair: Pair<Rule>) -> Result<OutputFunctionNode, String> {
    const NAME: &str = "std.net.http.publish";
    let mut inner = pair.into_inner();
    let mut next = || {
        inner
            .next()
            .ok_or_else(|| format!("{NAME}: incomplete arguments"))
    };
    let address = next()?.as_str();
    let format = match next()?.as_str() {
        "json" => "json",
        "csv" => "csv",
        _ => "raw",
    };
    let mut route = String::new();
    let mut rest = Vec::new();
    for option in inner {
        let value = first(option.clone(), NAME)?;
        if value.as_rule() == Rule::http_path {
            if !route.is_empty() {
                return Err(format!("{NAME}: path is given twice"));
            }
            let value = path(NAME, first(value, NAME)?.as_str())?;
            route = format!(".route(\"GET\", {value})");
        } else {
            rest.push(option);
        }
    }
    let config = options(NAME, rest.into_iter())?;
    Ok(sink(format!(
        "publish_{format}(stream_to_write, {SERVER}::Config::new({address}){route}{config})"
    )))
}

pub(crate) fn required_features(source: &str) -> Vec<&'static str> {
    let Ok(pairs) = MarigoldPestParser::parse(Rule::program, source) else {
        return Vec::new();
    };
    let (mut server, mut client, mut http2, mut http3) = (false, false, false, false);
    for pair in pairs.flatten() {
        match pair.as_rule() {
            Rule::net_http_serve_input | Rule::net_http_publish_fn | Rule::net_http_respond_fn => {
                server = true
            }
            Rule::net_http_get_input | Rule::net_http_post_fn => client = true,
            Rule::http_version_number => {
                http2 |= pair.as_str() == "2";
                http3 |= pair.as_str() == "3";
            }
            _ => {}
        }
    }
    [
        (server, "net-http-server"),
        (client, "net-http"),
        (http2, "net-http2"),
        (http3, "net-http3"),
    ]
    .into_iter()
    .filter_map(|(used, feature)| used.then_some(feature))
    .collect()
}

#[cfg(test)]
mod tests {
    use crate::parser::parse_marigold;

    fn generated(program: &str) -> String {
        let code = parse_marigold(program).unwrap_or_else(|e| panic!("{program}: {e}"));
        // `Config` paths are long; compare without them.
        code.replace("::marigold::marigold_impl::net::http::", "")
    }

    #[test]
    fn a_route_with_replies() {
        let code = generated(
            r#"struct Row { a: i32 }
std.net.http.serve(":80", max_requests=2, version=1.1, timeout=500ms, max_in_flight=3,
        tls=std.net.tls.cert_files("c", "k"))
    .patch("/in", json<Row>, max=16kb)
    .map(double)
    .respond(json, status=201)"#,
        );
        assert!(
            code.contains(
                r#"server::exchange_json::<Row>(server::Config::new(":80").route("PATCH", "/in").max_requests(2u64).version(Version::Http1).timeout(::std::time::Duration::from_millis(500u64)).max_in_flight(3usize).tls("c", "k").max_body_bytes(16384usize)).await"#
            ),
            "{code}"
        );
        assert!(
            code.contains("map(|exchange| exchange.map(double))"),
            "{code}"
        );
        assert!(
            code.contains("server::respond_json(stream_to_write, 201u16)"),
            "{code}"
        );
    }

    #[test]
    fn ingest_and_publish() {
        let code = generated(
            r#"struct Row { a: i32 }
std . net . http . serve ( "a:1" ) . post ( "/" , csv < Row > ) . ack ( )
    .ok()
    .std.net.http.publish("a:2", bytes, callers=3, path="/x")"#,
        );
        assert!(
            code.contains(
                r#"server::ingest_csv::<Row>(server::Config::new("a:1").route("POST", "/")).await"#
            ),
            "{code}"
        );
        assert!(
            code.contains(
                r#"server::publish_raw(stream_to_write, server::Config::new("a:2").route("GET", "/x").callers(3usize))"#
            ),
            "{code}"
        );
    }

    #[test]
    fn invalid_programs_are_rejected() {
        let route = r#"std.net.http.serve("a:1").post("/", bytes)"#;
        for (program, expected) in [
            (format!("{route}.return"), "must end in respond"),
            (format!("{route}.filter(f).respond(bytes)"), "only map"),
            (format!("x = {route}"), "stream variable"),
            (format!("select_all({route}).return"), "select_all"),
            ("range(0, 1).respond(json)".to_string(), "respond needs"),
            (format!("{route}.ack().respond(bytes)"), "respond needs"),
            (
                "x = range(0, 1)\nx.respond(json)".to_string(),
                "respond needs",
            ),
            (
                r#"std.net.http.serve("a:1").post("/", csv<Row>).respond(json)"#.to_string(),
                "many records",
            ),
        ] {
            let error = parse_marigold(&program).unwrap_err().to_string();
            assert!(error.contains(expected), "{program}: {error}");
        }
        for program in [
            r#"std.net.http.serve("a:1").return"#,
            r#"std.net.http.serve("a:1").get("/", bytes).ack().return"#,
            r#"std.net.http.serve("a:1").post("x", bytes).ack().return"#,
            r#"std.net.http.serve("a:1").post("/", json).ack().return"#,
            r#"std.net.http.serve("a:1", max_requests=0).post("/", bytes).ack().return"#,
            r#"std.net.http.serve("a:1", timeout=1s, timeout=1s).post("/", bytes).ack().return"#,
            r#"std.net.http.serve("a:1", version=2.0).post("/", bytes).ack().return"#,
            r#"std.net.http.serve("a:1").post("/", bytes, max=5000000000).ack().return"#,
            r#"std.net.http.serve("a:1").post("/", bytes).respond(json, status=100)"#,
            r#"range(0, 1).std.net.http.publish("a:1", raw)"#,
        ] {
            assert!(parse_marigold(program).is_err(), "{program}");
        }
    }

    #[test]
    fn version_two_needs_its_feature() {
        let program = r#"range(0, 1).std.net.http.publish("a:1", json, version=2)"#;
        assert!(generated(program).contains("Version::Http2"));
        assert_eq!(
            super::required_features(program),
            ["net-http-server", "net-http2"]
        );
    }

    #[test]
    fn version_three_needs_tls_and_its_feature() {
        let program = r#"range(0, 1).std.net.http.publish("a:1", json, version=3)"#;
        assert!(parse_marigold(program).is_err());
        let program = r#"range(0, 1).std.net.http.publish("a:1", json, version=3,
            tls=std.net.tls.cert_files("c", "k"))"#;
        assert!(generated(program).contains("Version::Http3"));
        assert_eq!(
            super::required_features(program),
            ["net-http-server", "net-http3"]
        );
    }

    #[test]
    fn get_and_post() {
        let code = generated(
            r#"struct Row { a: i32 }
std.net.http.get("https://h/r", csv<Row>, version=2, max=1mb, timeout=5s,
        tls=std.net.tls.ca_file("ca.pem"))
    .ok()
    .std.net.http.post("http://h/w", json)"#,
        );
        assert!(
            code.contains(
                r#"client::Request::new("https://h/r").version(Version::Http2).max_bytes(1048576usize).timeout(::std::time::Duration::from_secs(5u64)).ca("ca.pem").get_csv::<Row>()"#
            ),
            "{code}"
        );
        assert!(
            code.contains(
                r#"client::post_json(stream_to_write, client::Request::new("http://h/w"))"#
            ),
            "{code}"
        );
        assert_eq!(
            super::required_features(r#"std.net.http.get("http://h/", bytes).return"#),
            ["net-http"]
        );
        assert_eq!(
            super::required_features(
                r#"range(0, 1).std.net.http.post("https://h/", json, version=3)"#
            ),
            ["net-http", "net-http3"]
        );
        for bad in [
            r#"std.net.http.get("http://h/", bytes, version=3).return"#,
            r#"std.net.http.get("http://h/", bytes, max_requests=1).return"#,
            r#"range(0, 1).std.net.http.post("http://h/", json, max=1kb)"#,
            r#"range(0, 1).std.net.http.post("http://h/", raw)"#,
        ] {
            assert!(parse_marigold(bad).is_err(), "{bad}");
        }
    }
}
