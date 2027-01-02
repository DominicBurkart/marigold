//! Code generation for `std.net.grpc`.

use pest::iterators::Pair;

use crate::nodes::{InputCount, InputFunctionNode, InputVariability, OutputFunctionNode};
use crate::parser::Rule;

/// The path of the runtime module in generated code.
pub(crate) const RUNTIME: &str = "::marigold::marigold_impl::net::grpc::server";
const CLIENT: &str = "::marigold::marigold_impl::net::grpc::client";

/// `(option, builder method, whether it is a duration in milliseconds)`.
type Options = &'static [(&'static str, &'static str, bool)];

const SOURCE_OPTIONS: Options = &[
    ("max_calls", "max_calls", false),
    ("idle_timeout_ms", "idle_timeout", true),
    ("timeout_ms", "deadline", true),
    ("max_message_bytes", "max_message_bytes", false),
    ("max_in_flight", "max_in_flight", false),
    ("buffer", "buffer", false),
];

const SINK_OPTIONS: Options = &[
    ("subscribers", "subscribers", false),
    ("idle_timeout_ms", "idle_timeout", true),
    ("send_timeout_ms", "send_timeout", true),
    ("timeout_ms", "deadline", true),
    ("max_message_bytes", "max_message_bytes", false),
    ("max_in_flight", "max_in_flight", false),
    ("buffer", "buffer", false),
];

const CALL_OPTIONS: Options = &[
    ("timeout_ms", "deadline", true),
    ("max_message_bytes", "max_message_bytes", false),
];

const SEND_OPTIONS: Options = &[
    ("timeout_ms", "deadline", true),
    ("max_message_bytes", "max_message_bytes", false),
    ("buffer", "buffer", false),
];

/// What one of the four constructs of `std.net.grpc` accepts.
struct Construct {
    name: &'static str,
    /// The options type of the runtime.
    options_type: (&'static str, &'static str),
    options: Options,
    /// Options that take a quoted path.
    paths: &'static [&'static str],
    target_form: &'static str,
    /// The socket operation a wasm target lacks.
    wasm_lacks: &'static str,
}

const SERVE_SOURCE: Construct = Construct {
    name: "std.net.grpc.serve",
    options_type: (RUNTIME, "InputOptions"),
    options: SOURCE_OPTIONS,
    paths: &["tls_cert", "tls_key"],
    target_form: "host:port/package.Service/Method",
    wasm_lacks: "net.tcp.listen",
};

const SERVE_SINK: Construct = Construct {
    options_type: (RUNTIME, "OutputOptions"),
    options: SINK_OPTIONS,
    ..SERVE_SOURCE
};

const CALL: Construct = Construct {
    name: "std.net.grpc.call",
    options_type: (CLIENT, "ClientOptions"),
    options: CALL_OPTIONS,
    paths: &["ca_cert"],
    target_form: "http://host:port/package.Service/Method",
    wasm_lacks: "net.tcp.connect",
};

const SEND: Construct = Construct {
    name: "std.net.grpc.send",
    options: SEND_OPTIONS,
    ..CALL
};

impl Construct {
    /// The guard that names the construct when it is built for a target without a network.
    fn wasm_guard(&self) -> String {
        format!(
            "#[cfg(target_family = \"wasm\")] \
             compile_error!(\"marigold: `{}` needs `{}`, which wasm targets do not provide\");",
            self.name, self.wasm_lacks
        )
    }

    /// The quoted target, checked for the expected form.
    fn target<'a>(&self, pair: Option<Pair<'a, Rule>>) -> Result<&'a str, String> {
        let name = self.name;
        let quoted = pair
            .ok_or_else(|| format!("Missing target in {name}"))?
            .as_str();
        let text = quoted.trim_matches('"');
        let address_and_path = if self.target_form.starts_with("http") {
            text.strip_prefix("http://")
                .or_else(|| text.strip_prefix("https://"))
        } else {
            Some(text)
        };
        let well_formed = address_and_path.is_some_and(|rest| {
            let parts: Vec<&str> = rest.split('/').collect();
            parts.len() == 3 && !parts.iter().any(|p| p.is_empty()) && !rest.contains('\\')
        });
        if !well_formed {
            return Err(format!(
                "{name} takes \"{}\", not {quoted}",
                self.target_form
            ));
        }
        Ok(quoted)
    }

    /// `Options::default().a(1u64)...` for the options that follow.
    fn options<'a>(&self, pairs: impl Iterator<Item = Pair<'a, Rule>>) -> Result<String, String> {
        let construct = self.name;
        let (module, kind) = self.options_type;
        let mut code = format!("{module}::{kind}::default()");
        let mut seen = Vec::new();
        let (mut certificate, mut key) = (None, None);
        for option in pairs {
            let mut parts = option.into_inner();
            let (Some(name), Some(value)) = (parts.next(), parts.next()) else {
                return Err(format!("Incomplete {construct} option"));
            };
            let (name, is_text, value) = (
                name.as_str(),
                value.as_rule() == Rule::quoted_string,
                value.as_str(),
            );
            if seen.contains(&name) {
                return Err(format!("{construct} option `{name}` is repeated"));
            }
            seen.push(name);
            if self.paths.contains(&name) {
                if !is_text {
                    return Err(format!("{construct} option `{name}` takes a quoted path"));
                }
                match name {
                    "tls_cert" => certificate = Some(value),
                    "tls_key" => key = Some(value),
                    _ => code.push_str(&format!(".ca_certificate({value})")),
                }
                continue;
            }
            let Some((_, method, is_duration)) = self.options.iter().find(|(n, ..)| *n == name)
            else {
                let mut names: Vec<_> = self.options.iter().map(|(n, ..)| *n).collect();
                names.extend(self.paths);
                return Err(format!(
                    "{construct} has no option `{name}` here; the options are {}",
                    names.join(", ")
                ));
            };
            let value: u32 = value.parse().map_err(|_| {
                format!("{construct} option `{name}` takes a number below 2^32, not {value}")
            })?;
            if *is_duration {
                code.push_str(&format!(
                    ".{method}(::std::time::Duration::from_millis({value}))"
                ));
            } else {
                code.push_str(&format!(".{method}({value})"));
            }
        }
        match (certificate, key) {
            (Some(certificate), Some(key)) => {
                code.push_str(&format!(".tls({certificate}, {key})"));
            }
            (None, None) => {}
            _ => return Err(format!("{construct} needs both tls_cert and tls_key")),
        }
        Ok(code)
    }
}

fn source_node(code: String) -> InputFunctionNode {
    InputFunctionNode {
        request: false,
        variability: InputVariability::Variable,
        input_count: InputCount::Unknown,
        code,
        layout: Vec::new(),
    }
}

fn sink_node(prefix: String, postfix: String) -> OutputFunctionNode {
    OutputFunctionNode {
        stream_prefix: prefix,
        stream_postfix: postfix,
        returning: false,
    }
}

/// The `struct=` name that follows the target.
fn item<'a>(construct: &Construct, pair: Option<Pair<'a, Rule>>) -> Result<&'a str, String> {
    Ok(pair
        .ok_or_else(|| format!("Missing struct in {}", construct.name))?
        .as_str())
}

pub(crate) fn serve_input(pair: Pair<'_, Rule>) -> Result<InputFunctionNode, String> {
    let construct = SERVE_SOURCE;
    let mut inner = pair.into_inner();
    let target = construct.target(inner.next())?;
    let item = item(&construct, inner.next())?;
    let options = construct.options(inner)?;
    let guard = construct.wasm_guard();
    Ok(source_node(format!(
        "{{ {guard} {RUNTIME}::source::<{item}>({target}, {options}) }}"
    )))
}

pub(crate) fn serve_output(pair: Pair<'_, Rule>) -> Result<OutputFunctionNode, String> {
    let construct = SERVE_SINK;
    let mut inner = pair.into_inner();
    let target = construct.target(inner.next())?;
    let options = construct.options(inner)?;
    let guard = construct.wasm_guard();
    Ok(sink_node(
        format!("{{ {guard} {RUNTIME}::sink("),
        format!(", {target}, {options}) }}"),
    ))
}

pub(crate) fn call_input(pair: Pair<'_, Rule>) -> Result<InputFunctionNode, String> {
    let construct = CALL;
    let mut inner = pair.into_inner().peekable();
    let target = construct.target(inner.next())?;
    let item = item(&construct, inner.next())?;
    let request = match inner.next_if(|p| p.as_rule() == Rule::grpc_request) {
        Some(request) => {
            let function = request
                .into_inner()
                .next()
                .ok_or_else(|| "Missing function in std.net.grpc.call request".to_string())?;
            format!("{}()", function.as_str())
        }
        None => format!("{CLIENT}::Empty {{}}"),
    };
    let options = construct.options(inner)?;
    let guard = construct.wasm_guard();
    Ok(source_node(format!(
        "{{ {guard} {CLIENT}::call::<{item}, _>({target}, {request}, {options}) }}"
    )))
}

pub(crate) fn send_output(pair: Pair<'_, Rule>) -> Result<OutputFunctionNode, String> {
    let construct = SEND;
    let mut inner = pair.into_inner();
    let target = construct.target(inner.next())?;
    let options = construct.options(inner)?;
    let guard = construct.wasm_guard();
    Ok(sink_node(
        format!("{{ {guard} {CLIENT}::sink("),
        format!(", {target}, {options}) }}"),
    ))
}

#[cfg(test)]
mod tests {
    use crate::marigold_parse;

    const STRUCT: &str = "struct R { a: u8 = 1 }\n";

    #[test]
    fn source_and_sink_generate_runtime_calls() {
        let code = marigold_parse(&format!(
            "{STRUCT}std.net.grpc.serve(\":1/p.S/In\", struct=R, max_calls=2, timeout_ms=5, \
             tls_cert=\"c.pem\", tls_key=\"k.pem\")\
             .ok_or_panic().std.net.grpc.serve(\":2/p.S/Out\", subscribers=3)"
        ))
        .unwrap();
        assert!(code.contains("::source::<R>(\":1/p.S/In\""), "{code}");
        assert!(code.contains(".max_calls(2)"));
        assert!(code.contains(".deadline(::std::time::Duration::from_millis(5))"));
        assert!(code.contains(".subscribers(3)"));
        assert!(code.contains(".tls(\"c.pem\", \"k.pem\")"), "{code}");
        assert!(code.contains("compile_error!"));
    }

    #[test]
    fn calls_generate_client_calls() {
        let code = marigold_parse(&format!(
            "{STRUCT}std.net.grpc.call(\"http://h:1/p.S/Out\", struct=R, request=ask, \
             ca_cert=\"ca.pem\", timeout_ms=5).ok_or_panic()\
             .std.net.grpc.send(\"https://h:2/p.S/In\", buffer=2)\n\
             std.net.grpc.call(\"http://h:1/p.S/Out\", struct=R).return"
        ))
        .unwrap();
        assert!(
            code.contains("::call::<R, _>(\"http://h:1/p.S/Out\", ask(), "),
            "{code}"
        );
        assert!(code.contains(".ca_certificate(\"ca.pem\")"), "{code}");
        assert!(code.contains("::client::Empty {}"), "{code}");
        assert!(code.contains(".buffer(2)"), "{code}");
        assert!(code.contains("net.tcp.connect"), "{code}");
    }

    #[test]
    fn mistakes_are_rejected() {
        for program in [
            "std.net.grpc.serve(\"nonsense\", struct=R).return",
            "std.net.grpc.serve(\":1/p.S/M\").return",
            "std.net.grpc.serve(\":1/p.S/M\", struct=R, subscribers=1).return",
            "std.net.grpc.serve(\":1/p.S/M\", struct=R, max_calls=1, max_calls=2).return",
            "range(0, 1).std.net.grpc.serve(\":1/p.S/M\", max_calls=1)",
            "range(0, 1).std.net.grpc.serve(\":1/p.S/M\", struct=R)",
            "range(0, 1).std.net.grpc.serve(\":1/p.S/M\", tls_cert=\"c.pem\")",
            "range(0, 1).std.net.grpc.serve(\":1/p.S/M\", tls_cert=1, tls_key=2)",
            "range(0, 1).std.net.grpc.serve(\":1/p.S/M\", subscribers=\"2\")",
            "std.net.grpc.call(\":1/p.S/M\", struct=R).return",
            "std.net.grpc.call(\"http://h:1/p.S\", struct=R).return",
            "std.net.grpc.call(\"http://h:1/p.S/M\", struct=R, tls_cert=\"c\", tls_key=\"k\").return",
            "range(0, 1).std.net.grpc.send(\":1/p.S/M\")",
            "range(0, 1).std.net.grpc.send(\"http://h:1/p.S/M\", subscribers=1)",
        ] {
            assert!(
                marigold_parse(&format!("{STRUCT}{program}")).is_err(),
                "{program}"
            );
        }
    }
}
