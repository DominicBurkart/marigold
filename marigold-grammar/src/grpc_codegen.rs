//! Code generation for `std.net.grpc`.

use pest::iterators::{Pair, Pairs};

use crate::nodes::{InputCount, InputFunctionNode, InputVariability, OutputFunctionNode};
use crate::parser::Rule;

/// The path of the runtime module in generated code.
pub(crate) const RUNTIME: &str = "::marigold::marigold_impl::net::grpc::server";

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

/// The guard that names the construct when it is built for a target without a network.
const WASM_GUARD: &str = "#[cfg(target_family = \"wasm\")] \
    compile_error!(\"marigold: `std.net.grpc.serve` needs `net.tcp.listen`, \
    which wasm targets do not provide\");";

/// The quoted target, checked for the form `host:port/package.Service/Method`.
fn target<'a>(pair: Option<Pair<'a, Rule>>) -> Result<&'a str, String> {
    let quoted = pair
        .ok_or_else(|| "Missing target in std.net.grpc.serve".to_string())?
        .as_str();
    let text = quoted.trim_matches('"');
    let parts: Vec<&str> = text.split('/').collect();
    if parts.len() != 3 || parts.iter().any(|p| p.is_empty()) || text.contains('\\') {
        return Err(format!(
            "std.net.grpc.serve takes \"host:port/package.Service/Method\", not {quoted}"
        ));
    }
    Ok(quoted)
}

/// `InputOptions::default().a(1u64)...` for the options that follow.
fn options(kind: &str, allowed: Options, pairs: Pairs<'_, Rule>) -> Result<String, String> {
    let mut code = format!("{RUNTIME}::{kind}::default()");
    let mut seen = Vec::new();
    let (mut certificate, mut key) = (None, None);
    for option in pairs {
        let mut parts = option.into_inner();
        let (Some(name), Some(value)) = (parts.next(), parts.next()) else {
            return Err("Incomplete std.net.grpc.serve option".to_string());
        };
        let (name, is_text, value) = (
            name.as_str(),
            value.as_rule() == Rule::quoted_string,
            value.as_str(),
        );
        if seen.contains(&name) {
            return Err(format!("std.net.grpc.serve option `{name}` is repeated"));
        }
        seen.push(name);
        if let Some(path) = match name {
            "tls_cert" => Some(&mut certificate),
            "tls_key" => Some(&mut key),
            _ => None,
        } {
            if !is_text {
                return Err(format!(
                    "std.net.grpc.serve option `{name}` takes a quoted path"
                ));
            }
            *path = Some(value);
            continue;
        }
        let Some((_, method, is_duration)) = allowed.iter().find(|(n, ..)| *n == name) else {
            let mut names: Vec<_> = allowed.iter().map(|(n, ..)| *n).collect();
            names.extend(["tls_cert", "tls_key"]);
            return Err(format!(
                "std.net.grpc.serve has no option `{name}` here; the options are {}",
                names.join(", ")
            ));
        };
        let value: u32 = value.parse().map_err(|_| {
            format!("std.net.grpc.serve option `{name}` takes a number below 2^32, not {value}")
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
        (Some(certificate), Some(key)) => code.push_str(&format!(".tls({certificate}, {key})")),
        (None, None) => {}
        _ => return Err("std.net.grpc.serve needs both tls_cert and tls_key".to_string()),
    }
    Ok(code)
}

pub(crate) fn serve_input(pair: Pair<'_, Rule>) -> Result<InputFunctionNode, String> {
    let mut inner = pair.into_inner();
    let target = target(inner.next())?;
    let item = inner
        .next()
        .ok_or_else(|| "Missing struct in std.net.grpc.serve".to_string())?
        .as_str();
    let options = options("InputOptions", SOURCE_OPTIONS, inner)?;
    Ok(InputFunctionNode {
        variability: InputVariability::Variable,
        input_count: InputCount::Unknown,
        code: format!("{{ {WASM_GUARD} {RUNTIME}::source::<{item}>({target}, {options}) }}"),
        layout: Vec::new(),
    })
}

pub(crate) fn serve_output(pair: Pair<'_, Rule>) -> Result<OutputFunctionNode, String> {
    let mut inner = pair.into_inner();
    let target = target(inner.next())?;
    let options = options("OutputOptions", SINK_OPTIONS, inner)?;
    Ok(OutputFunctionNode {
        stream_prefix: format!("{{ {WASM_GUARD} {RUNTIME}::sink("),
        stream_postfix: format!(", {target}, {options}) }}"),
        returning: false,
    })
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
        ] {
            assert!(
                marigold_parse(&format!("{STRUCT}{program}")).is_err(),
                "{program}"
            );
        }
    }
}
