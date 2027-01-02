//! Code generation for `std.net.kafka`. The runtime is in `marigold_impl::net::kafka`, so
//! the generated code only describes a configuration.

use pest::iterators::Pair;
use pest::Parser;

use crate::nodes::{InputCount, InputFunctionNode, InputVariability, OutputFunctionNode};
use crate::parser::{MarigoldPestParser, Rule};

const RUNTIME: &str = "::marigold::marigold_impl::net::kafka";
const CONSUME: &str = "std.net.kafka.consume";
const PRODUCE: &str = "std.net.kafka.produce";

/// The guard that names the construct when it is built for a target without a network.
fn wasm_guard(name: &str) -> String {
    format!(
        "#[cfg(target_family = \"wasm\")] compile_error!(\"marigold: `{name}` needs \
         `net.tcp.connect`, which wasm targets do not provide\");"
    )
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
fn duration(name: &str, option: &str, value: &str) -> Result<String, String> {
    let (number, constructor) = match value.strip_suffix("ms") {
        Some(number) => (number, "from_millis"),
        None => (value.trim_end_matches('s'), "from_secs"),
    };
    let number = positive(name, option, number)?;
    Ok(format!("::std::time::Duration::{constructor}({number}u64)"))
}

/// The number of bytes of `100`, `64kb` or `1mb`.
fn byte_size(name: &str, value: &str) -> Result<u64, String> {
    let (number, unit) = match (value.strip_suffix("kb"), value.strip_suffix("mb")) {
        (Some(number), _) => (number, 1024),
        (_, Some(number)) => (number, 1024 * 1024),
        _ => (value, 1),
    };
    let bytes = positive(name, "max_bytes", number)?.saturating_mul(unit);
    positive(name, "max_bytes", &bytes.to_string())
}

/// The SASL options, which only mean something together.
#[derive(Default)]
struct Sasl<'a> {
    mechanism: Option<&'static str>,
    username: Option<&'a str>,
    password: Option<&'a str>,
}

/// What the options of `consume` or `produce` say.
struct Options<'a> {
    /// Builder calls on the consumer's or producer's options.
    config: String,
    /// The function named by `key=`.
    key: Option<&'a str>,
}

fn options<'a>(
    name: &str,
    format: &mut Format<'a>,
    pairs: impl Iterator<Item = Pair<'a, Rule>>,
) -> Result<Options<'a>, String> {
    let consumer = name == CONSUME;
    let mut config = String::new();
    let mut security = String::new();
    let mut sasl = Sasl::default();
    let mut key = None;
    let mut seen = Vec::new();
    for option in pairs {
        let option = option
            .into_inner()
            .next()
            .ok_or_else(|| format!("{name}: incomplete option"))?;
        let rule = option.as_rule();
        let text = option.as_str();
        let option_name = text.split('=').next().unwrap_or(text).trim();
        if seen.contains(&rule) {
            return Err(format!("{name}: {option_name} is given twice"));
        }
        seen.push(rule);
        let only = |wanted: bool| {
            if wanted {
                Ok(())
            } else {
                Err(format!("{name} has no option `{option_name}`"))
            }
        };
        let mut values = option.into_inner();
        let value = values
            .next()
            .ok_or_else(|| format!("{name}: {option_name} has no value"))?;
        let (value_rule, value) = (value.as_rule(), value.as_str());
        match rule {
            Rule::kafka_group => {
                only(consumer)?;
                config.push_str(&format!(".group({value})"));
            }
            Rule::kafka_start => {
                only(consumer)?;
                let start = match value_rule {
                    Rule::kafka_start_offset => {
                        let offset: i64 = number(name, option_name, value)?;
                        format!("Offset({offset}i64)")
                    }
                    Rule::kafka_start_timestamp => {
                        let time: i64 = number(name, option_name, value)?;
                        format!("Timestamp({time}i64)")
                    }
                    _ if value == "latest" => "Latest".to_string(),
                    _ => "Earliest".to_string(),
                };
                config.push_str(&format!(".start({RUNTIME}::Start::{start})"));
            }
            Rule::kafka_commit => {
                only(consumer)?;
                let commit = match value {
                    "manual" => "Manual",
                    "never" => "Never",
                    _ => "Taken",
                };
                config.push_str(&format!(".commit({RUNTIME}::Commit::{commit})"));
            }
            Rule::kafka_until => {
                only(consumer)?;
                config.push_str(".until_end()");
            }
            Rule::kafka_max_messages => {
                only(consumer)?;
                let messages = positive(name, option_name, value)?;
                config.push_str(&format!(".max_messages({messages}u64)"));
            }
            Rule::kafka_idle_timeout => {
                only(consumer)?;
                let timeout = duration(name, option_name, value)?;
                config.push_str(&format!(".idle_timeout({timeout})"));
            }
            Rule::kafka_timeout => {
                let timeout = duration(name, option_name, value)?;
                config.push_str(&format!(".timeout({timeout})"));
            }
            Rule::kafka_max_bytes => {
                let bytes = byte_size(name, value)?;
                config.push_str(&format!(".max_bytes({bytes}usize)"));
            }
            Rule::kafka_max_in_flight => {
                only(!consumer)?;
                let messages = positive(name, option_name, value)?;
                config.push_str(&format!(".max_in_flight({messages}usize)"));
            }
            Rule::kafka_compression => {
                only(!consumer)?;
                let compression = match value {
                    "gzip" => "Gzip",
                    "snappy" => "Snappy",
                    "lz4" => "Lz4",
                    "zstd" => "Zstd",
                    _ => "None",
                };
                config.push_str(&format!(
                    ".compression({RUNTIME}::Compression::{compression})"
                ));
            }
            Rule::kafka_batch => {
                only(!consumer)?;
                let items = positive(name, option_name, value)?;
                if items > 1 && !format.batches() {
                    return Err(format!(
                        "{name}: a {} message holds one item, so it cannot be batched",
                        format.name
                    ));
                }
                config.push_str(&format!(".batch({items}usize)"));
            }
            Rule::kafka_resource_type => {
                only(!consumer)?;
                if format.name != "jsonapi" {
                    return Err(format!("{name}: only jsonapi has a `type` option"));
                }
                format.resource_type = Some(value);
            }
            Rule::kafka_key => {
                only(!consumer)?;
                key = Some(value);
            }
            Rule::kafka_tls => match value_rule {
                Rule::quoted_string => security.push_str(&format!(".ca_certificate({value})")),
                _ => security.push_str(".tls()"),
            },
            Rule::kafka_client_cert => {
                let key = values
                    .next()
                    .ok_or_else(|| format!("{name}: cert_files needs a key"))?;
                security.push_str(&format!(".client_certificate({value}, {})", key.as_str()));
            }
            Rule::kafka_sasl => {
                sasl.mechanism = Some(match value {
                    "plain" => "Plain",
                    "scram_sha_256" => "ScramSha256",
                    _ => "ScramSha512",
                })
            }
            Rule::kafka_username => sasl.username = Some(value),
            Rule::kafka_password_env => sasl.password = Some(value),
            other => return Err(format!("{name}: unknown option {other:?}")),
        }
    }
    match (sasl.mechanism, sasl.username, sasl.password) {
        (Some(mechanism), Some(username), Some(password)) => security.push_str(&format!(
            ".sasl_password_env({RUNTIME}::Mechanism::{mechanism}, {username}, {password})"
        )),
        (None, None, None) => {}
        _ => {
            return Err(format!(
                "{name}: sasl, username and password_env must be given together"
            ))
        }
    }
    if !security.is_empty() {
        config.push_str(&format!(
            ".security({RUNTIME}::Security::default(){security})"
        ));
    }
    Ok(Options { config, key })
}

fn number<T: std::str::FromStr>(name: &str, option: &str, value: &str) -> Result<T, String> {
    value
        .parse()
        .map_err(|_| format!("{name}: {option} is out of range"))
}

/// The brokers and the topic, which must not be empty.
fn target<'a>(
    name: &str,
    inner: &mut impl Iterator<Item = Pair<'a, Rule>>,
) -> Result<(&'a str, &'a str), String> {
    let mut next = |what: &str| {
        let quoted = inner
            .next()
            .ok_or_else(|| format!("{name}: missing {what}"))?
            .as_str();
        if quoted.trim_matches('"').trim().is_empty() || quoted.contains('\\') {
            return Err(format!("{name}: invalid {what} {quoted}"));
        }
        Ok(quoted)
    };
    Ok((next("brokers")?, next("topic")?))
}

/// The payload format of `consume` or `produce`.
struct Format<'a> {
    name: &'a str,
    /// The type decoded, as written in `json<T>`.
    item: Option<&'a str>,
    resource_type: Option<&'a str>,
}

impl<'a> Format<'a> {
    /// `consume` needs the type of the items of every format but `bytes`. `produce` takes it
    /// from its stream.
    fn parse(construct: &str, pair: Pair<'a, Rule>) -> Result<Self, String> {
        let mut parts = pair.into_inner();
        let name = parts
            .next()
            .ok_or_else(|| format!("{construct}: missing format"))?
            .as_str();
        let item = parts.next().map(|p| p.as_str());
        if name != "bytes" {
            match (construct == CONSUME, item) {
                (true, None) => {
                    return Err(format!(
                        "{construct}: name the type of the items, as in {name}<Order>"
                    ))
                }
                (false, Some(item)) => {
                    return Err(format!(
                        "{construct}: write {name}, not {name}<{item}>: the type is the \
                         stream's"
                    ))
                }
                _ => {}
            }
        }
        Ok(Format {
            name,
            item,
            resource_type: None,
        })
    }

    fn batches(&self) -> bool {
        !matches!(self.name, "bytes" | "protobuf")
    }

    /// The codec expression.
    fn codec(&self) -> String {
        let format = match self.name {
            "bytes" => return format!("{RUNTIME}::Bytes"),
            "json" => "Json",
            "jsonl" => "Jsonl",
            "csv" => "Csv",
            "jsonapi" => "JsonApi",
            "protobuf" => "Protobuf",
            "parquet" => "Parquet",
            _ => "Vortex",
        };
        let item = self.item.unwrap_or("()");
        let resource_type = self
            .resource_type
            .map(|t| format!(".resource_type({t})"))
            .unwrap_or_default();
        format!("{RUNTIME}::{format}::<{item}>::new(){resource_type}")
    }
}

/// `std.net.kafka.consume(brokers, topics, format[, option]*)`, or `consume_records`.
pub(crate) fn consume(pair: Pair<'_, Rule>) -> Result<InputFunctionNode, String> {
    let mut inner = pair.into_inner();
    let function = inner
        .next()
        .ok_or_else(|| format!("{CONSUME}: incomplete syntax"))?
        .as_str();
    let (brokers, topic) = target(CONSUME, &mut inner)?;
    let format = inner
        .next()
        .ok_or_else(|| format!("{CONSUME}: missing format"))?;
    let mut format = Format::parse(CONSUME, format)?;
    let Options { config, .. } = options(CONSUME, &mut format, inner)?;
    let codec = format.codec();
    let guard = wasm_guard(CONSUME);
    Ok(InputFunctionNode {
        request: false,
        variability: InputVariability::Variable,
        input_count: InputCount::Unknown,
        code: format!(
            "{{ {guard} {RUNTIME}::{function}({brokers}, {topic}, \
             {RUNTIME}::ConsumerOptions::default(){config}, {codec}) }}"
        ),
        layout: Vec::new(),
    })
}

/// `std.net.kafka.produce(brokers, topic, format[, option]*)`
pub(crate) fn produce(pair: Pair<'_, Rule>) -> Result<OutputFunctionNode, String> {
    let mut inner = pair.into_inner();
    let (brokers, topic) = target(PRODUCE, &mut inner)?;
    let format = inner
        .next()
        .ok_or_else(|| format!("{PRODUCE}: missing format"))?;
    let mut format = Format::parse(PRODUCE, format)?;
    let Options { config, key } = options(PRODUCE, &mut format, inner)?;
    let codec = format.codec();
    let key = match key {
        Some(function) => format!(
            "|item| ::std::option::Option::Some(\
             ::std::convert::AsRef::<[u8]>::as_ref(&{function}(item)).to_vec())"
        ),
        None => "|_| ::std::option::Option::None".to_string(),
    };
    let guard = wasm_guard(PRODUCE);
    Ok(OutputFunctionNode {
        stream_prefix: format!("{{ {guard} {RUNTIME}::sink("),
        stream_postfix: format!(
            ", {brokers}, {topic}, {RUNTIME}::ProducerOptions::default(){config}, {codec}, {key}) }}"
        ),
        returning: false,
    })
}

pub(crate) fn required_features(source: &str) -> Vec<&'static str> {
    let mut features = Vec::new();
    let Ok(pairs) = MarigoldPestParser::parse(Rule::program, source) else {
        return features;
    };
    for pair in pairs.flatten() {
        let feature = match pair.as_rule() {
            Rule::net_kafka_consume_input | Rule::net_kafka_produce_fn => "net-kafka",
            // Formats with dependencies of their own.
            Rule::kafka_format => match pair.as_str() {
                "protobuf" => "protobuf",
                "parquet" => "parquet",
                "vortex" => "vortex",
                _ => continue,
            },
            _ => continue,
        };
        if !features.contains(&feature) {
            features.push(feature);
        }
    }
    features
}

#[cfg(test)]
mod tests {
    use crate::parser::parse_marigold;

    fn generated(program: &str) -> String {
        let code = parse_marigold(program).unwrap_or_else(|e| panic!("{program}: {e}"));
        // Runtime paths are long; compare without them.
        code.replace("::marigold::marigold_impl::net::kafka::", "")
    }

    #[test]
    fn a_source_with_every_option() {
        let code = generated(
            r#"std.net.kafka.consume("a:1,b:2", "x,y", bytes, group="g", start=latest,
    commit=manual, until=end, max_messages=3, idle_timeout=5s, timeout=500ms, max_bytes=2kb,
    tls=std.net.tls.ca_file("ca.pem"), client_cert=std.net.tls.cert_files("c", "k"),
    sasl=scram_sha_512, username="u", password_env="P").ok().return"#,
        );
        assert!(
            code.contains(
                r#"consume("a:1,b:2", "x,y", ConsumerOptions::default().group("g").start(Start::Latest).commit(Commit::Manual).until_end().max_messages(3u64).idle_timeout(::std::time::Duration::from_secs(5u64)).timeout(::std::time::Duration::from_millis(500u64)).max_bytes(2048usize).security(Security::default().ca_certificate("ca.pem").client_certificate("c", "k").sasl_password_env(Mechanism::ScramSha512, "u", "P")), Bytes)"#
            ),
            "{code}"
        );
        assert!(code.contains("compile_error!"));
    }

    #[test]
    fn records_offsets_and_system_roots() {
        let code = generated(
            r#"std . net . kafka . consume_records ( "a:1" , "t" , bytes , start=offset(7),
    tls=std.net.tls.system_roots()).return
std.net.kafka.consume("a:1", "t", bytes, start=timestamp(9)).return"#,
        );
        assert!(code.contains(r#"consume_records("a:1", "t""#), "{code}");
        assert!(code.contains(".start(Start::Offset(7i64))"), "{code}");
        assert!(code.contains(".start(Start::Timestamp(9i64))"), "{code}");
        assert!(code.contains("Security::default().tls()"), "{code}");
    }

    #[test]
    fn a_sink() {
        let code = generated(
            r#"fn key_of(x: &i32) -> String { x.to_string() }
range(0, 3).std.net.kafka.produce("a:1", "t", bytes, compression=zstd, max_in_flight=2,
    timeout=1s, max_bytes=100, key=key_of)"#,
        );
        assert!(
            code.contains(
                r#", "a:1", "t", ProducerOptions::default().compression(Compression::Zstd).max_in_flight(2usize).timeout(::std::time::Duration::from_secs(1u64)).max_bytes(100usize), Bytes, |item| ::std::option::Option::Some(::std::convert::AsRef::<[u8]>::as_ref(&key_of(item)).to_vec()))"#
            ),
            "{code}"
        );
        assert_eq!(
            super::required_features(r#"range(0, 1).std.net.kafka.produce("a:1", "t", bytes)"#),
            ["net-kafka"]
        );
        assert!(super::required_features("range(0, 1).return").is_empty());
    }

    #[test]
    fn mistakes_are_rejected() {
        let source = r#"std.net.kafka.consume("a:1", "t", bytes"#;
        let sink = r#"range(0, 1).std.net.kafka.produce("a:1", "t", bytes"#;
        for program in [
            r#"std.net.kafka.consume("a:1", "t").return"#.to_string(),
            r#"std.net.kafka.consume("", "t", bytes).return"#.to_string(),
            r#"std.net.kafka.consume("a:1", "t", avro).return"#.to_string(),
            format!("{source}, key=f).return"),
            format!("{source}, compression=gzip).return"),
            format!("{source}, max_messages=0).return"),
            format!("{source}, group=\"a\", group=\"b\").return"),
            format!("{source}, sasl=plain).return"),
            format!("{source}, username=\"u\", password_env=\"P\").return"),
            format!("{source}, password=\"secret\").return"),
            format!("{source}, until=start).return"),
            format!("{sink}, group=\"g\")"),
            format!("{sink}, compression=brotli)"),
        ] {
            assert!(parse_marigold(&program).is_err(), "{program}");
        }
    }

    #[test]
    fn every_format() {
        for (name, codec) in [
            ("json", "Json"),
            ("jsonl", "Jsonl"),
            ("csv", "Csv"),
            ("jsonapi", "JsonApi"),
            ("protobuf", "Protobuf"),
            ("parquet", "Parquet"),
            ("vortex", "Vortex"),
        ] {
            let source = format!(r#"std.net.kafka.consume("a:1", "t", {name}<Row>).return"#);
            let code = generated(&source);
            assert!(code.contains(&format!("{codec}::<Row>::new())")), "{code}");
            let sink = format!(r#"range(0, 1).std.net.kafka.produce("a:1", "t", {name})"#);
            let code = generated(&sink);
            assert!(code.contains(&format!("{codec}::<()>::new()")), "{code}");

            let mut features = vec!["net-kafka"];
            if matches!(name, "protobuf" | "parquet" | "vortex") {
                features.push(name);
            }
            assert_eq!(super::required_features(&source), features);
            assert_eq!(super::required_features(&sink), features);
        }
    }

    #[test]
    fn batches_and_resource_types() {
        let code = generated(
            r#"range(0, 9).std.net.kafka.produce("a:1", "t", jsonapi, batch=4, type="rows")"#,
        );
        assert!(code.contains(".batch(4usize)"), "{code}");
        assert!(
            code.contains(r#"JsonApi::<()>::new().resource_type("rows")"#),
            "{code}"
        );
        // A batch of one is what every format does anyway.
        generated(r#"range(0, 9).std.net.kafka.produce("a:1", "t", bytes, batch=1)"#);

        let source = r#"std.net.kafka.consume("a:1", "t", "#;
        let sink = r#"range(0, 1).std.net.kafka.produce("a:1", "t", "#;
        for program in [
            format!("{source}json).return"),
            format!("{source}bytes<Row>).return"),
            format!("{source}json<Row>, batch=2).return"),
            format!("{source}jsonapi<Row>, type=\"rows\").return"),
            format!("{sink}json<Row>)"),
            format!("{sink}bytes, batch=2)"),
            format!("{sink}protobuf, batch=2)"),
            format!("{sink}json, type=\"rows\")"),
            format!("{sink}json, batch=0)"),
        ] {
            assert!(parse_marigold(&program).is_err(), "{program}");
        }
    }
}
