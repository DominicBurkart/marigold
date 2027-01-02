use marigold_playground::{build_info_json, inspect, inspect_json, Severity, Token, TokenClass};
use serde_json::Value;

fn utf16_len(text: &str) -> usize {
    text.encode_utf16().count()
}

fn classified(source: &str) -> Vec<(String, TokenClass)> {
    let units: Vec<u16> = source.encode_utf16().collect();
    inspect(source)
        .tokens
        .iter()
        .map(|Token { start, end, class }| (String::from_utf16_lossy(&units[*start..*end]), *class))
        .collect()
}

#[test]
fn a_valid_program_yields_pretty_rust_streams_and_program_complexity() {
    let result = inspect("x = range(0, 5)\nx.return");

    let rust = result.rust.expect("valid program generates rust");
    assert!(rust.starts_with("async {\n    use "), "{rust}");
    assert!(rust.trim_end().ends_with('}'), "{rust}");
    syn::parse_str::<syn::Expr>(&rust).expect("pretty output is a rust expression");
    assert_eq!(result.diagnostics, []);
    let labels: Vec<_> = result.streams.iter().map(|s| s.label.as_str()).collect();
    assert_eq!(labels, ["x", "x.return"]);
    assert_eq!(result.streams[0].cardinality, "5");
    assert_eq!(result.streams[0].time, "O(1)");
    assert_eq!(result.streams[0].space, "O(1)");
    let program = result.program.expect("program complexity");
    assert_eq!(
        (program.time.as_str(), program.space.as_str()),
        ("O(1)", "O(1)")
    );
}

#[test]
fn the_json_has_exactly_the_contract_keys() {
    let json: Value =
        serde_json::from_str(&inspect_json("range(0, 3).map(f).return")).expect("valid JSON");
    let keys = |v: &Value| v.as_object().unwrap().keys().cloned().collect::<Vec<_>>();

    assert_eq!(
        keys(&json),
        ["diagnostics", "program", "rust", "streams", "tokens"]
    );
    assert_eq!(
        keys(&json["diagnostics"][0]),
        ["code", "column", "end", "line", "message", "severity", "start"]
    );
    assert_eq!(json["diagnostics"][0]["severity"], "warning");
    assert_eq!(
        keys(&json["streams"][0]),
        ["cardinality", "label", "space", "time"]
    );
    assert_eq!(keys(&json["program"]), ["space", "time"]);
    assert_eq!(keys(&json["tokens"][0]), ["class", "end", "start"]);
    assert_eq!(json["tokens"][0]["class"], "function");
}

#[test]
fn a_syntax_error_nulls_the_rust_and_still_highlights() {
    let result = inspect("range(0, 3).retur");

    assert_eq!(result.rust, None);
    assert_eq!(result.streams, []);
    assert_eq!(result.program, None);
    assert_eq!(result.diagnostics[0].severity, Severity::Error);
    assert_eq!(result.diagnostics[0].code, "syntax-error");
    assert!(!result.tokens.is_empty());
}

#[test]
fn offsets_and_columns_count_utf16_code_units() {
    let source = "fn f(x: i32) -> i32 { /* é😀 */ x }\nrange(Ünknown).return /* 😀 */ §";
    let result = inspect(source);
    let diagnostic = &result.diagnostics[0];

    let line_start = utf16_len(&source[..source.find('\n').unwrap() + 1]);
    assert_eq!(diagnostic.line, 2);
    assert_eq!(diagnostic.column, diagnostic.start - line_start + 1);
    assert!(diagnostic.end <= utf16_len(source));
    let comment = classified(source)
        .into_iter()
        .find(|(_, class)| *class == TokenClass::Comment)
        .unwrap();
    assert_eq!(comment.0, "/* é😀 */");
}

#[test]
fn undeclared_functions_are_warnings_that_do_not_hide_the_rust() {
    let result = inspect("range(0, 3).map(double).return");

    assert!(result.rust.is_some());
    assert_eq!(result.diagnostics[0].code, "undefined-fn");
    assert_eq!(result.diagnostics[0].severity, Severity::Warning);
    assert_eq!(
        (result.diagnostics[0].start, result.diagnostics[0].end),
        (16, 22)
    );
}

#[test]
fn rust_that_does_not_parse_is_an_error_located_at_its_expression() {
    let source = "range(0, 3).return\nfn f(x: i32) -> i32 { let = ; }";
    let result = inspect(source);

    assert_eq!(result.rust, None);
    let error = result
        .diagnostics
        .iter()
        .find(|d| d.severity == Severity::Error)
        .expect("an error diagnostic");
    assert_eq!(error.code, "invalid-rust");
    assert_eq!((error.start, error.line, error.column), (19, 2, 1));
    assert_eq!(error.end, source.len());
}

#[test]
fn multi_line_string_literals_survive_pretty_printing() {
    let source = "fn f(x: i32) -> i32 { let _s = \"a\n    b\n\"; x }\nrange(0, 3).map(f).return";
    let rust = inspect(source).rust.expect("generates");

    assert!(rust.contains("\"a\n    b\n\""), "{rust}");
}

#[test]
fn an_empty_program_has_rust_but_no_streams() {
    let result = inspect("");

    assert!(result.rust.is_some());
    assert_eq!(result.streams, []);
    assert_eq!(result.program, None);
    assert_eq!(result.diagnostics, []);
    assert_eq!(result.tokens, []);
}

#[test]
fn huge_cardinalities_are_abbreviated() {
    let result = inspect("range(0, 100).permutations(20).return");

    assert_eq!(result.streams[0].cardinality, "~1.3e39");
}

#[test]
fn every_grammar_corpus_program_agrees_with_marigold_parse() {
    let dir = concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../marigold-grammar/tests/programs"
    );
    let mut seen = 0;
    for entry in std::fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        let source = std::fs::read_to_string(&path).unwrap();
        let result = inspect(&source);
        assert_eq!(
            result.rust.is_some(),
            marigold_grammar::marigold_parse(&source).is_ok(),
            "{path:?}: {:?}",
            result.diagnostics
        );
        seen += 1;
    }
    assert!(seen > 10);
}

#[test]
fn every_construct_generates_rust_that_pretty_prints() {
    let source = r#"
enum Color { Red = "red", default Other(string_8), }
struct Row { id: uint[0, Color.len()], name: string_16, extra: Option<i32> }
fn keep(x: &i32) -> bool { *x % 2 == 0 }
fn some(x: i32) -> Option<i32> { Some(x) }
fn add(a: i32, b: i32) -> i32 { a + b }
fn order(a: &i32, b: &i32) -> std::cmp::Ordering { a.cmp(b) }
fn zero() -> i32 { 0 }
range(Color).return
range(0, =5).filter(keep).filter_map(some).map(zero).return
range(0, 5).fold(0, add).return
range(0, 5).fold(zero, add).return
range(0, 5).keep_first_n(2, order).return
range(0, 5).permutations(2).return
range(0, 5).permutations_with_replacement(2).return
range(0, 5).combinations(2).return
select_all(range(0, 2), range(2, 4)).write_file("out.csv", csv, compression=gz)
read_file("in.csv.gz", csv, struct=Row).ok().return
read_file("in.csv", csv, struct=Row, infer_compression=false).ok_or_panic().write_file("o.csv", csv)
"#;
    let result = inspect(source);

    assert!(result.rust.is_some(), "{:?}", result.diagnostics);
}

#[test]
fn tokens_are_classified() {
    use TokenClass::*;
    let tokens = classified(
        "struct Row { a: u8 }\nfn f(x: Row) -> bool { // c\n let y = 'a'; true }\nmy-rows = range(0, 10).filter(f)\nmy-rows.write_file(\"o.csv\", csv)",
    );
    let class_of = |text: &str| {
        tokens
            .iter()
            .find(|(t, _)| t == text)
            .unwrap_or_else(|| panic!("no token {text:?} in {tokens:?}"))
            .1
    };

    assert_eq!(class_of("struct"), Keyword);
    assert_eq!(class_of("Row"), Type);
    assert_eq!(class_of("u8"), Type);
    assert_eq!(class_of("a"), Variable);
    assert_eq!(class_of("f"), Function);
    assert_eq!(class_of("->"), Operator);
    assert_eq!(class_of("// c"), Comment);
    assert_eq!(class_of("'a'"), String);
    assert_eq!(class_of("my-rows"), Variable);
    assert_eq!(class_of("range"), Function);
    assert_eq!(class_of("10"), Number);
    assert_eq!(class_of("\"o.csv\""), String);
    assert_eq!(class_of("csv"), Keyword);
    assert_eq!(class_of("{"), Punctuation);
}

#[test]
fn build_info_names_the_version_and_the_features_in_effect() {
    let info: Value = serde_json::from_str(&build_info_json()).unwrap();

    assert_eq!(info["version"], env!("CARGO_PKG_VERSION"));
    let features: Vec<&str> = info["features"]
        .as_array()
        .unwrap()
        .iter()
        .map(|f| f.as_str().unwrap())
        .collect();
    let rust = inspect("struct S { a: i32 }").rust.unwrap();
    assert_eq!(
        features.contains(&"io"),
        rust.contains("serde"),
        "{features:?}"
    );
    if cfg!(feature = "io") {
        assert!(features.contains(&"io"));
    }
}

#[test]
fn block_comments_nest_like_they_do_in_rust() {
    let source = "range(0, 3) /* a /* b */ c */ .return";
    let comments: Vec<String> = classified(source)
        .into_iter()
        .filter(|(_, class)| *class == TokenClass::Comment)
        .map(|(text, _)| text)
        .collect();
    assert_eq!(comments, ["/* a /* b */ c */"]);
    let unterminated = classified("range(0, 3) /* a /* b */ c");
    let comment = unterminated
        .iter()
        .find(|(_, class)| *class == TokenClass::Comment)
        .expect("an unterminated comment is still a comment token");
    assert_eq!(comment.0, "/* a /* b */ c");
}
