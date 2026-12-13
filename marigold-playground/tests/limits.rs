use marigold_playground::{inspect, Inspection, Severity, TokenClass, MAX_SOURCE_BYTES};

fn on_a_large_stack(source: String) -> Inspection {
    std::thread::Builder::new()
        .stack_size(256 << 20)
        .spawn(move || inspect(&source))
        .unwrap()
        .join()
        .unwrap()
}

fn codes(result: &Inspection) -> Vec<&str> {
    result.diagnostics.iter().map(|d| d.code.as_str()).collect()
}

fn head(source: &str) -> String {
    source.chars().take(60).collect()
}

fn nested(open: &str, core: &str, close: &str, depth: usize) -> String {
    format!("{}{core}{}", open.repeat(depth), close.repeat(depth))
}

fn body(code: &str) -> String {
    format!("fn f(x: i32) -> i32 {{ {code} }}")
}

fn source_shapes(depth: usize) -> Vec<String> {
    vec![
        format!(
            "{}.return",
            nested("select_all(", "range(0, 1)", ")", depth)
        ),
        format!("struct S {{ a: int[0, {}] }}", nested("(", "1", ")", depth)),
        format!("struct S {{ a: {} }}", nested("Option<", "i32", ">", depth)),
        format!("struct S {{ a: {} }}", nested("Vec<", "i32", ">", depth)),
        format!(
            "struct S {{ a: {} }}",
            nested("Option < ", "i32", " >", depth)
        ),
        format!(
            "struct S {{ a: {} }}",
            nested("Vec\n<\n", "i32", ">", depth)
        ),
        body(&nested("{", "1", "}", depth)),
        format!("fn f(x: {}) -> i32 {{ 1 }}", nested("[", "i32", "]", depth)),
        format!("fn f(x: {}) -> i32 {{ 1 }}", nested("<", "1", ">", depth)),
    ]
}

fn chain_shapes(length: usize) -> Vec<String> {
    vec![
        format!("struct S {{ a: int[0, {}1] }}", "-".repeat(length)),
        format!("struct S {{ a: int[0, 1{}] }}", "+1".repeat(length)),
        format!("struct S {{ a: int[0, {}1] }}", "-\n".repeat(length)),
        body(&format!("{}x", "return ".repeat(length))),
        body(&format!("{}x", "yield ".repeat(length))),
        body(&format!("{}x", "break ".repeat(length))),
        body(&format!("{}x", "&".repeat(length))),
        body(&format!("{}x", "!".repeat(length))),
        body(&format!("{}x", "- ".repeat(length))),
        body(&format!("x{}", " + x".repeat(length))),
        body(&format!("{}x", "x = ".repeat(length))),
        body(&format!("x{}", ".a".repeat(length))),
        body(&format!("x{}", " as i32".repeat(length))),
        body(&format!("{}x", "|a| ".repeat(length))),
        body(&format!("x{}", "()".repeat(length))),
        format!("fn f(x: {}i32) -> i32 {{ 1 }}", "&".repeat(length)),
        format!(
            "fn f(x: {}i32) -> i32 {{ {}1 }}",
            "&".repeat(length),
            "g(); ".repeat(length)
        ),
        body(&format!("let a: {}i32; 1", "*const ".repeat(length))),
        body(&format!("let a: {}i32; 1", "fn() -> ".repeat(length))),
        format!("range(0, 9){}.return", ".map(f)".repeat(length)),
    ]
}

fn rust_nesting(depth: usize) -> Vec<String> {
    vec![
        body(&nested("(", "1", ")", depth)),
        body(&nested("g(", "1", ")", depth)),
        body(&nested("A { b: ", "1", " }", depth)),
        body(&nested("async move { ", "1", " }", depth)),
        body(&nested("if true { ", "1", " } else { 0 }", depth)),
    ]
}

#[test]
fn oversize_input_is_a_diagnostic() {
    for length in [MAX_SOURCE_BYTES + 1, 10 * 1024 * 1024 + 1] {
        let result = inspect(&" ".repeat(length));

        assert_eq!(codes(&result), ["input-too-large"]);
        assert_eq!(result.diagnostics[0].severity, Severity::Error);
        assert_eq!(result.diagnostics[0].end, length);
        assert_eq!(result.rust, None);
    }
}

#[test]
fn deep_nesting_is_a_diagnostic_with_highlighting() {
    for source in source_shapes(700).into_iter().chain(rust_nesting(350)) {
        let result = inspect(&source);

        assert_eq!(codes(&result), ["too-complex"], "{}", head(&source));
        assert_eq!(result.rust, None);
        assert!(!result.tokens.is_empty());
    }
}

#[test]
fn long_recursive_chains_are_a_diagnostic() {
    for source in chain_shapes(1300) {
        assert_eq!(
            codes(&inspect(&source)),
            ["too-complex"],
            "{}",
            head(&source)
        );
    }
}

#[test]
fn nesting_hidden_from_a_lexer_is_still_counted() {
    let hidden = format!(
        "/*\n{}.return */",
        nested("select_all(", "range(0, 1)", ")", 200)
    );

    assert_eq!(codes(&inspect(&hidden)), ["too-complex"]);
}

#[test]
fn huge_numeric_literals_are_a_diagnostic() {
    for source in [
        body(&"9".repeat(65_000)),
        format!("range(0, {}).return", "9".repeat(2000)),
    ] {
        assert_eq!(
            codes(&inspect(&source)),
            ["too-complex"],
            "{}",
            head(&source)
        );
    }
}

#[test]
fn programs_within_the_limits_are_accepted() {
    let mut sources = source_shapes(90);
    sources.extend(chain_shapes(60));
    sources.extend(rust_nesting(90));
    sources.push(body(&format!("{}x", "let a = x < 1; ".repeat(260))));
    sources.push(body(&format!("/* {}*/ x", "word, and ".repeat(2050))));
    sources.push(body(&format!("x // {}\n", "word ".repeat(4100))));
    sources.push("x = range(0, 9)\n".to_string() + &"x.return\n".repeat(900));
    sources.push("fn g(x: i32) -> i32 { x }\n".repeat(100));
    for source in sources {
        let result = on_a_large_stack(source.clone());

        assert!(
            !codes(&result).contains(&"too-complex"),
            "{}",
            head(&source)
        );
    }
}

#[test]
fn expensive_combinatorics_skip_the_analysis_and_keep_the_rust() {
    for source in [
        "range(0, 1000000).combinations(500000).return".to_string(),
        "fn f() -> i32 { let _ = br#\"\"\"#; 1 } range(0, 1000000).permutations(52428).return"
            .to_string(),
        "range(0, 9).combinations(\n500000\n).return".to_string(),
        format!("x = range(0, 1{}).combinations(100)\n", "0".repeat(999))
            + &"x.return\n".repeat(198),
        format!("x = range(0, 1{}).permutations(2000)\n", "0".repeat(150))
            + &"x.return\n".repeat(8),
        "x = range(0, 170141183460469231731687303715884105727).permutations(2000)\n".to_string()
            + &"x.return\n".repeat(900),
    ] {
        let result = inspect(&source);

        assert!(result.rust.is_some(), "{}", head(&source));
        assert_eq!(codes(&result), ["analysis-skipped"], "{}", head(&source));
        assert_eq!(result.diagnostics[0].severity, Severity::Warning);
        assert_eq!(result.streams, []);
        assert_eq!(result.program, None);
    }
}

#[test]
fn byte_and_c_literals_are_one_string_token() {
    for literal in [
        "br#\"\"\"#",
        "cr##\"a\"#\"##",
        "b\"a\\\"b\"",
        "c\"x\"",
        "b'\\''",
    ] {
        let source = body(&format!("let _ = {literal}; 1"));
        let strings: Vec<String> = inspect(&source)
            .tokens
            .iter()
            .filter(|t| t.class == TokenClass::String)
            .map(|t| source[t.start..t.end].to_string())
            .collect();

        assert_eq!(strings, [literal]);
    }
}

#[test]
fn an_unterminated_string_runs_to_the_end() {
    let source = "range(0, 1).return \"a\nb \\\"\nc";
    let tokens = inspect(source).tokens;
    let last = tokens.last().unwrap();

    assert_eq!(
        (last.start, last.end, last.class),
        (19, source.len(), TokenClass::String)
    );
}

#[test]
fn an_empty_enum_bound_is_a_diagnostic() {
    let result = inspect("enum E {}\nstruct S { a: int[0, E.max()] }");

    assert_eq!(result.rust, None);
    assert_eq!(codes(&result), ["bounds-violation"]);
}

#[test]
fn arithmetic_extremes_in_bounds_do_not_panic() {
    let max = i128::MAX;
    for source in [
        format!("struct S {{ a: int[-{max} - 1, {max}] }}"),
        format!("struct S {{ a: int[-{max} - 1, {max}] }}\nstruct T {{ b: int[0, a.len()] }}"),
        format!("struct S {{ a: int[0, (-{max} - 1) / -1] }}"),
    ] {
        inspect(&source);
    }
}

#[test]
fn cheap_combinatorics_are_still_analyzed() {
    for source in [
        "range(0, 1000000).permutations(2000).return".to_string(),
        "x = range(0, 100).combinations(3)\n".to_string() + &"x.return\n".repeat(200),
    ] {
        let result = inspect(&source);

        assert_eq!(codes(&result), [] as [&str; 0], "{}", head(&source));
        assert!(!result.streams.is_empty());
    }
}

#[test]
fn cardinalities_beyond_exact_formatting_are_still_abbreviated() {
    let result = inspect("range(0, 1000000).permutations(1000).return");

    assert_eq!(result.streams[0].cardinality, "~6.1e5999");
}
