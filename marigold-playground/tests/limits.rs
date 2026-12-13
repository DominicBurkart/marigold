use marigold_playground::{
    inspect, Inspection, Severity, MAX_OPENERS, MAX_SOURCE_BYTES, MAX_UNITS,
};

fn on_a_bounded_stack(source: String) -> Inspection {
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

fn nested(open: &str, core: &str, close: &str, depth: usize) -> String {
    format!("{}{core}{}", open.repeat(depth), close.repeat(depth))
}

fn deep_shapes(depth: usize) -> Vec<String> {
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
        format!("fn f() -> i32 {{ {} }}", nested("{", "1", "}", depth)),
        format!("fn f(x: {}) -> i32 {{ 1 }}", nested("[", "i32", "]", depth)),
    ]
}

fn long_shapes(length: usize) -> Vec<String> {
    vec![
        format!("struct S {{ a: int[0, {}1] }}", "-".repeat(length)),
        format!("struct S {{ a: int[0, 1{}] }}", "+1".repeat(length / 2)),
        format!("fn f(x: bool) -> bool {{ {}x }}", "!".repeat(length)),
        format!("fn f(x: i32) -> i32 {{ {}x }}", "- ".repeat(length)),
        format!("fn f(x: i32) -> i32 {{ x{} }}", " + x".repeat(length / 2)),
        format!("fn f(x: i32) -> i32 {{ x{} }}", ".a".repeat(length / 2)),
        format!(
            "fn f(x: bool) -> i32 {{ if x {{ 1 }}{} else {{ 0 }} }}",
            " else if x { 1 }".repeat(length.min(MAX_OPENERS * 4) / 8)
        ),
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
fn nesting_past_the_limit_is_a_diagnostic_with_highlighting() {
    for source in deep_shapes(MAX_OPENERS + 1) {
        let result = inspect(&source);

        assert_eq!(codes(&result), ["too-complex"], "{}", &source[..40]);
        assert_eq!(result.rust, None);
        assert!(!result.tokens.is_empty());
    }
}

#[test]
fn length_past_the_limit_is_a_diagnostic() {
    for source in long_shapes(MAX_UNITS * 2).into_iter().take(6) {
        assert_eq!(
            codes(&inspect(&source)),
            ["too-complex"],
            "{}",
            &source[..40]
        );
    }
}

#[test]
fn nesting_hidden_from_a_lexer_is_still_counted() {
    let hidden = format!(
        "/*\n{}.return */",
        nested("select_all(", "range(0, 1)", ")", MAX_OPENERS + 1)
    );

    assert_eq!(codes(&inspect(&hidden)), ["too-complex"]);
}

#[test]
fn the_deepest_allowed_programs_do_not_crash() {
    for source in deep_shapes(MAX_OPENERS - 8) {
        let result = on_a_bounded_stack(source.clone());

        assert!(
            !codes(&result).contains(&"too-complex"),
            "{}",
            &source[..40]
        );
    }
}

#[test]
fn the_longest_allowed_programs_do_not_crash() {
    for source in long_shapes(MAX_UNITS - 64) {
        let result = on_a_bounded_stack(source.clone());

        assert!(
            !codes(&result).contains(&"too-complex"),
            "{}",
            &source[..40]
        );
    }
}

#[test]
fn expensive_combinatorics_skip_the_analysis_and_keep_the_rust() {
    let source = "range(0, 1000000).combinations(500000).return";
    let result = inspect(source);

    assert!(result.rust.is_some());
    assert_eq!(codes(&result), ["analysis-skipped"]);
    assert_eq!(result.diagnostics[0].severity, Severity::Warning);
    assert_eq!(result.streams, []);
    assert_eq!(result.program, None);
}

#[test]
fn arithmetic_extremes_in_bounds_do_not_panic() {
    let max = i128::MAX;
    for source in [
        "enum E {}\nstruct S { a: int[0, E.max()] }".to_string(),
        format!("struct S {{ a: int[-{max} - 1, {max}] }}"),
        format!("struct S {{ a: int[-{max} - 1, {max}] }}\nstruct T {{ b: int[0, a.len()] }}"),
        format!("struct S {{ a: int[0, (-{max} - 1) / -1] }}"),
    ] {
        inspect(&source);
    }
}
