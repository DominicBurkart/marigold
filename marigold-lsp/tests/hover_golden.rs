use lsp_types::{HoverContents, Position};

fn hover_text(text: &str, position: Position) -> String {
    let hover = marigold_lsp::hover::hover(text, position).expect("hover");
    let HoverContents::Markup(markup) = hover.contents else {
        panic!("expected markup")
    };
    markup.value
}

#[test]
fn golden_map_chain_prefers_exact_space() {
    let text = "x = range(0, 5).map(f)\nx.return";
    assert_eq!(
        hover_text(text, Position::new(0, 0)),
        "```marigold\nx = range(0, 5).map(f)\n```\nanalyzer estimate for the whole chain \u{b7} cardinality: 5 \u{b7} time: not estimated (calls user functions) \u{b7} space: O(1) \u{b7} collects input: no"
    );
}

#[test]
fn golden_huge_permutations_cardinality_is_readable() {
    let text = "range(0, 1000000).permutations(3).return";
    assert_eq!(
        hover_text(text, Position::new(0, 2)),
        "```marigold\nrange(0, 1000000).permutations(3).return\n```\nanalyzer estimate for the whole chain \u{b7} cardinality: ~1.0e18 \u{b7} time: not estimated (cardinality too large) \u{b7} space: not estimated (collects input) \u{b7} collects input: yes"
    );
}

#[test]
fn golden_collects_input_case() {
    let text = "x = range(0, 3).permutations(2)\nx.return";
    assert_eq!(
        hover_text(text, Position::new(0, 0)),
        "```marigold\nx = range(0, 3).permutations(2)\n```\nanalyzer estimate for the whole chain \u{b7} cardinality: 6 \u{b7} time: O(1) per whole stream \u{b7} space: not estimated (collects input) \u{b7} collects input: yes"
    );
}

#[test]
fn format_cardinality_unit_cases() {
    use marigold_grammar::complexity::Cardinality;
    use marigold_lsp::hover::format_cardinality;
    let exact = |s: &str| Cardinality::Exact(s.parse().unwrap());
    assert_eq!(format_cardinality(&exact("5")), "5");
    assert_eq!(
        format_cardinality(&exact("999999999999999")),
        "999999999999999"
    );
    assert_eq!(format_cardinality(&exact("1000000000000000")), "~1.0e15");
    assert_eq!(format_cardinality(&exact("999997000002000000")), "~1.0e18");
    assert_eq!(
        format_cardinality(&exact("123456789012345678901234567890")),
        "~1.2e29"
    );
    assert_eq!(format_cardinality(&Cardinality::Unknown), "?");
}

#[test]
fn golden_bare_range_space_uses_exact_space_not_space_class() {
    let text = "x = range(0, 5)\nx.return";
    assert_eq!(
        hover_text(text, Position::new(0, 0)),
        "```marigold\nx = range(0, 5)\n```\nanalyzer estimate for the whole chain \u{b7} cardinality: 5 \u{b7} time: O(1) per whole stream \u{b7} space: O(1) \u{b7} collects input: no"
    );
}

#[test]
fn large_cardinality_never_claims_o1_time() {
    let text = "range(0, 1000000).permutations(3).return";
    let shown = hover_text(text, Position::new(0, 2));
    assert!(!shown.contains("time: O(1)"), "{shown}");
    assert!(shown.contains("time: not estimated"), "{shown}");
}

#[test]
fn just_over_threshold_is_not_estimated_and_at_threshold_is_estimated() {
    let over = hover_text("x = range(0, 1000001)\nx.return", Position::new(0, 0));
    assert!(over.contains("time: not estimated"), "{over}");
    let at = hover_text("x = range(0, 1000000)\nx.return", Position::new(0, 0));
    assert!(at.contains("time: O(1) per whole stream"), "{at}");
}

#[test]
fn unknown_cardinality_is_not_estimated() {
    let text = "x = range(0, 5).filter(keep)\nx.return";
    let shown = hover_text(text, Position::new(0, 0));
    assert!(!shown.contains("time: O(1)"), "{shown}");
}

const DOUBLE: &str = "fn double(x: i32) -> i32 { x * 2 }\n";

fn hover_at(text: &str, needle: &str) -> String {
    let index = marigold_lsp::position::LineIndex::new(text);
    hover_text(text, index.position(text.rfind(needle).unwrap()))
}

#[test]
fn variable_calling_a_user_function_is_not_estimated() {
    let text = format!("{DOUBLE}x = range(0, 5).map(double)\nx.return");
    for needle in ["x.return", "return"] {
        let shown = hover_at(&text, needle);
        assert!(
            shown.contains("time: not estimated (calls user functions)"),
            "{needle}: {shown}"
        );
    }
}

#[test]
fn user_function_follows_a_chain_of_variables() {
    let text = format!("{DOUBLE}x = range(0, 5).map(double)\ny = x\ny.return");
    for needle in ["y = x", "y.return", "return"] {
        let shown = hover_at(&text, needle);
        assert!(
            shown.contains("time: not estimated (calls user functions)"),
            "{needle}: {shown}"
        );
    }
}

#[test]
fn a_later_use_of_a_function_does_not_taint_the_source_variable() {
    let text = format!("{DOUBLE}x = range(0, 5)\nx.map(double).return\nx.return");
    let shown = hover_at(&text, "return");
    assert!(shown.contains("time: O(1) per whole stream"), "{shown}");
}

proptest::proptest! {
    #[test]
    fn time_is_refused_exactly_when_some_ancestor_calls_a_function(
        steps in proptest::collection::vec((proptest::bool::ANY, proptest::option::of(0usize..8)), 1..8),
    ) {
        let mut text = String::from(DOUBLE);
        let mut calls: Vec<bool> = Vec::new();
        for (i, (maps, parent)) in steps.iter().enumerate() {
            let parent = parent.filter(|_| i > 0).map(|p| p % i);
            let source = parent.map_or("range(0, 5)".to_string(), |p| format!("v{p}"));
            let stage = if *maps { ".map(double)" } else { "" };
            text.push_str(&format!("v{i} = {source}{stage}\n"));
            calls.push(*maps || parent.is_some_and(|p| calls[p]));
        }
        for i in 0..steps.len() {
            text.push_str(&format!("v{i}.return\n"));
        }
        let uses = marigold_lsp::hover::function_use_ranges(&text);
        let nodes = marigold_grammar::marigold_stream_complexities(&text).unwrap();
        proptest::prop_assert_eq!(nodes.len(), 2 * steps.len());
        for (i, node) in nodes.iter().enumerate() {
            let refused = marigold_lsp::hover::time_estimate(node, &uses) == Err("calls user functions");
            proptest::prop_assert_eq!(refused, calls[i % steps.len()], "{}", text);
        }
    }
}
