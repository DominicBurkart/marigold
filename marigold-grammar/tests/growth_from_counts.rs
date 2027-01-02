use marigold_grammar::complexity::StreamComplexity;
use marigold_grammar::sizes::InputSizes;
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use proptest::prelude::*;

const STRUCT: &str = "struct D { x: i32 }\n";
const F: &str = "read_file(\"d.csv\", csv, struct=D).ok_or_panic()";

fn sized_program(program: &str) -> StreamComplexity {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    marigold_analyze_with_sizes(&format!("{STRUCT}{program}"), &sizes)
        .unwrap()
        .program
        .streams
        .remove(0)
}

fn sized(stages: &str) -> StreamComplexity {
    sized_program(&format!("{F}{stages}.return"))
}

fn unsized_stream(program: &str) -> StreamComplexity {
    marigold_analyze(program).unwrap().streams.remove(0)
}

fn figures(stream: &StreamComplexity) -> [String; 4] {
    [
        stream.time_class.to_string(),
        stream.exact_time.to_string(),
        stream.space_class.to_string(),
        stream.exact_space.to_string(),
    ]
}

#[test]
fn a_combinatorial_stage_over_a_capped_input_takes_constant_work() {
    assert_eq!(
        figures(&sized(".keep_first_n(5, c).combinations(2)")),
        ["O(n)", "O(2n)", "O(1)", "O(3)"]
    );
    let mapped = sized(".keep_first_n(5, c).combinations(2).map(f)");
    assert_eq!(mapped.time_class.to_string(), "O(n)");
    assert_eq!(mapped.exact_time.to_string(), "O(2n)");
}

#[test]
fn every_kind_of_combinatorial_stage_over_a_cap_takes_constant_work() {
    for stages in [
        ".keep_first_n(5, c).permutations(2)",
        ".keep_first_n(5, c).permutations_with_replacement(2)",
        ".keep_first_n(5, c).filter(f).combinations(2)",
        ".keep_first_n(5, c).combinations(2).combinations(2)",
    ] {
        let stream = sized(stages);
        assert_eq!(stream.time_class.to_string(), "O(n)", "{stages}");
        assert_eq!(stream.exact_time.to_string(), "O(2n)", "{stages}");
        assert_eq!(stream.space_class.to_string(), "O(1)", "{stages}");
    }
}

#[test]
fn a_cap_held_in_a_variable_still_caps_a_combinatorial_stage() {
    let stream = sized_program(&format!(
        "x = {F}.keep_first_n(5, c)\nx.combinations(2).return"
    ));
    assert_eq!(stream.exact_time.to_string(), "O(2n)");
    assert_eq!(stream.space_class.to_string(), "O(1)");
}

#[test]
fn a_cap_on_an_unbound_input_still_caps_a_combinatorial_stage() {
    let stream = unsized_stream(&format!(
        "{STRUCT}{F}.keep_first_n(5, c).combinations(2).return"
    ));
    assert_eq!(stream.exact_time.to_string(), "O(2?)");
}

#[test]
fn a_cap_over_a_filtered_constant_caps_a_combinatorial_stage() {
    let stream =
        unsized_stream("range(0, 256).keep_first_n(5, c).filter(f).combinations(2).return");
    assert_eq!(stream.time_class.to_string(), "O(1)");
    assert_eq!(stream.space_class.to_string(), "O(1)");
}

#[test]
fn a_cap_stops_a_composed_count_from_being_charged_again() {
    let stream = sized(".combinations(3).keep_first_n(5, c).combinations(2)");
    assert_eq!(stream.exact_time.to_string(), "O(2C(n,3) + n)");
    assert_eq!(stream.space_class.to_string(), "O(n)");
    assert_eq!(stream.exact_space.to_string(), "O(n)");
    let mapped = sized(".combinations(3).keep_first_n(5, c).combinations(2).map(f)");
    assert_eq!(mapped.time_class.to_string(), "O(C(n,3))");
}

#[test]
fn choosing_none_takes_constant_work() {
    assert_eq!(sized(".combinations(0)").exact_time.to_string(), "O(n)");
    assert_eq!(sized(".permutations(0)").exact_time.to_string(), "O(n)");
    assert_eq!(
        sized(".combinations(0).combinations(2)")
            .time_class
            .to_string(),
        "O(n)"
    );
    assert_eq!(
        sized(".permutations(0).permutations(2)")
            .time_class
            .to_string(),
        "O(n)"
    );
}

#[test]
fn choosing_none_from_an_undeclared_source_takes_constant_time() {
    let stream = unsized_stream("nope.combinations(0).return");
    assert_eq!(stream.time_class.to_string(), "O(1)");
    assert_eq!(stream.space_class.to_string(), "O(?)");
}

#[test]
fn a_filtered_constant_keeps_its_combinatorial_class() {
    let stream = unsized_stream("range(0, 256).filter(f).permutations(2).return");
    assert_eq!(stream.time_class.to_string(), "O(n!/(n-2)!)");
    assert_eq!(stream.space_class.to_string(), "O(n)");
}

#[test]
fn an_empty_power_is_left_as_it_was() {
    assert_eq!(
        sized(".permutations_with_replacement(0)")
            .exact_time
            .to_string(),
        "O(n + n^0)"
    );
}

proptest! {
    #[test]
    fn a_combinatorial_stage_after_a_cap_adds_no_growth(
        cap in 0u64..1_000_000,
        stage in prop::sample::select(vec![
            "combinations",
            "permutations",
            "permutations_with_replacement",
        ]),
        k in 0u64..6,
    ) {
        let capped = format!(".keep_first_n({cap}, c)");
        let extended = sized(&format!("{capped}.{stage}({k})"));
        prop_assert_eq!(
            extended.exact_time.to_string(),
            sized(&capped).exact_time.to_string()
        );
        prop_assert_eq!(extended.space_class.to_string(), "O(1)");
    }
}
