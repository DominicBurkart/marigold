use marigold_grammar::complexity::ComplexityClass::{OCombinatorial, OPermutational, ON};
use marigold_grammar::complexity::StreamComplexity;
use marigold_grammar::sizes::InputSizes;
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use proptest::prelude::*;

const STRUCT: &str = "struct D { x: u32 }\n";
const READ: &str = "read_file(\"d.csv\", csv, struct=D).ok_or_panic()";

fn sized_program(program: &str) -> StreamComplexity {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    marigold_analyze_with_sizes(&format!("{STRUCT}{program}"), &sizes)
        .unwrap()
        .program
        .streams
        .remove(0)
}

fn sized(stages: &str) -> StreamComplexity {
    sized_program(&format!("{READ}{stages}.return"))
}

fn exact(stages: &str) -> String {
    sized(stages).exact_time.to_string()
}

#[test]
fn a_map_after_a_constant_cap_is_not_charged_the_input() {
    let stream = sized(".keep_first_n(5, c).map(g)");
    assert_eq!(stream.exact_time.to_string(), "O(2n)");
    assert_eq!(stream.time_class, ON);
}

#[test]
fn a_fold_after_a_constant_cap_is_not_charged_the_input() {
    assert_eq!(exact(".keep_first_n(5, c).fold(0, g)"), "O(2n)");
}

#[test]
fn every_stage_after_a_constant_cap_is_not_charged_the_input() {
    assert_eq!(exact(".keep_first_n(5, c).filter(p).map(g)"), "O(2n)");
}

#[test]
fn a_cap_on_an_unbound_input_is_not_charged_as_the_input() {
    let program =
        marigold_analyze(&format!("{STRUCT}{READ}.keep_first_n(5, c).map(g).return")).unwrap();
    assert_eq!(program.streams[0].exact_time.to_string(), "O(2?)");
}

#[test]
fn a_cap_held_in_a_variable_is_not_charged_the_input() {
    let stream = sized_program(&format!("x = {READ}.keep_first_n(5, c)\nx.map(g).return"));
    assert_eq!(stream.exact_time.to_string(), "O(2n)");
}

#[test]
fn a_stage_after_combinations_of_a_cap_is_not_charged() {
    let collected = exact(".keep_first_n(5, c).combinations(2)");
    let mapped = sized(".keep_first_n(5, c).combinations(2).map(g)");
    assert_eq!(mapped.exact_time.to_string(), collected);
    assert_eq!(mapped.time_class, OCombinatorial(2));
}

#[test]
fn a_stage_before_the_cap_is_still_charged_the_input() {
    assert_eq!(exact(".map(g).keep_first_n(5, c)"), "O(3n)");
}

#[test]
fn permutations_of_a_cap_keep_their_single_stage_class() {
    let stream = sized(".keep_first_n(5, c).permutations(2)");
    assert_eq!(stream.time_class, OPermutational(2));
    assert_eq!(stream.space_class, ON);
}

proptest! {
    #[test]
    fn no_linear_stage_after_a_cap_adds_work(
        cap in 0u64..1_000_000,
        stages in prop::collection::vec(
            prop::sample::select(vec![".map(g)", ".filter(p)", ".filter_map(q)"]),
            0..6,
        ),
    ) {
        let capped = format!(".keep_first_n({cap}, c)");
        let extended = format!("{capped}{}", stages.concat());
        prop_assert_eq!(exact(&extended), exact(&capped));
    }
}
