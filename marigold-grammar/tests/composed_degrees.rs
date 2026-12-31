use marigold_grammar::complexity::ComplexityClass::{self, OCombinatorial, OPolynomial, Unknown};
use marigold_grammar::complexity::StreamComplexity;
use marigold_grammar::sizes::InputSizes;
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};

fn source(stages: &str) -> String {
    format!(
        "struct D {{ x: i32 }}\n\
         read_file(\"d.csv\", csv, struct=D).ok_or_panic(){stages}.write_file(\"a.csv\", csv)"
    )
}

fn sized(stages: &str) -> StreamComplexity {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    marigold_analyze_with_sizes(&source(stages), &sizes)
        .unwrap()
        .program
        .streams
        .remove(0)
}

fn time(stages: &str) -> ComplexityClass {
    sized(stages).time_class
}

#[test]
fn a_combination_of_combinations_has_the_product_of_the_degrees() {
    assert_eq!(time(".combinations(3).combinations(2)"), OPolynomial(6));
}

#[test]
fn a_power_of_permutations_has_the_product_of_the_degrees() {
    assert_eq!(
        time(".permutations(2).permutations_with_replacement(2)"),
        OPolynomial(4)
    );
}

#[test]
fn a_linear_stage_after_a_composed_count_keeps_its_degree() {
    let stream = sized(".combinations(3).combinations(2).map(f)");
    assert_eq!(stream.time_class, OPolynomial(6));
    assert!(stream.exact_time.to_string().contains("n^6"));
}

#[test]
fn collecting_a_composed_count_takes_space_of_its_degree() {
    let stream = sized(".combinations(3).combinations(2).combinations(2)");
    assert_eq!(stream.space_class, OPolynomial(6));
    assert_eq!(stream.time_class, OPolynomial(12));
}

#[test]
fn a_single_combinatorial_stage_keeps_its_class() {
    assert_eq!(time(".combinations(2)"), OCombinatorial(2));
    assert_eq!(time(".filter(f).combinations(2)"), OCombinatorial(2));
}

#[test]
fn an_unnamed_input_stays_unknown() {
    let program = marigold_analyze(&source(".combinations(3).combinations(2)")).unwrap();
    assert_eq!(program.program_time, Unknown);
    assert_eq!(program.program_space, Unknown);
}

#[test]
fn a_constant_cap_stops_the_degree_from_composing() {
    let stream = sized(".combinations(3).keep_first_n(5, cmp).combinations(2)");
    assert_eq!(stream.time_class, OCombinatorial(3));
    assert!(!stream.exact_time.to_string().contains("n^6"));
}

#[test]
fn permutations_of_a_composed_count_multiply_the_degrees() {
    assert_eq!(time(".combinations(2).permutations(2)"), OPolynomial(4));
}

#[test]
fn a_cap_still_holds_for_later_stages() {
    for tail in [".map(f)", ".filter(f).combinations(2)"] {
        let stream = sized(&format!(
            ".combinations(3).keep_first_n(5, cmp).combinations(2){tail}"
        ));
        assert_eq!(stream.time_class, OCombinatorial(3), "{tail}");
        assert!(!stream.exact_time.to_string().contains("n^6"), "{tail}");
    }
}

#[test]
fn a_filter_after_the_cap_keeps_the_cap() {
    let stream = sized(".combinations(3).keep_first_n(5, cmp).filter(f).combinations(2)");
    assert_eq!(stream.time_class, OCombinatorial(3));
    assert!(!stream.exact_time.to_string().contains("n^6"));
}

#[test]
fn space_after_a_capped_composed_count_is_not_promoted_to_its_degree() {
    let program = marigold_analyze(
        "range(0, 100).filter(f).combinations(3).combinations(2).keep_first_n(5, c).combinations(2).return",
    )
    .unwrap();
    assert_eq!(program.program_space, OCombinatorial(3));
}

#[test]
fn choosing_none_of_a_composed_count_keeps_the_single_stage_class() {
    let exact = sized(".combinations(3).combinations(0)")
        .exact_time
        .to_string();
    assert!(exact.contains("C(n,0)"), "{exact}");
    assert!(!exact.contains("n^0"), "{exact}");
}
