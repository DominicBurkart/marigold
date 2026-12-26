use super::*;

#[test]
fn a_literal_tour_length_gives_a_permutational_class_not_factorial_issue_435() {
    let (program, stages) = analyze_with_named_input("tsp_brute_force");
    assert_eq!(stages, ["$n", "$n", "P($n, 10)", "P($n, 10)", "1"]);
    let stream = &program.streams[0];
    assert_eq!(stream.cardinality, Cardinality::from_str("1").unwrap());
    assert_eq!(stream.time_class, ComplexityClass::OPermutational(10));
    assert_eq!(stream.exact_time.to_string(), "O(3n!/(n-10)! + n)");
    assert!(stream.collects_input);
}

#[test]
fn the_named_space_is_the_collected_cities() {
    let (program, _) = analyze_with_named_input("tsp_brute_force");
    let stream = &program.streams[0];
    assert_eq!(stream.space_class, ComplexityClass::ON);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(n + 3)").unwrap()
    );
}

#[test]
fn an_unnamed_size_leaves_the_class_unknown() {
    let stream = &analyze_example("tsp_brute_force").streams[0];
    assert_eq!(stream.time_class, ComplexityClass::Unknown);
}
