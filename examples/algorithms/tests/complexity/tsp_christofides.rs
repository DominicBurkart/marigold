use super::*;

#[test]
fn only_the_spanning_tree_stream_is_counted_not_the_matching_issue_416() {
    let (program, stages) = analyze_with_named_input("tsp_christofides");
    assert_eq!(stages, ["$n", "$n", "$n^2", "1", "1", "1", "1"]);
    let stream = &program.streams[0];
    assert_eq!(stream.cardinality, Cardinality::from_str("1").unwrap());
    assert_eq!(stream.time_class, ComplexityClass::OPolynomial(2));
    assert_eq!(stream.exact_time.to_string(), "O(2n^2 + n)");
    assert!(stream.collects_input);
}

#[test]
fn the_edges_held_by_the_fold_are_not_counted_in_space_issue_501() {
    let (program, _) = analyze_with_named_input("tsp_christofides");
    let stream = &program.streams[0];
    assert_eq!(stream.space_class, ComplexityClass::ON);
    assert_eq!(stream.exact_space.to_string(), "O(n)");
}

#[test]
fn an_unnamed_size_leaves_the_class_unknown() {
    let stream = &analyze_example("tsp_christofides").streams[0];
    assert_eq!(stream.time_class, ComplexityClass::Unknown);
}
