use super::*;
use marigold_grammar::sizes::InputSizes;

fn with_a_named_size() -> (ProgramComplexity, Vec<String>) {
    let source = include_str!("../../programs/binary_search.marigold");
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    let analysis = marigold_grammar::marigold_analyze_with_sizes(source, &sizes).unwrap();
    let stages = analysis.streams[0]
        .stages
        .iter()
        .map(|stage| stage.resolution.hi().unwrap().to_string())
        .collect();
    (analysis.program, stages)
}

#[test]
fn the_halvings_of_each_query_are_not_counted_issue_416() {
    let (program, stages) = with_a_named_size();
    assert_eq!(stages, ["$n", "$n", "$n"]);
    let stream = &program.streams[0];
    assert_eq!(stream.cardinality, Cardinality::from_str("$n").unwrap());
    assert_eq!(stream.time_class, ComplexityClass::ON);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(2n)").unwrap()
    );
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(2)").unwrap()
    );
    assert!(!stream.collects_input);
}

#[test]
fn an_unnamed_size_leaves_the_class_unknown() {
    let result = analyze_example("binary_search");
    assert_eq!(result.streams.len(), 1);
    let stream = &result.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::Unknown);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(2?)").unwrap()
    );
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(2)").unwrap()
    );
}
