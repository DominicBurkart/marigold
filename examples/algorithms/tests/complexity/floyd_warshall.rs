use super::*;
use marigold_grammar::sizes::InputSizes;

fn with_a_named_size() -> (ProgramComplexity, Vec<String>) {
    let source = include_str!("../../programs/floyd_warshall.marigold");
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
fn a_named_vertex_count_gives_the_cubic_time_class() {
    let (program, stages) = with_a_named_size();
    assert_eq!(stages, ["$n", "$n", "$n^3", "1"]);
    let stream = &program.streams[0];
    assert_eq!(stream.cardinality, Cardinality::from_str("1").unwrap());
    assert_eq!(stream.time_class, ComplexityClass::OPolynomial(3));
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(2n^3 + n)").unwrap()
    );
    assert!(stream.collects_input);
}

#[test]
fn the_square_matrix_held_by_the_fold_is_not_counted_in_space_issue_501() {
    let (program, _) = with_a_named_size();
    let stream = &program.streams[0];
    assert_eq!(stream.space_class, ComplexityClass::ON);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(n + 2)").unwrap()
    );
}

#[test]
fn an_unnamed_size_leaves_the_class_unknown() {
    let result = analyze_example("floyd_warshall");
    assert_eq!(result.streams.len(), 1);
    let stream = &result.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::Unknown);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(? + 2n^3)").unwrap()
    );
    assert_eq!(stream.space_class, ComplexityClass::Unknown);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(? + 2)").unwrap()
    );
}
