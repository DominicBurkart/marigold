use super::*;

#[test]
fn a_cell_count_written_as_a_constant_reports_constant_time_issue_415() {
    let cells = analyze_prefix("knapsack", None);
    assert_eq!(
        cells.streams[0].cardinality,
        Cardinality::Exact(10020u32.into())
    );
    let result = analyze_example("knapsack");
    assert_eq!(result.streams.len(), 1);
    let stream = &result.streams[0];
    assert_eq!(stream.cardinality, Cardinality::Exact(1u32.into()));
    assert_eq!(stream.time_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(2)").unwrap()
    );
    assert!(!stream.collects_input);
}

#[test]
fn the_capacity_row_held_by_the_fold_has_no_size_issue_501() {
    let stream = &analyze_example("knapsack").streams[0];
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(2)").unwrap()
    );
}
