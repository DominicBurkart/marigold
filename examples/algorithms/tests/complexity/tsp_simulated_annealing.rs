use super::*;

#[test]
fn a_proposal_count_written_as_a_constant_reports_constant_time_issue_415() {
    let (program, stages) = analyze_stages("tsp_simulated_annealing", Default::default());
    assert_eq!(stages, ["20000", "20000", "20000", "1", "1"]);
    let stream = &program.streams[0];
    assert_eq!(stream.cardinality, Cardinality::Exact(1u32.into()));
    assert_eq!(stream.time_class, ComplexityClass::O1);
    assert_eq!(stream.exact_time.to_string(), "O(4)");
    assert!(!stream.collects_input);
}

#[test]
fn the_state_held_by_the_fold_has_no_size_issue_501() {
    let stream = &analyze_example("tsp_simulated_annealing").streams[0];
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(stream.exact_space.to_string(), "O(4)");
}
