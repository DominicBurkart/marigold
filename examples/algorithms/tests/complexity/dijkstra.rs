use super::*;

#[test]
fn a_named_vertex_count_gives_the_quadratic_time_class() {
    let (program, stages) = analyze_with_named_input("dijkstra");
    assert_eq!(stages, ["$n", "$n", "$n^2", "1", "1"]);
    let stream = &program.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::OPolynomial(2));
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(2n^2 + n + 1)").unwrap()
    );
    assert_eq!(stream.cardinality, Cardinality::from_str("1").unwrap());
}

#[test]
fn the_graph_and_distances_held_by_the_fold_are_not_counted_in_space_issue_501() {
    let (program, _) = analyze_with_named_input("dijkstra");
    let stream = &program.streams[0];
    assert_eq!(stream.space_class, ComplexityClass::ON);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(n + 3)").unwrap()
    );
}

#[test]
fn an_unnamed_size_leaves_the_class_unknown() {
    let stream = &analyze_example("dijkstra").streams[0];
    assert_eq!(stream.time_class, ComplexityClass::Unknown);
}
