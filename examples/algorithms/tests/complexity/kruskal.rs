use super::*;

#[test]
fn keep_first_n_is_charged_one_unit_per_item_not_a_sort() {
    let (program, stages) = analyze_with_named_input("kruskal");
    assert_eq!(
        stages,
        [
            "$n",
            "$n",
            "C($n, 1)",
            "C($n, 1)",
            "min(C($n, 1), 65536)",
            "1",
            "1"
        ]
    );
    let stream = &program.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::OCombinatorial(1));
    assert_eq!(stream.exact_time.to_string(), "O(4C(n,1) + n)");
    assert_eq!(stream.cardinality, Cardinality::from_str("1").unwrap());
    assert!(stream.collects_input);
}

#[test]
fn the_forest_held_by_the_fold_is_not_counted_in_space_issue_501() {
    let (program, _) = analyze_with_named_input("kruskal");
    let stream = &program.streams[0];
    assert_eq!(stream.space_class, ComplexityClass::ON);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(n + 5)").unwrap()
    );
}

#[test]
fn an_unnamed_size_leaves_the_class_unknown() {
    let stream = &analyze_example("kruskal").streams[0];
    assert_eq!(stream.time_class, ComplexityClass::Unknown);
}
