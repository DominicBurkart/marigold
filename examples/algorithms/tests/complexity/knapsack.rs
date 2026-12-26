use super::*;

#[test]
fn knapsack() {
    let result = analyze_example("knapsack");
    assert_eq!(result.streams.len(), 1);
    let stream = &result.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(2)").unwrap()
    );
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(2)").unwrap()
    );
    assert_eq!(stream.cardinality, Cardinality::Exact(1u32.into()));
    assert!(!stream.collects_input);
}

#[test]
fn knapsack_canonical_class_is_not_representable() {
    let items = analyze_prefix("knapsack", None);
    assert_eq!(
        items.streams[0].cardinality,
        Cardinality::Exact(14u32.into())
    );
    let folded = analyze_prefix("knapsack", Some("fold"));
    assert_eq!(
        folded.streams[0].cardinality,
        Cardinality::Exact(1u32.into())
    );
    let result = analyze_example("knapsack");
    assert_ne!(
        result.streams[0].time_class,
        ComplexityClass::OPolynomial(2)
    );
    assert_ne!(result.streams[0].space_class, ComplexityClass::ON);
}
