use super::*;

#[test]
fn floyd_warshall() {
    let result = analyze_example("floyd_warshall");
    assert_eq!(result.streams.len(), 1);
    let stream = &result.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(1)").unwrap()
    );
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(1)").unwrap()
    );
    assert_eq!(stream.cardinality, Cardinality::Exact(1u32.into()));
    assert!(!stream.collects_input);
}

#[test]
fn floyd_warshall_canonical_class_is_not_representable() {
    let vertices = analyze_prefix("floyd_warshall", None);
    assert_eq!(
        vertices.streams[0].cardinality,
        Cardinality::Exact(8u32.into())
    );
    let result = analyze_example("floyd_warshall");
    assert_ne!(
        result.streams[0].time_class,
        ComplexityClass::OPolynomial(3)
    );
    assert_ne!(
        result.streams[0].space_class,
        ComplexityClass::OPolynomial(2)
    );
}
