use super::*;

#[test]
fn tsp_held_karp() {
    let result = analyze_example("tsp_held_karp");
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
fn held_karp_canonical_class_is_not_representable() {
    let masks = analyze_prefix("tsp_held_karp", None);
    assert_eq!(
        masks.streams[0].cardinality,
        Cardinality::Exact(((1u32 << 9) - 1).into())
    );
    let result = analyze_example("tsp_held_karp");
    assert_eq!(result.streams[0].time_class, ComplexityClass::O1);
}
