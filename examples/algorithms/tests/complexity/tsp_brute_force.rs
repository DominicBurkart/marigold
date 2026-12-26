use super::*;

#[test]
fn tsp_brute_force() {
    let result = analyze_example("tsp_brute_force");
    assert_eq!(result.streams.len(), 1);
    let stream = &result.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(3)").unwrap()
    );
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(3)").unwrap()
    );
    assert_eq!(stream.cardinality, Cardinality::Exact(1u32.into()));
    assert!(stream.collects_input);
}

#[test]
fn tsp_brute_force_canonical_class_differs() {
    let result = analyze_example("tsp_brute_force");
    assert_ne!(result.streams[0].time_class, ComplexityClass::OFactorial);
    assert_ne!(
        result.streams[0].time_class,
        ComplexityClass::OPermutational(9)
    );
    let permuted = analyze_prefix("tsp_brute_force", Some("permutations"));
    assert_eq!(
        permuted.streams[0].cardinality,
        Cardinality::Exact(362_880u32.into())
    );
}
