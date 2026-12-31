use std::cmp::Ordering;

use marigold_grammar::complexity::{ComplexityClass, ExactComplexity};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::InputSizes;
use proptest::prelude::*;

fn ln_factorial(n: f64) -> f64 {
    n * n.ln() - n + 0.5 * (2.0 * std::f64::consts::PI * n).ln()
}

fn ln_falling(n: f64, k: u64) -> f64 {
    (0..k).map(|i| (n - i as f64).ln()).sum()
}

fn ln_growth(class: &ComplexityClass, n: f64) -> Option<f64> {
    Some(match class {
        ComplexityClass::O1 => 0.0,
        ComplexityClass::OLogN => n.ln().ln(),
        ComplexityClass::ON => n.ln(),
        ComplexityClass::ONLogK(k) => n.ln() + (*k as f64).ln().max(1.0).ln(),
        ComplexityClass::ONLogN => n.ln() + n.ln().ln(),
        ComplexityClass::OPolynomial(k) => *k as f64 * n.ln(),
        ComplexityClass::OCombinatorial(k) => ln_falling(n, *k) - ln_factorial_small(*k),
        ComplexityClass::OPermutational(k) => ln_falling(n, *k),
        ComplexityClass::OFactorial => ln_factorial(n),
        ComplexityClass::Unknown => return None,
    })
}

fn ln_factorial_small(k: u64) -> f64 {
    (1..=k).map(|i| (i as f64).ln()).sum()
}

fn grows_no_faster(a: &ComplexityClass, b: &ComplexityClass) -> bool {
    let (Some(a1), Some(b1)) = (ln_growth(a, 1e4), ln_growth(b, 1e4)) else {
        return *b == ComplexityClass::Unknown;
    };
    let (a2, b2) = (ln_growth(a, 1e8).unwrap(), ln_growth(b, 1e8).unwrap());
    (a2 - b2) <= (a1 - b1) + 1e-6
}

fn arb_class() -> impl Strategy<Value = ComplexityClass> {
    prop_oneof![
        Just(ComplexityClass::O1),
        Just(ComplexityClass::OLogN),
        Just(ComplexityClass::ON),
        (1..40u64).prop_map(ComplexityClass::ONLogK),
        Just(ComplexityClass::ONLogN),
        (0..40u64).prop_map(ComplexityClass::OPolynomial),
        (0..40u64).prop_map(ComplexityClass::OCombinatorial),
        (0..40u64).prop_map(ComplexityClass::OPermutational),
        Just(ComplexityClass::OFactorial),
        Just(ComplexityClass::Unknown),
    ]
}

#[test]
fn a_higher_degree_polynomial_outranks_a_lower_degree_combination() {
    assert!(ComplexityClass::OPolynomial(5) > ComplexityClass::OCombinatorial(2));
    assert!(ComplexityClass::OPolynomial(100) > ComplexityClass::OCombinatorial(2));
    assert!(ComplexityClass::OCombinatorial(50) > ComplexityClass::OPermutational(2));
    assert!(ComplexityClass::OCombinatorial(3) > ComplexityClass::OPolynomial(2));
}

#[test]
fn equal_degree_classes_keep_their_relative_order() {
    assert!(ComplexityClass::OPolynomial(3) < ComplexityClass::OCombinatorial(3));
    assert!(ComplexityClass::OCombinatorial(3) < ComplexityClass::OPermutational(3));
    assert!(ComplexityClass::ON < ComplexityClass::OPolynomial(1));
    assert!(ComplexityClass::OPermutational(1) < ComplexityClass::ONLogK(2));
    assert!(ComplexityClass::ONLogK(2) < ComplexityClass::ONLogK(3));
    assert!(ComplexityClass::ONLogK(3) < ComplexityClass::ONLogN);
}

#[test]
fn degree_zero_and_one_classes_sit_with_constant_and_linear() {
    assert!(ComplexityClass::O1 < ComplexityClass::OPolynomial(0));
    assert!(ComplexityClass::O1 < ComplexityClass::OCombinatorial(0));
    assert!(ComplexityClass::O1 < ComplexityClass::OPermutational(0));
    assert!(ComplexityClass::OCombinatorial(0) < ComplexityClass::OLogN);
    assert!(ComplexityClass::OPolynomial(0) < ComplexityClass::OLogN);
    assert!(ComplexityClass::OPermutational(1) < ComplexityClass::ONLogN);
    assert!(ComplexityClass::OPolynomial(1) < ComplexityClass::ONLogN);
    assert!(ComplexityClass::OPolynomial(1) > ComplexityClass::OLogN);
}

#[test]
fn factorial_outranks_every_fixed_degree_and_unknown_outranks_all() {
    assert!(ComplexityClass::OFactorial > ComplexityClass::OPolynomial(u64::MAX));
    assert!(ComplexityClass::OFactorial > ComplexityClass::OPermutational(u64::MAX));
    assert!(ComplexityClass::Unknown > ComplexityClass::OFactorial);
}

#[test]
fn classes_that_differ_never_compare_equal() {
    for (a, b) in [
        (ComplexityClass::ONLogK(1), ComplexityClass::ONLogK(2)),
        (
            ComplexityClass::OPolynomial(999_995),
            ComplexityClass::OCombinatorial(0),
        ),
        (
            ComplexityClass::OCombinatorial(1_000_000),
            ComplexityClass::OPermutational(0),
        ),
        (ComplexityClass::ON, ComplexityClass::OPolynomial(1)),
        (ComplexityClass::O1, ComplexityClass::OPolynomial(0)),
    ] {
        assert_ne!(a, b);
        assert_ne!(a.cmp(&b), Ordering::Equal, "{a} and {b}");
    }
}

#[test]
fn exact_complexity_keeps_every_distinct_class_as_its_own_term() {
    let classes = [
        ComplexityClass::ONLogK(1),
        ComplexityClass::ONLogK(2),
        ComplexityClass::OPolynomial(999_995),
        ComplexityClass::OCombinatorial(0),
    ];
    let mut forward = ExactComplexity::new();
    for class in &classes {
        forward.add_work(class.clone(), 1);
    }
    let mut backward = ExactComplexity::new();
    for class in classes.iter().rev() {
        backward.add_work(class.clone(), 1);
    }
    assert_eq!(forward, backward);
    let printed = forward.to_string();
    for needle in ["n*log(1)", "n*log(2)", "n^999995", "C(n,0)"] {
        assert!(printed.contains(needle), "{printed} lacks {needle}");
    }
    assert_eq!(forward.simplified(), ComplexityClass::OPolynomial(999_995));
}

#[test]
fn program_class_is_the_fastest_growing_stream_class() {
    let source = "struct D { x: i32 }\n\
        read_file(\"d.csv\", csv, struct=D).ok_or_panic().combinations(2).write_file(\"a.csv\", csv)\n\
        read_file(\"d.csv\", csv, struct=D).ok_or_panic().permutations_with_replacement(5).write_file(\"b.csv\", csv)";
    let sizes = InputSizes::new()
        .bind(0, "n")
        .unwrap()
        .bind(1, "m")
        .unwrap();
    let program = marigold_analyze_with_sizes(source, &sizes).unwrap().program;
    assert_eq!(
        program.streams[0].time_class,
        ComplexityClass::OCombinatorial(2)
    );
    assert_eq!(
        program.streams[1].time_class,
        ComplexityClass::OPolynomial(5)
    );
    assert_eq!(program.program_time, ComplexityClass::OPolynomial(5));
    assert_eq!(
        program.program_exact_time.simplified(),
        ComplexityClass::OPolynomial(5)
    );
}

proptest! {
    #[test]
    fn order_is_equal_exactly_when_classes_are_equal(a in arb_class(), b in arb_class()) {
        prop_assert_eq!(a.cmp(&b) == Ordering::Equal, a == b);
    }

    #[test]
    fn order_is_antisymmetric(a in arb_class(), b in arb_class()) {
        prop_assert_eq!(a.cmp(&b), b.cmp(&a).reverse());
    }

    #[test]
    fn order_is_transitive(a in arb_class(), b in arb_class(), c in arb_class()) {
        if a <= b && b <= c {
            prop_assert!(a <= c);
        }
    }

    #[test]
    fn a_lower_class_never_outgrows_a_higher_one(a in arb_class(), b in arb_class()) {
        if a <= b {
            prop_assert!(grows_no_faster(&a, &b), "{} ranks at or below {} but grows faster", a, b);
        }
    }

    #[test]
    fn max_returns_the_class_that_grows_at_least_as_fast(a in arb_class(), b in arb_class()) {
        let top = a.clone().max(b.clone());
        prop_assert!(grows_no_faster(&a, &top));
        prop_assert!(grows_no_faster(&b, &top));
    }

    #[test]
    fn merging_exact_complexities_commutes_for_any_classes(
        left in proptest::collection::vec((arb_class(), 1..5u64), 0..6),
        right in proptest::collection::vec((arb_class(), 1..5u64), 0..6),
    ) {
        let build = |terms: &[(ComplexityClass, u64)]| {
            let mut exact = ExactComplexity::new();
            for (class, count) in terms {
                exact.add_work(class.clone(), *count);
            }
            exact
        };
        let mut ab = build(&left);
        ab.merge(&build(&right));
        let mut ba = build(&right);
        ba.merge(&build(&left));
        prop_assert_eq!(ab, ba);
    }
}
