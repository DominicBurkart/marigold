use std::num::NonZeroU64;
use std::str::FromStr;

use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName, Symbolic};
use marigold_grammar::sizes::{InvalidResolution, ReasonCode, Resolution};
use num_bigint::BigUint;
use proptest::prelude::*;

fn parse(text: &str) -> Symbolic {
    Symbolic::from_str(text).unwrap_or_else(|e| panic!("{text}: {e}"))
}

fn constant(value: u64) -> Symbolic {
    Symbolic::Constant(BigUint::from(value))
}

fn param(name: &str) -> Symbolic {
    Symbolic::Param(SizeName::new(name).unwrap())
}

fn exponential(base: u64, exponent: Symbolic) -> Symbolic {
    Symbolic::Exponential {
        base: NonZeroU64::new(base).unwrap(),
        exponent: Box::new(exponent),
    }
}

fn factorial(operand: Symbolic) -> Symbolic {
    Symbolic::Factorial(Box::new(operand))
}

fn power(n: Symbolic, k: u64) -> Symbolic {
    Symbolic::PermutationsWithReplacement { n: Box::new(n), k }
}

fn filtered(inner: Symbolic) -> Symbolic {
    Symbolic::Filtered(Box::new(inner))
}

fn sizes(n: u64) -> SizeBindings {
    SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(n))])
}

fn big(value: u64) -> Option<BigUint> {
    Some(BigUint::from(value))
}

fn prints_and_parses_back(tree: &Symbolic, text: &str) {
    assert_eq!(tree.to_string(), text);
    assert_eq!(&parse(text), tree, "{text}");
}

#[test]
fn exponentials_and_factorials_round_trip() {
    let n = || param("n");
    for (tree, text) in [
        (exponential(2, n()), "2^$n"),
        (exponential(2, constant(3)), "2^(3)"),
        (power(constant(2), 8), "2^8"),
        (
            exponential(
                3,
                Symbolic::Permutations {
                    n: Box::new(n()),
                    k: 2,
                },
            ),
            "3^P($n, 2)",
        ),
        (exponential(2, power(n(), 2)), "2^($n^2)"),
        (
            exponential(2, Symbolic::Sum(vec![n(), param("m")])),
            "2^($n + $m)",
        ),
        (exponential(2, filtered(n())), "2^(\u{2264}$n)"),
        (exponential(2, factorial(n())), "2^($n!)"),
        (exponential(2, exponential(2, n())), "2^(2^$n)"),
        (power(exponential(2, n()), 2), "(2^$n)^2"),
        (factorial(n()), "$n!"),
        (factorial(constant(5)), "5!"),
        (factorial(factorial(n())), "($n!)!"),
        (factorial(filtered(n())), "(\u{2264}$n)!"),
        (factorial(exponential(2, n())), "(2^$n)!"),
        (
            factorial(Symbolic::Sum(vec![param("a"), param("b")])),
            "($a + $b)!",
        ),
        (filtered(factorial(n())), "\u{2264}$n!"),
        (filtered(exponential(2, n())), "\u{2264}2^$n"),
        (power(factorial(n()), 2), "$n!^2"),
        (power(filtered(exponential(2, n())), 2), "(\u{2264}2^$n)^2"),
        (
            power(filtered(filtered(exponential(2, n()))), 2),
            "(\u{2264}\u{2264}2^$n)^2",
        ),
        (
            Symbolic::Product(vec![exponential(2, n()), power(n(), 2)]),
            "2^$n * $n^2",
        ),
    ] {
        prints_and_parses_back(&tree, text);
    }
    assert_eq!(parse("2^($n)"), exponential(2, n()));
}

#[test]
fn ambiguous_or_unsupported_forms_do_not_parse() {
    for text in [
        "2^$n^2",
        "2^3^$n",
        "0^$n",
        "$n!!",
        "$n^$m",
        "2^\u{2264}$n",
        "2^$n!",
        "18446744073709551616^$n",
        "!",
        "2^",
    ] {
        assert!(Symbolic::from_str(text).is_err(), "{text:?} parsed");
    }
}

#[test]
fn exponentials_and_factorials_evaluate_under_bindings() {
    for (text, n, value) in [
        ("2^$n", 10, 1024),
        ("$n!", 0, 1),
        ("$n!", 5, 120),
        ("3^C($n, 2)", 4, 729),
        ("2^$n * $n^2", 5, 800),
    ] {
        assert_eq!(parse(text).evaluate(&sizes(n)), big(value), "{text}");
    }
    let bounded = parse("\u{2264}2^$n");
    assert_eq!(bounded.evaluate(&sizes(5)), None);
    assert_eq!(bounded.upper_bound_with(&sizes(5)), big(32));
    assert_eq!(parse("2^$n").evaluate(&SizeBindings::new()), None);
}

#[test]
fn counts_past_the_size_cap_are_not_computed() {
    assert_eq!(
        parse("2^$n").evaluate(&sizes(524_288)).map(|v| v.bits()),
        Some(524_289)
    );
    assert_eq!(parse("2^$n").evaluate(&sizes(524_289)), None);
    let mut huge = SizeBindings::new();
    huge.insert(SizeName::new("n").unwrap(), BigUint::from(u64::MAX) + 1u32);
    assert_eq!(parse("2^$n").evaluate(&huge), None);
    assert_eq!(parse("1^$n").evaluate(&huge), big(1));
    assert_eq!(parse("$n!").evaluate(&huge), None);
    assert_eq!(parse("$n!").evaluate(&sizes(100_000)), None);
    assert_eq!(parse("2^(2^$n)").evaluate(&sizes(40)), None);
}

#[test]
fn classes_never_report_a_count_beyond_every_power_as_polynomial() {
    for (text, class) in [
        ("2^$n", ComplexityClass::Unknown),
        ("($n^2)!", ComplexityClass::Unknown),
        ("2^$n * $n", ComplexityClass::Unknown),
        ("(2^$n)^2", ComplexityClass::Unknown),
        ("$n!^2", ComplexityClass::Unknown),
        ("P($n!, 2)", ComplexityClass::Unknown),
        ("C(2^$n, 2)", ComplexityClass::Unknown),
        ("C(min(2^$n, $n^3), 2)", ComplexityClass::Unknown),
        ("C(\u{2264}2^$n, 2)", ComplexityClass::Unknown),
        ("(2^$n + $n)^2", ComplexityClass::Unknown),
        ("$n!", ComplexityClass::OFactorial),
        ("(\u{2264}$n)!", ComplexityClass::OFactorial),
        ("3 * $n!", ComplexityClass::OFactorial),
        ("\u{2264}5 * $n!", ComplexityClass::OFactorial),
        ("min($n, 5) * $n!", ComplexityClass::OFactorial),
        ("$n! + $n^100", ComplexityClass::OFactorial),
        ("$n! * $n", ComplexityClass::Unknown),
        ("2^(5)", ComplexityClass::O1),
        ("5!", ComplexityClass::O1),
        ("1^$n", ComplexityClass::O1),
    ] {
        assert_eq!(parse(text).classify_as_time(), class, "{text}");
    }
    assert_eq!(
        parse("C(?, 2)").classify_as_time(),
        ComplexityClass::OCombinatorial(2)
    );
    assert_eq!(
        parse("C(min(2^$n, 5), 2)").classify_as_time(),
        ComplexityClass::OCombinatorial(2)
    );
}

fn check(lo: &str, hi: &str) -> Result<Resolution, InvalidResolution> {
    Resolution::checked(
        parse(lo),
        Some(parse(hi)),
        vec![ReasonCode::OpaquePredicate],
    )
}

#[test]
fn resolution_bounds_may_be_exponential_or_factorial() {
    for (lo, hi) in [
        ("min(2^$n, 3)", "2^$n"),
        ("min($n!, 3)", "$n!"),
        ("2^min($n, 3)", "2^$n"),
        ("min($n, 3)!", "$n!"),
        ("1", "2^$n"),
    ] {
        assert!(check(lo, hi).is_ok(), "{lo} .. {hi}");
    }
    for (lo, hi) in [("2^$n", "3^$n"), ("3^$n", "2^$n"), ("2", "$n!")] {
        assert_eq!(
            check(lo, hi),
            Err(InvalidResolution::LowerAboveUpper),
            "{lo} .. {hi}"
        );
    }
    assert_eq!(
        check("0", "2^(\u{2264}$n)"),
        Err(InvalidResolution::NonMonotoneBound)
    );
}

fn tree() -> BoxedStrategy<Symbolic> {
    prop_oneof![
        (0u64..4).prop_map(constant),
        Just(param("n")),
        Just(Symbolic::Unknown),
    ]
    .prop_recursive(3, 16, 3, |inner| {
        prop_oneof![
            (1u64..4, inner.clone()).prop_map(|(base, e)| exponential(base, e)),
            inner.clone().prop_map(filtered),
            (inner.clone(), 0u64..3).prop_map(|(n, k)| power(n, k)),
            (inner.clone(), inner.clone())
                .prop_map(|(a, b)| Symbolic::Min(Box::new(a), Box::new(b))),
            prop::collection::vec(inner.clone(), 2..4).prop_map(Symbolic::Sum),
            prop::collection::vec(inner, 2..4).prop_map(Symbolic::Product),
        ]
    })
    .prop_flat_map(|tree| {
        prop_oneof![
            4 => Just(tree.clone()),
            1 => Just(factorial(Symbolic::Min(Box::new(tree.clone()), Box::new(constant(4))))),
        ]
    })
    .boxed()
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(512))]

    #[test]
    fn a_printed_exponential_tree_keeps_its_value(tree in tree(), n in 0u64..4) {
        let text = tree.to_string();
        let parsed = Symbolic::from_str(&text);
        prop_assert!(parsed.is_ok(), "{}: {:?}", text, parsed);
        let parsed = parsed.unwrap();
        prop_assert_eq!(parsed.evaluate(&sizes(n)), tree.evaluate(&sizes(n)), "{}", text);
        prop_assert_eq!(
            parsed.upper_bound_with(&sizes(n)),
            tree.upper_bound_with(&sizes(n)),
            "{}",
            text
        );
    }
}
