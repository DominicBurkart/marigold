use std::str::FromStr;

use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName, Symbolic};
use num_bigint::BigUint;
use proptest::prelude::*;

fn size_name(name: &str) -> SizeName {
    SizeName::new(name).unwrap_or_else(|e| panic!("{e}"))
}

fn param(name: &str) -> Symbolic {
    Symbolic::Param(size_name(name))
}

fn constant(value: u64) -> Symbolic {
    Symbolic::Constant(BigUint::from(value))
}

fn bind(pairs: &[(&str, u64)]) -> SizeBindings {
    pairs
        .iter()
        .map(|(name, value)| (size_name(name), BigUint::from(*value)))
        .collect()
}

fn big(value: u64) -> Option<BigUint> {
    Some(BigUint::from(value))
}

fn permutations(n: Symbolic, k: u64) -> Symbolic {
    Symbolic::Permutations { n: Box::new(n), k }
}

fn combinations(n: Symbolic, k: u64) -> Symbolic {
    Symbolic::Combinations { n: Box::new(n), k }
}

fn power(n: Symbolic, k: u64) -> Symbolic {
    Symbolic::PermutationsWithReplacement { n: Box::new(n), k }
}

fn min(a: Symbolic, b: Symbolic) -> Symbolic {
    Symbolic::Min(Box::new(a), Box::new(b))
}

fn filtered(inner: Symbolic) -> Symbolic {
    Symbolic::Filtered(Box::new(inner))
}

fn exponential(base: u64, exponent: Symbolic) -> Symbolic {
    Symbolic::Exponential {
        base: std::num::NonZeroU64::new(base).unwrap(),
        exponent: Box::new(exponent),
    }
}

fn factorial(operand: Symbolic) -> Symbolic {
    Symbolic::Factorial(Box::new(operand))
}

fn product(parts: &[Symbolic]) -> Symbolic {
    Symbolic::Product(parts.to_vec())
}

fn sum(parts: &[Symbolic]) -> Symbolic {
    Symbolic::Sum(parts.to_vec())
}

fn parse(text: &str) -> Symbolic {
    Symbolic::from_str(text).unwrap_or_else(|e| panic!("{text}: {e}"))
}

fn prints_and_parses_back(tree: &Symbolic, text: &str) {
    assert_eq!(tree.to_string(), text);
    assert_eq!(&parse(text), tree, "{text}");
}

#[test]
fn a_product_of_constants_evaluates_and_bounds_to_their_product() {
    let empty = SizeBindings::new();
    let tree = product(&[constant(3), constant(5), constant(7)]);
    assert_eq!(tree.evaluate(&empty), big(105));
    assert_eq!(tree.try_evaluate(), big(105));
    assert_eq!(tree.upper_bound_with(&empty), big(105));
    assert_eq!(tree.upper_bound(), big(105));
    assert_eq!(product(&[constant(3), constant(0)]).try_evaluate(), big(0));
}

#[test]
fn a_product_of_bound_sizes_evaluates_and_bounds_under_the_bindings() {
    let tree = product(&[param("n"), param("m"), constant(2)]);
    let bindings = bind(&[("n", 4), ("m", 6)]);
    assert_eq!(tree.evaluate(&bindings), big(48));
    assert_eq!(tree.upper_bound_with(&bindings), big(48));
    let squared = product(&[param("n"), param("n")]);
    assert_eq!(squared.evaluate(&bindings), big(16));
    let mixed = product(&[combinations(param("n"), 2), power(param("m"), 2)]);
    assert_eq!(mixed.evaluate(&bindings), big(6 * 36));
    assert_eq!(mixed.upper_bound_with(&bindings), big(6 * 36));
}

#[test]
fn a_product_with_a_filtered_part_has_a_bound_but_no_exact_count() {
    let tree = product(&[filtered(param("n")), constant(3)]);
    let bindings = bind(&[("n", 4)]);
    assert_eq!(tree.evaluate(&bindings), None);
    assert_eq!(tree.upper_bound_with(&bindings), big(12));
    let constants = product(&[filtered(constant(5)), constant(3)]);
    assert_eq!(constants.try_evaluate(), None);
    assert_eq!(constants.upper_bound(), big(15));
}

#[test]
fn an_unbound_size_or_an_unknown_part_leaves_a_product_without_a_count_or_a_bound() {
    let bindings = bind(&[("n", 4)]);
    for tree in [
        product(&[param("n"), param("m")]),
        product(&[param("n"), Symbolic::Unknown]),
        product(&[constant(0), Symbolic::Unknown]),
        product(&[constant(0), param("m")]),
        product(&[product(&[param("m"), constant(2)]), constant(2)]),
    ] {
        assert_eq!(tree.evaluate(&bindings), None, "{tree}");
        assert_eq!(tree.upper_bound_with(&bindings), None, "{tree}");
    }
}

#[test]
fn a_product_past_the_size_cap_is_not_computed() {
    let half = power(constant(2), 524_288);
    assert_eq!(half.try_evaluate().map(|v| v.bits()), Some(524_289));
    let past = product(&[half.clone(), half.clone()]);
    assert_eq!(past.try_evaluate(), None);
    assert_eq!(past.upper_bound(), None);
    let nested = product(&[product(&[half.clone(), constant(1)]), half.clone()]);
    assert_eq!(nested.try_evaluate(), None);
    assert_eq!(nested.upper_bound(), None);
    let filtered_past = product(&[filtered(half.clone()), half.clone()]);
    assert_eq!(filtered_past.upper_bound(), None);

    let within = product(&[half.clone(), constant(2)]);
    assert_eq!(within.try_evaluate().map(|v| v.bits()), Some(524_290));
    assert_eq!(within.upper_bound().map(|v| v.bits()), Some(524_290));

    let at_the_cap = product(&[power(constant(2), 524_287), power(constant(2), 524_287)]);
    assert_eq!(at_the_cap.try_evaluate().map(|v| v.bits()), Some(1_048_575));
    let one_past = product(&[at_the_cap, constant(2)]);
    assert_eq!(one_past.try_evaluate(), None);

    let parsed = parse("2^524288 * 2^524288");
    assert_eq!(parsed, past);
    assert_eq!(parsed.try_evaluate(), None);
}

#[test]
fn a_zero_part_makes_a_computable_product_zero_whatever_the_other_parts_weigh() {
    let half = power(constant(2), 524_288);
    let tree = product(&[constant(0), half.clone(), half]);
    assert_eq!(tree.try_evaluate(), big(0));
    assert_eq!(tree.upper_bound(), big(0));
}

#[test]
fn parts_after_the_size_cap_still_decide_between_zero_and_nothing() {
    let half = power(constant(2), 524_288);
    let zero_last = product(&[half.clone(), half.clone(), constant(0)]);
    assert_eq!(zero_last.try_evaluate(), big(0));
    assert_eq!(zero_last.upper_bound(), big(0));
    for last in [param("m"), Symbolic::Unknown] {
        for tree in [
            product(&[half.clone(), half.clone(), last.clone()]),
            product(&[half.clone(), half.clone(), constant(0), last]),
        ] {
            assert_eq!(tree.try_evaluate(), None, "{tree}");
            assert_eq!(tree.upper_bound(), None, "{tree}");
        }
    }
}

#[test]
fn display_parenthesizes_a_sum_that_is_a_part_of_a_product() {
    prints_and_parses_back(
        &product(&[sum(&[param("a"), param("b")]), param("c")]),
        "($a + $b) * $c",
    );
    prints_and_parses_back(
        &product(&[param("c"), sum(&[param("a"), param("b")])]),
        "$c * ($a + $b)",
    );
}

#[test]
fn display_parenthesizes_a_product_that_is_a_part_of_a_product() {
    prints_and_parses_back(
        &product(&[product(&[param("a"), param("b")]), param("c")]),
        "($a * $b) * $c",
    );
    prints_and_parses_back(
        &product(&[param("a"), product(&[param("b"), param("c")])]),
        "$a * ($b * $c)",
    );
}

#[test]
fn display_parenthesizes_a_product_that_is_the_base_of_a_power() {
    prints_and_parses_back(&power(product(&[param("a"), param("b")]), 2), "($a * $b)^2");
    prints_and_parses_back(
        &power(power(product(&[param("a"), param("b")]), 2), 3),
        "($a * $b)^2^3",
    );
}

#[test]
fn display_parenthesizes_a_product_under_a_filter() {
    prints_and_parses_back(
        &filtered(product(&[param("a"), param("b")])),
        "\u{2264}($a * $b)",
    );
}

#[test]
fn display_parenthesizes_a_sum_that_is_the_base_of_a_power() {
    let squared = power(sum(&[param("a"), param("b")]), 2);
    prints_and_parses_back(&squared, "($a + $b)^2");
    assert_eq!(
        parse(&squared.to_string()).evaluate(&bind(&[("a", 2), ("b", 3)])),
        big(25)
    );
    prints_and_parses_back(
        &power(power(sum(&[param("a"), param("b")]), 2), 3),
        "($a + $b)^2^3",
    );
}

#[test]
fn display_parenthesizes_a_sum_under_a_filter() {
    prints_and_parses_back(
        &filtered(sum(&[param("a"), param("b")])),
        "\u{2264}($a + $b)",
    );
}

#[test]
fn a_capped_part_does_not_add_to_the_class_of_a_product() {
    for (text, class) in [
        ("min($n, 5) * $m", ComplexityClass::ON),
        ("min(5, $n) * $m", ComplexityClass::ON),
        ("\u{2264}min($n, 5) * $m", ComplexityClass::ON),
        ("min($n, 5) * min($m, 3)", ComplexityClass::O1),
        ("min($n, $m) * $k", ComplexityClass::OPolynomial(2)),
        ("(min($n, 5) + 3) * $m", ComplexityClass::ON),
    ] {
        assert_eq!(parse(text).classify_as_time(), class, "{text}");
    }
}

#[test]
fn display_prints_a_product_bare_everywhere_else() {
    prints_and_parses_back(&product(&[param("a"), param("b")]), "$a * $b");
    prints_and_parses_back(
        &product(&[param("a"), constant(5), Symbolic::Unknown]),
        "$a * 5 * ?",
    );
    prints_and_parses_back(
        &sum(&[product(&[param("a"), param("b")]), param("c")]),
        "$a * $b + $c",
    );
    prints_and_parses_back(
        &sum(&[param("c"), product(&[param("a"), param("b")])]),
        "$c + $a * $b",
    );
    prints_and_parses_back(
        &min(product(&[param("a"), param("b")]), constant(5)),
        "min($a * $b, 5)",
    );
    prints_and_parses_back(
        &min(constant(5), product(&[param("a"), param("b")])),
        "min(5, $a * $b)",
    );
    prints_and_parses_back(
        &combinations(product(&[param("a"), param("b")]), 2),
        "C($a * $b, 2)",
    );
    prints_and_parses_back(
        &permutations(product(&[param("a"), param("b")]), 3),
        "P($a * $b, 3)",
    );
    prints_and_parses_back(
        &product(&[
            min(param("a"), constant(2)),
            combinations(param("b"), 2),
            permutations(param("c"), 2),
        ]),
        "min($a, 2) * C($b, 2) * P($c, 2)",
    );
}

#[test]
fn a_product_binds_tighter_than_a_sum_and_looser_than_a_power_or_a_filter() {
    let expected = sum(&[
        product(&[filtered(param("a")), power(param("b"), 2)]),
        param("c"),
    ]);
    prints_and_parses_back(&expected, "\u{2264}$a * $b^2 + $c");
    prints_and_parses_back(
        &product(&[power(param("a"), 2), power(param("b"), 3)]),
        "$a^2 * $b^3",
    );
    prints_and_parses_back(
        &product(&[filtered(param("a")), filtered(param("b"))]),
        "\u{2264}$a * \u{2264}$b",
    );
    prints_and_parses_back(
        &sum(&[
            constant(1),
            product(&[constant(2), constant(3)]),
            constant(4),
        ]),
        "1 + 2 * 3 + 4",
    );
    assert_eq!(parse("1 + 2 * 3 + 4").try_evaluate(), big(11));
    assert_eq!(parse("(1 + 2) * (3 + 4)").try_evaluate(), big(21));
    assert_eq!(parse("2 * 3^2").try_evaluate(), big(18));
    assert_eq!(parse("(2 * 3)^2").try_evaluate(), big(36));
}

#[test]
fn a_product_with_one_part_or_none_prints_like_a_sum_with_one_part_or_none() {
    assert_eq!(
        product(&[param("a")]).to_string(),
        sum(&[param("a")]).to_string()
    );
    assert_eq!(product(&[param("a")]).to_string(), "$a");
    assert_eq!(product(&[]).to_string(), sum(&[]).to_string());
    assert_eq!(product(&[]).to_string(), "");
    assert_eq!(product(&[]).try_evaluate(), big(1));
    assert_eq!(product(&[]).upper_bound(), big(1));
    assert_eq!(product(&[constant(7)]).try_evaluate(), big(7));
    assert!(!product(&[]).contains_unknown());
}

#[test]
fn parentheses_that_are_not_needed_parse_to_what_they_hold() {
    assert_eq!(parse("($n)"), param("n"));
    assert_eq!(parse("((5))"), constant(5));
    assert_eq!(parse("(?)"), Symbolic::Unknown);
    assert_eq!(parse("(($a * $b))"), product(&[param("a"), param("b")]));
    assert_eq!(parse("($a + $b)"), sum(&[param("a"), param("b")]));
    assert_eq!(parse("($a) * ($b)"), product(&[param("a"), param("b")]));
    assert_eq!(parse("($a)^2"), power(param("a"), 2));
    assert_eq!(parse("\u{2264}($a)"), filtered(param("a")));
    assert_eq!(parse("min(($a), (2))"), min(param("a"), constant(2)));
    assert_eq!(parse("(P($a, 2))"), permutations(param("a"), 2));
    assert_eq!(
        parse("($a * $b) + $c"),
        sum(&[product(&[param("a"), param("b")]), param("c")])
    );
    assert_eq!(parse("$a*$b"), product(&[param("a"), param("b")]));
}

#[test]
fn malformed_products_and_parentheses_do_not_parse() {
    for text in [
        "*",
        "$a *",
        "* $a",
        "$a * * $b",
        "()",
        "(",
        ")",
        "($a",
        "$a)",
        "($a, 2)",
        "$a ($b)",
        "($a)($b)",
        "2($a)",
        "$a * ",
        "(+)",
        "($a +)",
        "$a ** $b",
    ] {
        assert!(Symbolic::from_str(text).is_err(), "{text:?} parsed");
    }
}

#[test]
fn a_long_flat_product_is_one_level_deep_and_parses() {
    let parts = 20_000;
    let text = format!("1{}", " * (1 + 1)".repeat(parts));
    let parsed = parse(&text);
    assert!(matches!(&parsed, Symbolic::Product(found) if found.len() == parts + 1));
    assert_eq!(parsed.to_string(), text);
    assert_eq!(
        parsed.try_evaluate().map(|v| v.bits()),
        Some(parts as u64 + 1)
    );
}

#[test]
fn contains_unknown_looks_inside_every_part() {
    assert!(product(&[param("n"), Symbolic::Unknown]).contains_unknown());
    assert!(product(&[param("n"), filtered(Symbolic::Unknown)]).contains_unknown());
    assert!(product(&[product(&[Symbolic::Unknown])]).contains_unknown());
    assert!(!product(&[param("n"), filtered(constant(2))]).contains_unknown());
}

#[test]
fn the_constructor_flattens_nested_products() {
    let built = Symbolic::product(vec![
        product(&[param("a"), product(&[param("b"), param("c")])]),
        param("d"),
    ]);
    assert_eq!(
        built,
        product(&[param("a"), param("b"), param("c"), param("d")])
    );
    assert_eq!(built.to_string(), "$a * $b * $c * $d");
    let sum_kept = Symbolic::product(vec![sum(&[param("a"), param("b")]), param("c")]);
    assert_eq!(
        sum_kept,
        product(&[sum(&[param("a"), param("b")]), param("c")])
    );
}

#[test]
fn the_constructor_drops_parts_equal_to_one() {
    assert_eq!(
        Symbolic::product(vec![constant(1), param("a"), constant(1), param("b")]),
        product(&[param("a"), param("b")])
    );
    assert_eq!(
        Symbolic::product(vec![
            param("a"),
            product(&[constant(1), param("b"), constant(1)])
        ]),
        product(&[param("a"), param("b")])
    );
    assert_eq!(
        Symbolic::product(vec![constant(0), param("a"), constant(2)]),
        product(&[constant(0), param("a"), constant(2)])
    );
    assert_eq!(
        Symbolic::product(vec![power(constant(1), 2), param("a")]),
        product(&[power(constant(1), 2), param("a")])
    );
}

#[test]
fn the_constructor_returns_the_only_part_left() {
    assert_eq!(Symbolic::product(vec![param("a")]), param("a"));
    assert_eq!(
        Symbolic::product(vec![constant(1), param("a"), constant(1)]),
        param("a")
    );
    assert_eq!(
        Symbolic::product(vec![product(&[product(&[param("a")])]), product(&[])]),
        param("a")
    );
    assert_eq!(
        Symbolic::product(vec![sum(&[param("a"), param("b")])]),
        sum(&[param("a"), param("b")])
    );
}

#[test]
fn the_constructor_returns_one_for_no_parts() {
    assert_eq!(Symbolic::product(vec![]), constant(1));
    assert_eq!(
        Symbolic::product(vec![constant(1), constant(1)]),
        constant(1)
    );
    assert_eq!(
        Symbolic::product(vec![product(&[]), product(&[constant(1)])]),
        constant(1)
    );
}

fn leaf() -> BoxedStrategy<Symbolic> {
    prop_oneof![
        4 => (0u64..12).prop_map(constant),
        2 => Just(param("n")),
        2 => Just(param("m")),
        1 => Just(param("unbound")),
        1 => Just(Symbolic::Unknown),
    ]
    .boxed()
}

fn any_tree() -> BoxedStrategy<Symbolic> {
    leaf()
        .prop_recursive(4, 24, 3, |inner| {
            prop_oneof![
                1 => inner.clone().prop_map(filtered),
                1 => (inner.clone(), 0u64..3).prop_map(|(n, k)| permutations(n, k)),
                1 => (inner.clone(), 0u64..3).prop_map(|(n, k)| power(n, k)),
                1 => (inner.clone(), 0u64..3).prop_map(|(n, k)| combinations(n, k)),
                1 => (1u64..4, inner.clone()).prop_map(|(base, e)| exponential(base, e)),
                1 => inner.clone().prop_map(|n| factorial(min(constant(4), n))),
                1 => (inner.clone(), inner.clone()).prop_map(|(a, b)| min(a, b)),
                1 => prop::collection::vec(inner.clone(), 0..4).prop_map(Symbolic::Sum),
                3 => prop::collection::vec(inner, 0..4).prop_map(Symbolic::Product),
            ]
        })
        .boxed()
}

fn guard(tree: Symbolic) -> Symbolic {
    min(tree, constant(7))
}

fn printable_tree() -> BoxedStrategy<Symbolic> {
    leaf()
        .prop_recursive(4, 24, 3, |inner| {
            prop_oneof![
                1 => inner.clone().prop_map(filtered),
                1 => (inner.clone(), 0u64..3).prop_map(|(n, k)| permutations(n, k)),
                1 => (inner.clone(), 0u64..3).prop_map(|(n, k)| match n {
                    Symbolic::Filtered(_) => power(guard(n), k),
                    other => power(other, k),
                }),
                1 => (inner.clone(), 0u64..3).prop_map(|(n, k)| combinations(n, k)),
                1 => (1u64..4, inner.clone()).prop_map(|(base, e)| exponential(base, e)),
                1 => inner.clone().prop_map(|n| factorial(min(constant(4), n))),
                1 => (inner.clone(), inner.clone()).prop_map(|(a, b)| min(a, b)),
                1 => prop::collection::vec(inner.clone(), 2..4).prop_map(|parts| {
                    Symbolic::Sum(
                        parts
                            .into_iter()
                            .map(|part| match part {
                                Symbolic::Sum(_) => guard(part),
                                other => other,
                            })
                            .collect(),
                    )
                }),
                4 => prop::collection::vec(inner, 2..4).prop_map(Symbolic::Product),
            ]
        })
        .boxed()
}

fn unguarded_tree() -> BoxedStrategy<Symbolic> {
    leaf()
        .prop_recursive(4, 24, 3, |inner| {
            prop_oneof![
                2 => inner.clone().prop_map(filtered),
                1 => (inner.clone(), 0u64..3).prop_map(|(n, k)| permutations(n, k)),
                3 => (inner.clone(), 0u64..3).prop_map(|(n, k)| power(n, k)),
                1 => (inner.clone(), 0u64..3).prop_map(|(n, k)| combinations(n, k)),
                2 => (1u64..4, inner.clone()).prop_map(|(base, e)| exponential(base, e)),
                1 => inner.clone().prop_map(|n| factorial(min(constant(4), n))),
                1 => (inner.clone(), inner.clone()).prop_map(|(a, b)| min(a, b)),
                3 => prop::collection::vec(inner.clone(), 2..4).prop_map(Symbolic::Sum),
                2 => prop::collection::vec(inner, 2..4).prop_map(Symbolic::Product),
            ]
        })
        .boxed()
}

fn contains_product(tree: &Symbolic) -> bool {
    match tree {
        Symbolic::Product(_) => true,
        Symbolic::Constant(_) | Symbolic::Param(_) | Symbolic::Unknown => false,
        Symbolic::Filtered(n)
        | Symbolic::Permutations { n, .. }
        | Symbolic::PermutationsWithReplacement { n, .. }
        | Symbolic::Combinations { n, .. }
        | Symbolic::Exponential { exponent: n, .. }
        | Symbolic::Factorial(n) => contains_product(n),
        Symbolic::Min(a, b) => contains_product(a) || contains_product(b),
        Symbolic::Sum(parts) => parts.iter().any(contains_product),
        _ => panic!("a new Symbolic variant needs a rule in contains_product"),
    }
}

fn bindings() -> SizeBindings {
    bind(&[("n", 3), ("m", 5)])
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(512))]

    #[test]
    fn a_product_evaluates_to_the_product_of_its_parts(
        parts in prop::collection::vec(any_tree(), 0..5)
    ) {
        let bindings = bindings();
        let expected = parts
            .iter()
            .map(|part| part.evaluate(&bindings))
            .try_fold(BigUint::from(1u32), |total, value| value.map(|v| total * v));
        prop_assert_eq!(Symbolic::Product(parts.clone()).evaluate(&bindings), expected);
        let bound = parts
            .iter()
            .map(|part| part.upper_bound_with(&bindings))
            .try_fold(BigUint::from(1u32), |total, value| value.map(|v| total * v));
        prop_assert_eq!(Symbolic::Product(parts).upper_bound_with(&bindings), bound);
    }

    #[test]
    fn the_constructor_keeps_the_value_and_leaves_no_nested_product(
        parts in prop::collection::vec(any_tree(), 0..5)
    ) {
        let bindings = bindings();
        let raw = Symbolic::Product(parts.clone());
        let built = Symbolic::product(parts);
        prop_assert_eq!(built.evaluate(&bindings), raw.evaluate(&bindings));
        prop_assert_eq!(built.upper_bound_with(&bindings), raw.upper_bound_with(&bindings));
        prop_assert_eq!(built.contains_unknown(), raw.contains_unknown());
        if let Symbolic::Product(flat) = &built {
            prop_assert!(flat.len() >= 2);
            for part in flat {
                prop_assert!(!matches!(part, Symbolic::Product(_)));
                prop_assert!(*part != constant(1));
            }
        }
    }

    #[test]
    fn contains_unknown_holds_exactly_when_it_holds_for_a_part(
        parts in prop::collection::vec(any_tree(), 0..5)
    ) {
        let expected = parts.iter().any(Symbolic::contains_unknown);
        prop_assert_eq!(Symbolic::Product(parts).contains_unknown(), expected);
    }

    #[test]
    fn a_printed_tree_with_products_parses_back_to_itself(tree in printable_tree()) {
        let text = tree.to_string();
        let parsed = Symbolic::from_str(&text);
        prop_assert_eq!(parsed.as_ref(), Ok(&tree), "{}", text);
        prop_assert_eq!(parsed.unwrap().to_string(), text);
    }

    #[test]
    fn a_printed_tree_keeps_its_value(
        tree in unguarded_tree(),
        n in 0u64..6,
        m in 0u64..6,
    ) {
        let bindings = bind(&[("n", n), ("m", m)]);
        let text = tree.to_string();
        let parsed = Symbolic::from_str(&text);
        prop_assert!(parsed.is_ok(), "{}: {:?}", text, parsed);
        let parsed = parsed.unwrap();
        prop_assert_eq!(parsed.evaluate(&bindings), tree.evaluate(&bindings), "{}", text);
        prop_assert_eq!(
            parsed.upper_bound_with(&bindings),
            tree.upper_bound_with(&bindings),
            "{}",
            text
        );
    }

    #[test]
    fn a_printed_product_parses_back_to_itself(
        parts in prop::collection::vec(printable_tree(), 2..4)
    ) {
        let tree = Symbolic::Product(parts);
        prop_assert!(contains_product(&tree));
        let text = tree.to_string();
        prop_assert_eq!(Symbolic::from_str(&text), Ok(tree), "{}", text);
    }
}
