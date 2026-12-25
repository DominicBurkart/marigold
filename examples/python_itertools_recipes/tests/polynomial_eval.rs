#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{analyze, assert_committed, cases, instance, read_values, value_rows, Generator};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::polynomial_eval::{horner, run, run_in, INSTANCE_DIR, SOURCE};

const ROWS: usize = 10_000;
const POINT: i64 = 5;
const MODULUS: i64 = 1_000_000_007;

fn generated_values() -> Vec<i64> {
    let mut generator = Generator::new(7);
    (0..ROWS).map(|_| generator.between(-1000, 1000)).collect()
}

fn power(base: i64, exponent: usize, modulus: i64) -> i64 {
    let mut result = 1i128;
    let mut square = i128::from(base.rem_euclid(modulus));
    let mut remaining = exponent;
    while remaining > 0 {
        if remaining & 1 == 1 {
            result = result * square % i128::from(modulus);
        }
        square = square * square % i128::from(modulus);
        remaining >>= 1;
    }
    result as i64
}

fn value_by_sum_of_powers(coefficients: &[i64], x: i64, modulus: i64) -> i64 {
    let degree = coefficients.len().saturating_sub(1);
    let total: i128 = coefficients
        .iter()
        .enumerate()
        .map(|(index, coefficient)| {
            i128::from(*coefficient) * i128::from(power(x, degree - index, modulus))
        })
        .sum();
    total.rem_euclid(i128::from(modulus)) as i64
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "coefficients.csv",
        &value_rows(&generated_values()),
    );
}

#[test]
fn evaluates_the_polynomial_of_the_instance() {
    let coefficients = read_values(Path::new(INSTANCE_DIR), "coefficients.csv");
    let expected = value_by_sum_of_powers(&coefficients, POINT, MODULUS);
    assert_ne!(expected, 0);
    assert_eq!(block_on(run()), [expected]);
}

#[test]
fn example_quoted_from_the_python_documentation() {
    let dir = instance(&[("coefficients.csv", value_rows(&[1, -4, -17, 60]))]);
    assert_eq!(block_on(run_in(dir.path())), [0]);
}

#[test]
fn polynomial_without_coefficients_is_zero() {
    let dir = instance(&[("coefficients.csv", value_rows(&[]))]);
    assert_eq!(block_on(run_in(dir.path())), [0]);
}

#[test]
#[should_panic(expected = "InvalidDigit")]
fn panics_on_a_row_that_is_not_an_integer() {
    let dir = instance(&[("coefficients.csv", "value\n1\nx\n".to_string())]);
    block_on(run_in(dir.path()));
}

#[test]
fn pushes_at_least_ten_thousand_coefficients() {
    assert!(read_values(Path::new(INSTANCE_DIR), "coefficients.csv").len() >= 10_000);
}

#[test]
fn analyzer_reports_linear_time_and_constant_space() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.space, "O(1)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_the_sum_of_powers_on_random_files(
        coefficients in proptest::collection::vec(-1000i64..=1000, 0..=40),
    ) {
        let dir = instance(&[("coefficients.csv", value_rows(&coefficients))]);
        prop_assert_eq!(
            block_on(run_in(dir.path())),
            [value_by_sum_of_powers(&coefficients, POINT, MODULUS)]
        );
    }
}

proptest! {
    #![proptest_config(cases(256))]

    #[test]
    fn step_function_matches_the_sum_of_powers_at_random_points(
        coefficients in proptest::collection::vec(-1000i64..=1000, 0..=40),
        x in -1000i64..=1000,
        modulus in 2i64..=1_000_000_007,
    ) {
        let folded = coefficients
            .iter()
            .fold(0, |total, coefficient| horner(total, *coefficient, x, modulus));
        prop_assert_eq!(folded, value_by_sum_of_powers(&coefficients, x, modulus));
    }
}
