#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{
    analyze, assert_committed, cases, instance, letters, read_readings, reading_rows, Generator,
};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::unique_justseen::{run, run_in, INSTANCE_DIR, SOURCE};

const ROWS: usize = 120;

fn generated_values() -> Vec<i64> {
    let mut generator = Generator::new(9);
    (0..ROWS).map(|_| generator.between(0, 3)).collect()
}

fn run_starts_by_dedup(values: &[i64]) -> Vec<i64> {
    let mut starts = values.to_vec();
    starts.dedup();
    starts
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "readings.csv",
        &reading_rows(&generated_values()),
    );
}

#[test]
fn emits_the_first_reading_of_each_run_of_the_instance() {
    let values = read_readings(Path::new(INSTANCE_DIR), "readings.csv");
    let expected = run_starts_by_dedup(&values);
    assert!(expected.len() > 10 && expected.len() < values.len());
    assert_eq!(block_on(run()), expected);
}

#[test]
fn example_quoted_from_the_python_documentation() {
    let dir = instance(&[("readings.csv", reading_rows(&letters("AAAABBBCCDAABBB")))]);
    assert_eq!(block_on(run_in(dir.path())), letters("ABCDAB"));
}

#[test]
fn emits_nothing_for_an_empty_file() {
    let dir = instance(&[("readings.csv", reading_rows(&[]))]);
    assert_eq!(block_on(run_in(dir.path())), [0i64; 0]);
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let rows = read_readings(Path::new(INSTANCE_DIR), "readings.csv").len();
    assert_eq!(rows * rows, 14_400);
}

#[test]
fn checks_every_ordered_pair_to_find_the_adjacent_ones_gap_issue_502() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "permutations_with_replacement(2): $n^2",
            "filter(...): 0 to $n^2",
            "map(...): 0 to $n^2"
        ]
    );
    assert_eq!(report.time, "O(n^2)");
    assert_eq!(report.exact_time, "O(3n^2 + n)");
    assert_eq!(report.space, "O(n)");
    assert_eq!(report.exact_space, "O(n)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_dedup_on_random_files(
        values in proptest::collection::vec(0i64..=2, 0..=14),
    ) {
        let dir = instance(&[("readings.csv", reading_rows(&values))]);
        prop_assert_eq!(block_on(run_in(dir.path())), run_starts_by_dedup(&values));
    }
}
