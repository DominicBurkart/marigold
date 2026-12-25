#![cfg(feature = "io")]

mod common;

use std::collections::BTreeMap;
use std::path::Path;

use common::{
    analyze, assert_committed, cases, instance, letters, read_readings, reading_rows, Generator,
};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::iter_index::{run, run_in, INSTANCE_DIR, SOURCE};

const ROWS: usize = 20_000;
const TARGET: i64 = 7;

fn generated_values() -> Vec<i64> {
    let mut generator = Generator::new(2);
    let mut values: Vec<i64> = (0..ROWS).map(|_| generator.between(0, 15)).collect();
    values[0] = TARGET;
    values[ROWS - 1] = TARGET;
    values
}

fn positions_by_value_table(values: &[i64], wanted: i64) -> Vec<u32> {
    let mut positions: BTreeMap<i64, Vec<u32>> = BTreeMap::new();
    for (position, value) in values.iter().enumerate() {
        positions.entry(*value).or_default().push(position as u32);
    }
    positions.remove(&wanted).unwrap_or_default()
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
fn emits_the_positions_of_the_target_in_the_instance() {
    let values = read_readings(Path::new(INSTANCE_DIR), "readings.csv");
    let expected = positions_by_value_table(&values, TARGET);
    assert!(expected.len() > 1000);
    assert_eq!(expected[0], 0);
    assert_eq!(expected[expected.len() - 1], ROWS as u32 - 1);
    assert_eq!(block_on(run()), expected);
}

#[test]
fn example_quoted_from_the_python_documentation() {
    let values: Vec<i64> = letters("AABCADEAF")
        .iter()
        .map(|letter| letter + TARGET)
        .collect();
    let dir = instance(&[("readings.csv", reading_rows(&values))]);
    assert_eq!(block_on(run_in(dir.path())), [0, 1, 4, 7]);
}

#[test]
fn emits_nothing_for_an_empty_file() {
    let dir = instance(&[("readings.csv", reading_rows(&[]))]);
    assert_eq!(block_on(run_in(dir.path())), [0u32; 0]);
}

#[test]
fn pushes_at_least_ten_thousand_readings() {
    assert!(read_readings(Path::new(INSTANCE_DIR), "readings.csv").len() >= 10_000);
}

#[test]
fn analyzer_reports_linear_time_and_at_most_n_positions() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "filter(...): 0 to $n",
            "map(...): 0 to $n"
        ]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.space, "O(1)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_the_value_table_on_random_files(
        values in proptest::collection::vec(5i64..=9, 0..=40),
    ) {
        let dir = instance(&[("readings.csv", reading_rows(&values))]);
        prop_assert_eq!(
            block_on(run_in(dir.path())),
            positions_by_value_table(&values, TARGET)
        );
    }
}
