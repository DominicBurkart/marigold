#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{analyze, assert_committed, cases, instance, read_values, value_rows, Generator};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::quantify::{run, run_in, INSTANCE_DIR, SOURCE};

const ROWS: usize = 20_000;

fn generated_values() -> Vec<i64> {
    let mut generator = Generator::new(1);
    (0..ROWS).map(|_| generator.between(-1000, 1000)).collect()
}

fn positives_by_sorting(values: &[i64]) -> u64 {
    let mut sorted = values.to_vec();
    sorted.sort_unstable();
    (sorted.len() - sorted.partition_point(|value| *value <= 0)) as u64
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "readings.csv",
        &value_rows(&generated_values()),
    );
}

#[test]
fn counts_the_positive_readings_of_the_instance() {
    let values = read_values(Path::new(INSTANCE_DIR), "readings.csv");
    let expected = positives_by_sorting(&values);
    assert!(expected > 0 && expected < values.len() as u64);
    assert_eq!(block_on(run()), [expected]);
}

#[test]
fn counts_nothing_in_an_empty_file() {
    let dir = instance(&[("readings.csv", value_rows(&[]))]);
    assert_eq!(block_on(run_in(dir.path())), [0]);
}

#[test]
fn pushes_at_least_ten_thousand_readings() {
    assert!(read_values(Path::new(INSTANCE_DIR), "readings.csv").len() >= 10_000);
}

#[test]
fn analyzer_reports_linear_time_and_constant_space() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "map(...): $n",
            "fold(...): 1"
        ]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.space, "O(1)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_sorting_on_random_files(
        values in proptest::collection::vec(-5i64..=5, 0..=40),
    ) {
        let dir = instance(&[("readings.csv", value_rows(&values))]);
        prop_assert_eq!(block_on(run_in(dir.path())), [positives_by_sorting(&values)]);
    }
}
