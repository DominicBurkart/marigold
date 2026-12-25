#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{analyze, assert_committed, cases, instance, read_values, value_rows, Generator};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::first_true::{run, run_in, First, INSTANCE_DIR, SOURCE};

const ROWS: usize = 20_000;
const QUIET_ROWS: usize = 15_000;
const THRESHOLD: i64 = 990;

fn generated_values() -> Vec<i64> {
    let mut generator = Generator::new(4);
    (0..ROWS)
        .map(|row| generator.between(0, if row < QUIET_ROWS { THRESHOLD } else { 999 }))
        .collect()
}

fn first_by_position(values: &[i64]) -> First {
    match values.iter().position(|value| *value > THRESHOLD) {
        Some(position) => First {
            found: true,
            value: values[position],
        },
        None => First {
            found: false,
            value: 0,
        },
    }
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
fn finds_the_first_large_reading_of_the_instance() {
    let values = read_values(Path::new(INSTANCE_DIR), "readings.csv");
    let expected = first_by_position(&values);
    assert!(expected.found);
    let matches: Vec<i64> = values.iter().copied().filter(|v| *v > THRESHOLD).collect();
    assert!(matches.len() > 1);
    assert_ne!(matches[0], matches[matches.len() - 1]);
    assert_eq!(block_on(run()), [expected]);
}

#[test]
fn first_match_of_the_instance_is_past_the_quiet_rows() {
    let values = read_values(Path::new(INSTANCE_DIR), "readings.csv");
    let first = values.iter().position(|value| *value > THRESHOLD).unwrap();
    assert!(first >= QUIET_ROWS);
}

#[test]
fn finds_nothing_in_an_empty_file() {
    let dir = instance(&[("readings.csv", value_rows(&[]))]);
    assert_eq!(
        block_on(run_in(dir.path())),
        [First {
            found: false,
            value: 0,
        }]
    );
}

#[test]
fn pushes_at_least_ten_thousand_readings() {
    assert!(read_values(Path::new(INSTANCE_DIR), "readings.csv").len() >= 10_000);
}

#[test]
fn scans_all_n_readings_whatever_the_position_of_the_match_gap_issue_429() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "filter(...): 0 to $n",
            "fold(...): 1"
        ]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.space, "O(1)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_a_position_search_on_random_files(
        values in proptest::collection::vec(985i64..=995, 0..=12),
    ) {
        let dir = instance(&[("readings.csv", value_rows(&values))]);
        prop_assert_eq!(block_on(run_in(dir.path())), [first_by_position(&values)]);
    }
}
