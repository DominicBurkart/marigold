#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{
    analyze, assert_committed, cases, instance, letters, read_values, value_rows, Generator,
};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::tail::{run, run_in, Tail, INSTANCE_DIR, SOURCE};

const ROWS: usize = 20_000;
const K: usize = 3;

fn generated_values() -> Vec<i64> {
    let mut generator = Generator::new(3);
    (0..ROWS).map(|_| generator.between(-1000, 1000)).collect()
}

fn tail_by_slicing(values: &[i64]) -> Tail {
    let kept = &values[values.len().saturating_sub(K)..];
    let mut padded = vec![0; K - kept.len()];
    padded.extend_from_slice(kept);
    Tail {
        length: kept.len() as u32,
        third_last: padded[0],
        second_last: padded[1],
        last: padded[2],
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
fn keeps_the_last_three_readings_of_the_instance() {
    let values = read_values(Path::new(INSTANCE_DIR), "readings.csv");
    let expected = tail_by_slicing(&values);
    assert_eq!(expected.length, 3);
    assert_ne!(expected.third_last, expected.second_last);
    assert_ne!(expected.second_last, expected.last);
    assert_ne!(expected.third_last, expected.last);
    assert_eq!(block_on(run()), [expected]);
}

#[test]
fn example_quoted_from_the_python_documentation() {
    let dir = instance(&[("readings.csv", value_rows(&letters("ABCDEFG")))]);
    let found = block_on(run_in(dir.path()));
    assert_eq!(found.len(), 1);
    assert_eq!(found[0].length, 3);
    assert_eq!(
        [found[0].third_last, found[0].second_last, found[0].last],
        letters("EFG")[..]
    );
}

#[test]
fn keeps_nothing_of_an_empty_file() {
    let dir = instance(&[("readings.csv", value_rows(&[]))]);
    assert_eq!(
        block_on(run_in(dir.path())),
        [Tail {
            length: 0,
            third_last: 0,
            second_last: 0,
            last: 0,
        }]
    );
}

#[test]
fn pushes_at_least_ten_thousand_readings() {
    assert!(read_values(Path::new(INSTANCE_DIR), "readings.csv").len() >= 10_000);
}

#[test]
fn analyzer_reports_linear_time_and_one_item() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
}

#[test]
fn space_for_k_kept_readings_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE, 1);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_slicing_on_random_files(
        values in proptest::collection::vec(-9i64..=9, 0..=8),
    ) {
        let dir = instance(&[("readings.csv", value_rows(&values))]);
        prop_assert_eq!(block_on(run_in(dir.path())), [tail_by_slicing(&values)]);
    }
}
