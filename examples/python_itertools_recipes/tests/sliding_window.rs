#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{
    analyze, assert_committed, cases, choose, instance, letters, read_readings, reading_rows,
    Generator,
};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::sliding_window::{run, run_in, INSTANCE_DIR, SOURCE};

const ROWS: usize = 50;
const WIDTH: usize = 3;

fn generated_values() -> Vec<i64> {
    let mut generator = Generator::new(8);
    (0..ROWS).map(|_| generator.between(-1000, 1000)).collect()
}

fn windows_by_slicing(values: &[i64]) -> Vec<[i64; WIDTH]> {
    values
        .windows(WIDTH)
        .map(|window| window.try_into().unwrap())
        .collect()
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
fn emits_every_window_of_three_readings_of_the_instance() {
    let values = read_readings(Path::new(INSTANCE_DIR), "readings.csv");
    let expected = windows_by_slicing(&values);
    assert_eq!(expected.len(), ROWS - WIDTH + 1);
    assert_eq!(block_on(run()), expected);
}

#[test]
fn example_quoted_from_the_python_documentation() {
    let dir = instance(&[("readings.csv", reading_rows(&letters("ABCDEFG")))]);
    let expected: Vec<[i64; WIDTH]> = ["ABC", "BCD", "CDE", "DEF", "EFG"]
        .iter()
        .map(|window| letters(window).try_into().unwrap())
        .collect();
    assert_eq!(block_on(run_in(dir.path())), expected);
}

#[test]
fn emits_nothing_for_an_empty_file() {
    let dir = instance(&[("readings.csv", reading_rows(&[]))]);
    assert_eq!(block_on(run_in(dir.path())), [[0i64; WIDTH]; 0]);
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let rows = read_readings(Path::new(INSTANCE_DIR), "readings.csv").len();
    assert_eq!(choose(rows as u64, WIDTH as u64), 19_600);
}

#[test]
fn checks_every_triple_to_find_the_consecutive_ones_gap_issue_502() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "combinations(3): C($n, 3)",
            "filter(...): 0 to C($n, 3)",
            "map(...): 0 to C($n, 3)"
        ]
    );
    assert_eq!(report.time, "O(C(n,3))");
    assert_eq!(report.exact_time, "O(3C(n,3) + n)");
    assert_eq!(report.space, "O(n)");
    assert_eq!(report.exact_space, "O(n)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_slice_windows_on_random_files(
        values in proptest::collection::vec(-9i64..=9, 0..=12),
    ) {
        let dir = instance(&[("readings.csv", reading_rows(&values))]);
        prop_assert_eq!(block_on(run_in(dir.path())), windows_by_slicing(&values));
    }
}
