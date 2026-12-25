#![cfg(feature = "io")]

mod common;

use std::collections::BTreeSet;
use std::path::Path;

use common::{
    analyze, assert_committed, cases, instance, letters, read_values, value_rows, Generator,
};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::unique_everseen::{run, run_in, Seen, INSTANCE_DIR, SOURCE};

const ROWS: usize = 20_000;

fn generated_values() -> Vec<i64> {
    let mut generator = Generator::new(11);
    (0..ROWS).map(|_| 3 * generator.between(0, 20)).collect()
}

fn first_occurrences(values: &[i64]) -> Vec<i64> {
    let mut seen = BTreeSet::new();
    values
        .iter()
        .copied()
        .filter(|value| seen.insert(*value))
        .collect()
}

fn summary_of(unique: &[i64]) -> Seen {
    Seen {
        keys: unique.iter().map(|key| 1u64 << key).sum(),
        distinct: unique.len() as u32,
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
fn returns_the_set_of_keys_of_the_instance() {
    let values = read_values(Path::new(INSTANCE_DIR), "readings.csv");
    let unique = first_occurrences(&values);
    assert_eq!(unique.len(), 21);
    assert_eq!(block_on(run()), [summary_of(&unique)]);
}

#[test]
fn example_quoted_from_the_python_documentation_as_a_set() {
    let unique = first_occurrences(&letters("AAAABBBCCDAABBB"));
    assert_eq!(unique, letters("ABCD"));
    let dir = instance(&[("readings.csv", value_rows(&letters("AAAABBBCCDAABBB")))]);
    assert_eq!(block_on(run_in(dir.path())), [summary_of(&unique)]);
}

#[test]
fn sees_nothing_in_an_empty_file() {
    let dir = instance(&[("readings.csv", value_rows(&[]))]);
    assert_eq!(
        block_on(run_in(dir.path())),
        [Seen {
            keys: 0,
            distinct: 0
        }]
    );
}

#[test]
fn keeps_the_lowest_and_the_highest_key_apart() {
    let dir = instance(&[("readings.csv", value_rows(&[63, 0, 63]))]);
    assert_eq!(
        block_on(run_in(dir.path())),
        [Seen {
            keys: 1 | 1 << 63,
            distinct: 2
        }]
    );
}

#[test]
#[should_panic(expected = "key 64 does not fit the 64 bits of keys")]
fn panics_on_key_64_which_the_declared_bound_does_not_reject() {
    let dir = instance(&[("readings.csv", value_rows(&[1, 64]))]);
    block_on(run_in(dir.path()));
}

#[test]
#[should_panic(expected = "key 255 does not fit the 64 bits of keys")]
fn panics_on_key_255_which_the_declared_bound_does_not_reject() {
    let dir = instance(&[("readings.csv", value_rows(&[255]))]);
    block_on(run_in(dir.path()));
}

#[test]
#[should_panic(expected = "PosOverflow")]
fn key_256_is_rejected_when_its_row_is_read_because_the_field_is_a_u8() {
    let dir = instance(&[("readings.csv", value_rows(&[256]))]);
    block_on(run_in(dir.path()));
}

#[test]
fn pushes_at_least_ten_thousand_readings() {
    assert!(read_values(Path::new(INSTANCE_DIR), "readings.csv").len() >= 10_000);
}

#[test]
fn returns_one_summary_where_the_recipe_emits_each_first_occurrence_gap_issue_502() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.exact_time, "O(2n)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_a_set_on_random_files(
        values in proptest::collection::vec(0i64..=63, 0..=40),
    ) {
        let dir = instance(&[("readings.csv", value_rows(&values))]);
        prop_assert_eq!(
            block_on(run_in(dir.path())),
            [summary_of(&first_occurrences(&values))]
        );
    }
}
