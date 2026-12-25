#![cfg(feature = "io")]

mod common;

use std::collections::BTreeSet;
use std::path::Path;

use common::{
    analyze, assert_committed, cases, column, instance, mean_and_variance, read_column,
    skewed_keys, SplitMix64,
};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::k_minimum_values::{
    empty, estimate, hashed, keep_smallest, run, run_in, splitmix64, Event, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const K: usize = 64;
const SEED: u64 = 2002;

fn generated_keys() -> Vec<u32> {
    skewed_keys(2002, ROWS, 11)
}

fn distinct(keys: &[u32]) -> BTreeSet<u32> {
    keys.iter().copied().collect()
}

fn estimate_from_sorted_hashes(hashes: &BTreeSet<u64>) -> f64 {
    match hashes.iter().nth(K - 1) {
        Some(&kth) => (K - 1) as f64 * 2f64.powi(63) / kth as f64,
        None => hashes.len() as f64,
    }
}

fn estimate_by_sorting(keys: &[u32]) -> f64 {
    let hashes: BTreeSet<u64> = distinct(keys)
        .into_iter()
        .map(|key| hashed(Event { key }))
        .collect();
    estimate_from_sorted_hashes(&hashes)
}

fn run_on(keys: &[u32]) -> Vec<f64> {
    let dir = instance(&[("events.csv", column("key", keys))]);
    block_on(run_in(dir.path()))
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "events.csv",
        &column("key", &generated_keys()),
    );
}

#[test]
fn pushes_at_least_ten_thousand_events() {
    assert!(read_column(Path::new(INSTANCE_DIR), "events.csv", "key").len() >= 10_000);
}

#[test]
fn hash_is_the_splitmix64_output_numbered_by_the_key_shifted_to_63_bits() {
    for (key, output) in SplitMix64::outputs(SEED, 2_000).into_iter().enumerate() {
        assert_eq!(hashed(Event { key: key as u32 }), output >> 1);
    }
}

#[test]
fn estimate_of_the_instance_comes_from_its_64th_smallest_distinct_hash() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    assert!(distinct(&keys).len() > 10 * K);
    assert_eq!(block_on(run()), [estimate_by_sorting(&keys)]);
}

#[test]
fn estimate_of_the_instance_is_within_three_standard_errors() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    let truth = distinct(&keys).len() as f64;
    let found = block_on(run())[0];
    let standard_error = truth / ((K - 2) as f64).sqrt();
    assert!(
        (found - truth).abs() <= 3.0 * standard_error,
        "{found} against {truth}"
    );
}

#[test]
fn mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    let truth = distinct(&keys).len() as f64;
    let seeds = 256;
    let mean = (0..seeds)
        .map(|seed| {
            let summary = keys
                .iter()
                .map(|&key| splitmix64(seed, key) >> 1)
                .fold(empty(), keep_smallest);
            estimate(summary)
        })
        .sum::<f64>()
        / seeds as f64;
    let standard_error = truth / ((K - 2) as f64).sqrt() / (seeds as f64).sqrt();
    assert!(
        (mean - truth).abs() <= 4.0 * standard_error,
        "{mean} against {truth}"
    );
}

#[test]
fn standard_deviation_over_8192_seeds_is_within_a_twentieth_of_the_standard_error() {
    let keys: Vec<u32> = distinct(&read_column(Path::new(INSTANCE_DIR), "events.csv", "key"))
        .into_iter()
        .collect();
    let truth = keys.len() as f64;
    let estimates: Vec<f64> = (0..8192)
        .map(|seed| {
            let summary = keys
                .iter()
                .map(|&key| splitmix64(seed, key) >> 1)
                .fold(empty(), keep_smallest);
            estimate(summary)
        })
        .collect();
    let deviation = mean_and_variance(&estimates).1.sqrt();
    let standard_error = (truth * (truth - K as f64 + 1.0) / (K - 2) as f64).sqrt();
    assert!(
        (deviation / standard_error - 1.0).abs() <= 0.05,
        "{deviation} against {standard_error}"
    );
}

#[test]
fn fewer_than_64_distinct_keys_are_counted_exactly() {
    let keys: Vec<u32> = (0..63).chain(0..63).collect();
    assert_eq!(run_on(&keys), [63.0]);
    assert_eq!(run_on(&[]), [0.0]);
}

#[test]
fn analyzer_reports_linear_time_and_one_estimate() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "map(...): $n",
            "fold(...): 1",
            "map(...): 1"
        ]
    );
    assert_eq!(report.time, "O(n)");
}

#[test]
fn scan_of_64_kept_hashes_per_event_is_counted_as_one_step_gap_issue_416() {
    assert_eq!(analyze(SOURCE).exact_time, "O(3n)");
}

#[test]
fn space_for_64_kept_hashes_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(4)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_the_sorted_distinct_hashes_on_random_files(
        keys in proptest::collection::vec(0u32..400, 0..=400),
    ) {
        prop_assert_eq!(run_on(&keys), [estimate_by_sorting(&keys)]);
    }

    #[test]
    fn up_to_63_distinct_keys_are_counted_exactly_on_random_files(
        keys in proptest::collection::vec(0u32..63, 0..=300),
    ) {
        prop_assert_eq!(run_on(&keys), [distinct(&keys).len() as f64]);
    }
}
