#![cfg(feature = "io")]

mod common;

use std::collections::{BTreeMap, HashMap};
use std::path::Path;

use common::{analyze, assert_committed, cases, column, instance, read_column, skewed_keys};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::misra_gries::{run, run_in, Counter, INSTANCE_DIR, SOURCE};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const COUNTERS: usize = 16;

fn generated_keys() -> Vec<u32> {
    skewed_keys(1982, ROWS, 11)
}

fn exact_counts(keys: &[u32]) -> HashMap<u32, u32> {
    let mut counts = HashMap::new();
    for &key in keys {
        *counts.entry(key).or_insert(0) += 1;
    }
    counts
}

fn held(summary: &[Counter]) -> BTreeMap<u32, u32> {
    let live: Vec<&Counter> = summary.iter().filter(|c| c.count > 0).collect();
    let by_key: BTreeMap<u32, u32> = live.iter().map(|c| (c.key, c.count)).collect();
    assert_eq!(by_key.len(), live.len(), "a key holds two counters");
    by_key
}

fn assert_bounds(keys: &[u32], summary: &[Counter]) {
    let held = held(summary);
    let exact = exact_counts(keys);
    let arrivals = keys.len() as u32;
    let kept: u32 = held.values().sum();
    let dropped = arrivals - kept;
    assert_eq!(
        dropped % (COUNTERS as u32 + 1),
        0,
        "each round of decrements drops one arrival per counter and the arrival that caused it"
    );
    let rounds = dropped / (COUNTERS as u32 + 1);
    for (key, &truth) in &exact {
        let stored = held.get(key).copied().unwrap_or(0);
        assert!(stored <= truth, "key {key} is overcounted");
        assert!(
            truth - stored <= rounds,
            "key {key} lost more than one per round"
        );
    }
    assert!(held.keys().all(|key| exact.contains_key(key)));
    if exact.len() <= COUNTERS {
        assert_eq!(held, exact.into_iter().collect());
    }
}

fn run_on(keys: &[u32]) -> Vec<[Counter; COUNTERS]> {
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
fn undercounts_each_key_of_the_instance_by_no_more_than_the_bound() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_bounds(&keys, &found[0]);
}

#[test]
fn keeps_every_key_of_the_instance_above_one_seventeenth_of_the_stream() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    let exact = exact_counts(&keys);
    let heavy: Vec<u32> = exact
        .iter()
        .filter(|(_, &count)| count as usize * (COUNTERS + 1) > keys.len())
        .map(|(&key, _)| key)
        .collect();
    assert!(heavy.len() >= 2, "the instance has too few heavy keys");
    let held = held(&block_on(run())[0]);
    for key in heavy {
        assert!(held.contains_key(&key), "heavy key {key} was dropped");
    }
}

#[test]
fn a_seventeenth_distinct_key_decrements_every_counter() {
    let mut keys: Vec<u32> = (1..=16).collect();
    keys.extend([3, 3, 9]);
    keys.push(40);
    keys.extend([7, 3]);
    let found = run_on(&keys);
    assert_eq!(held(&found[0]), BTreeMap::from([(3, 3), (7, 1), (9, 1)]));
}

#[test]
fn a_key_whose_counter_fell_to_zero_is_counted_again_in_the_slot_it_had() {
    let mut keys: Vec<u32> = (1..=16).collect();
    keys.extend([40, 5]);
    let found = run_on(&keys);
    for (slot, counter) in found[0].iter().enumerate() {
        let expected = Counter {
            key: slot as u32 + 1,
            count: (slot == 4) as u32,
        };
        assert_eq!(*counter, expected);
    }
}

#[test]
fn an_empty_file_gives_an_empty_summary() {
    let found = run_on(&[]);
    assert_eq!(found.len(), 1);
    assert!(held(&found[0]).is_empty());
}

#[test]
fn analyzer_reports_linear_time_and_one_summary() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
}

#[test]
fn scan_of_sixteen_counters_per_event_is_counted_as_one_step_gap_issue_416() {
    assert_eq!(analyze(SOURCE).exact_time, "O(2n)");
}

#[test]
fn space_for_sixteen_counters_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn undercounts_by_no_more_than_the_rounds_of_decrements_on_random_files(
        keys in proptest::collection::vec(0u32..40, 0..=300),
    ) {
        let found = run_on(&keys);
        prop_assert_eq!(found.len(), 1);
        assert_bounds(&keys, &found[0]);
    }

    #[test]
    fn counts_up_to_sixteen_distinct_keys_exactly_on_random_files(
        keys in proptest::collection::vec(0u32..16, 0..=300),
    ) {
        let found = run_on(&keys);
        prop_assert_eq!(held(&found[0]), exact_counts(&keys).into_iter().collect());
    }
}
