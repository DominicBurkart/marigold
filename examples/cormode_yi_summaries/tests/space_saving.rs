#![cfg(feature = "io")]

mod common;

use std::collections::HashMap;
use std::path::Path;

use common::{analyze, assert_committed, cases, column, instance, read_column, skewed_keys};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::space_saving::{run, run_in, Counter, INSTANCE_DIR, SOURCE};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const COUNTERS: usize = 16;

fn generated_keys() -> Vec<u32> {
    skewed_keys(2004, ROWS, 11)
}

fn exact_counts(keys: &[u32]) -> HashMap<u32, u32> {
    let mut counts = HashMap::new();
    for &key in keys {
        *counts.entry(key).or_insert(0) += 1;
    }
    counts
}

fn monitored(summary: &[Counter]) -> HashMap<u32, Counter> {
    let live: Vec<&Counter> = summary.iter().filter(|c| c.count > 0).collect();
    let by_key: HashMap<u32, Counter> = live.iter().map(|c| (c.key, **c)).collect();
    assert_eq!(by_key.len(), live.len(), "a key holds two counters");
    by_key
}

fn assert_guarantees(keys: &[u32], summary: &[Counter]) {
    let monitored = monitored(summary);
    let exact = exact_counts(keys);
    let arrivals = keys.len() as u32;
    let total: u32 = summary.iter().map(|c| c.count).sum();
    assert_eq!(
        total, arrivals,
        "the counters do not sum to the stream length"
    );
    assert_eq!(monitored.len(), exact.len().min(COUNTERS));
    let least = summary.iter().map(|c| c.count).min().unwrap();
    assert!(least <= arrivals / COUNTERS as u32);
    for (key, counter) in &monitored {
        let truth = exact[key];
        assert!(counter.count >= truth, "key {key} is undercounted");
        assert!(
            counter.count - counter.error <= truth,
            "key {key}: the error field is too small"
        );
        assert!(
            counter.error <= least,
            "key {key}: the error passes the least counter"
        );
    }
    for (key, &truth) in &exact {
        assert!(
            truth <= least || monitored.contains_key(key),
            "key {key} occurs {truth} times, above the least counter {least}, and is not monitored"
        );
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
fn overcounts_each_monitored_key_of_the_instance_by_no_more_than_its_error() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_guarantees(&keys, &found[0]);
}

#[test]
fn monitors_every_key_of_the_instance_above_one_sixteenth_of_the_stream() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    let exact = exact_counts(&keys);
    let heavy: Vec<u32> = exact
        .iter()
        .filter(|(_, &count)| count as usize * COUNTERS > keys.len())
        .map(|(&key, _)| key)
        .collect();
    assert!(heavy.len() >= 2, "the instance has too few heavy keys");
    let monitored = monitored(&block_on(run())[0]);
    for key in heavy {
        assert!(
            monitored.contains_key(&key),
            "heavy key {key} is not monitored"
        );
    }
}

#[test]
fn a_new_key_replaces_the_least_counter_in_the_lowest_slot() {
    let mut keys: Vec<u32> = (1..=16).collect();
    keys.extend([99, 1]);
    let found = run_on(&keys);
    let mut expected: Vec<Counter> = (1..=16)
        .map(|key| Counter {
            key,
            count: 1,
            error: 0,
        })
        .collect();
    expected[0] = Counter {
        key: 99,
        count: 2,
        error: 1,
    };
    expected[1] = Counter {
        key: 1,
        count: 2,
        error: 1,
    };
    assert_eq!(found[0][..], expected[..]);
}

#[test]
fn a_monitored_key_is_incremented_in_place() {
    let found = run_on(&[5, 6, 5, 5]);
    assert_eq!(
        found[0][0],
        Counter {
            key: 5,
            count: 3,
            error: 0
        }
    );
    assert_eq!(
        found[0][1],
        Counter {
            key: 6,
            count: 1,
            error: 0
        }
    );
    assert!(found[0][2..].iter().all(|c| c.count == 0));
}

#[test]
fn an_empty_file_gives_an_empty_summary() {
    let found = run_on(&[]);
    assert_eq!(found.len(), 1);
    assert!(found[0].iter().all(|c| c.count == 0 && c.error == 0));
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
    fn keeps_its_guarantees_on_random_files(
        keys in proptest::collection::vec(0u32..40, 1..=300),
    ) {
        let found = run_on(&keys);
        prop_assert_eq!(found.len(), 1);
        assert_guarantees(&keys, &found[0]);
    }
}
