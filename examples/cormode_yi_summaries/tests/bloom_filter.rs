#![cfg(feature = "io")]

mod common;

use std::collections::BTreeSet;
use std::path::Path;

use common::{
    analyze, assert_committed, cases, column, instance, read_column, skewed_keys, SplitMix64,
};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::bloom_filter::{maybe_contains, run, run_in, INSTANCE_DIR, SOURCE};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const BITS: usize = 4096;
const PROBES: u64 = 7;
const SEED: u64 = 1970;
const KEY_RANGE: usize = 512;

fn generated_keys() -> Vec<u32> {
    skewed_keys(1970, ROWS, 9)
}

fn read_keys() -> Vec<u32> {
    read_column(Path::new(INSTANCE_DIR), "members.csv", "key")
}

fn distinct(keys: &[u32]) -> BTreeSet<u32> {
    keys.iter().copied().collect()
}

fn positions_from_sequential_generators(keys: &[u32]) -> BTreeSet<usize> {
    let members = distinct(keys);
    let mut positions = BTreeSet::new();
    for probe in 0..PROBES {
        let outputs = SplitMix64::outputs(SEED + probe, KEY_RANGE);
        for &key in &members {
            positions.insert((outputs[key as usize] % BITS as u64) as usize);
        }
    }
    positions
}

fn positions_set(bits: &[u64]) -> BTreeSet<usize> {
    (0..BITS)
        .filter(|at| format!("{:064b}", bits[at / 64]).as_bytes()[63 - at % 64] == b'1')
        .collect()
}

fn run_on(keys: &[u32]) -> Vec<[u64; BITS / 64]> {
    let dir = instance(&[("members.csv", column("key", keys))]);
    block_on(run_in(dir.path()))
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "members.csv",
        &column("key", &generated_keys()),
    );
}

#[test]
fn pushes_at_least_ten_thousand_members() {
    assert!(read_keys().len() >= 10_000);
}

#[test]
fn filter_of_the_instance_sets_the_bits_the_sequential_generators_give() {
    let keys = read_keys();
    assert!(keys.iter().all(|&key| (key as usize) < KEY_RANGE));
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_eq!(
        positions_set(&found[0]),
        positions_from_sequential_generators(&keys)
    );
}

#[test]
fn every_member_of_the_instance_passes() {
    let filter = block_on(run())[0];
    for key in distinct(&read_keys()) {
        assert!(maybe_contains(&filter, key), "member {key} is rejected");
    }
}

#[test]
fn false_positive_rate_of_the_instance_is_within_twice_the_expected_rate() {
    let members = distinct(&read_keys());
    assert!(members.len() >= 300);
    let filter = block_on(run())[0];
    let probes = 20_000;
    let passed = (0..probes)
        .map(|probe| 1_000_000 + probe)
        .filter(|&key| maybe_contains(&filter, key))
        .count() as f64;
    let load = PROBES as f64 * members.len() as f64 / BITS as f64;
    let expected = (1.0 - (-load).exp()).powi(PROBES as i32);
    let rate = passed / probes as f64;
    assert!(rate <= 2.0 * expected, "{rate} against {expected}");
    assert!(rate >= expected / 2.0, "{rate} against {expected}");
}

#[test]
fn a_key_with_any_one_of_its_seven_bits_clear_is_rejected() {
    let key = 300;
    let own: Vec<usize> = (0..PROBES)
        .map(|probe| {
            (SplitMix64::outputs(SEED + probe, KEY_RANGE)[key as usize] % BITS as u64) as usize
        })
        .collect();
    assert_eq!(own.iter().collect::<BTreeSet<_>>().len(), PROBES as usize);
    let mut all = [0u64; BITS / 64];
    for &at in &own {
        all[at / 64] += 2u64.pow(at as u32 % 64);
    }
    assert!(maybe_contains(&all, key));
    for &at in &own {
        let mut one_clear = all;
        one_clear[at / 64] -= 2u64.pow(at as u32 % 64);
        assert!(!maybe_contains(&one_clear, key), "bit {at} is not checked");
    }
}

#[test]
fn an_empty_filter_rejects_every_key() {
    let found = run_on(&[]);
    assert_eq!(found, [[0; BITS / 64]]);
    assert!((0..1000).all(|key| !maybe_contains(&found[0], key)));
}

#[test]
fn stream_builds_the_filter_and_the_test_queries_it_workaround_issue_499_e4() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
}

#[test]
fn seven_probes_per_member_are_counted_as_one_step_gap_issue_416() {
    assert_eq!(analyze(SOURCE).exact_time, "O(2n)");
}

#[test]
fn space_for_4096_bits_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn sets_the_bits_the_sequential_generators_give_on_random_files(
        keys in proptest::collection::vec(0u32..512, 0..=300),
    ) {
        let found = run_on(&keys);
        prop_assert_eq!(found.len(), 1);
        prop_assert_eq!(
            positions_set(&found[0]),
            positions_from_sequential_generators(&keys)
        );
        prop_assert!(keys.iter().all(|&key| maybe_contains(&found[0], key)));
    }

    #[test]
    fn a_key_passes_exactly_when_its_seven_bits_are_set(
        keys in proptest::collection::vec(0u32..512, 0..=300),
        probe in 0u32..512,
    ) {
        let filter = run_on(&keys)[0];
        let set = positions_set(&filter);
        let wanted = positions_from_sequential_generators(&[probe]);
        prop_assert_eq!(maybe_contains(&filter, probe), wanted.is_subset(&set));
    }
}
