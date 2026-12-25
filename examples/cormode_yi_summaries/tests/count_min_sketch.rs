#![cfg(feature = "io")]

mod common;

use std::collections::HashMap;
use std::path::Path;

use common::{
    analyze, assert_committed, cases, column, instance, read_column, skewed_keys, SplitMix64,
};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::count_min_sketch::{
    add_with, empty, frequency, frequency_with, rows, run, run_in, Event, Row, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const WIDTH: usize = 64;
const DEPTH: usize = 4;
const PRIME: u128 = 2_147_483_647;
const SEED: u64 = 2005;

type Sketch = [[u32; WIDTH]; DEPTH];
type Pairs = [(u128, u128); DEPTH];

fn seeded_pairs(seed: u64) -> Pairs {
    let mut generator = SplitMix64::new(seed);
    [(); DEPTH].map(|_| {
        let multiplier = 1 + generator.below(PRIME as u64 - 1);
        let offset = generator.below(PRIME as u64);
        (multiplier as u128, offset as u128)
    })
}

fn as_rows(pairs: Pairs) -> [Row; DEPTH] {
    pairs.map(|(multiplier, offset)| Row {
        multiplier: multiplier as u64,
        offset: offset as u64,
    })
}

fn cell_under(pair: (u128, u128), key: u32) -> usize {
    let (multiplier, offset) = pair;
    ((multiplier * key as u128 + offset) % PRIME % WIDTH as u128) as usize
}

fn generated_keys() -> Vec<u32> {
    skewed_keys(2005, ROWS, 11)
}

fn read_keys() -> Vec<u32> {
    read_column(Path::new(INSTANCE_DIR), "events.csv", "key")
}

fn exact_counts(keys: &[u32]) -> HashMap<u32, u32> {
    let mut counts = HashMap::new();
    for &key in keys {
        *counts.entry(key).or_insert(0) += 1;
    }
    counts
}

fn cell_of(row: usize, key: u32) -> usize {
    cell_under(seeded_pairs(SEED)[row], key)
}

fn cells_in_a_map(keys: &[u32]) -> HashMap<(usize, usize), u32> {
    let pairs = seeded_pairs(SEED);
    let mut cells = HashMap::new();
    for (&key, &count) in &exact_counts(keys) {
        for (row, &pair) in pairs.iter().enumerate() {
            *cells.entry((row, cell_under(pair, key))).or_insert(0) += count;
        }
    }
    cells
}

fn assert_cells(keys: &[u32], sketch: &Sketch) {
    let cells = cells_in_a_map(keys);
    for (row, counts) in sketch.iter().enumerate() {
        for (cell, &count) in counts.iter().enumerate() {
            assert_eq!(count, cells.get(&(row, cell)).copied().unwrap_or(0));
        }
    }
}

fn run_on(keys: &[u32]) -> Vec<Sketch> {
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
    assert!(read_keys().len() >= 10_000);
}

#[test]
fn hash_parameters_are_below_the_prime_and_multipliers_are_not_zero() {
    for seed in 0..1000 {
        for (multiplier, offset) in seeded_pairs(seed) {
            assert!((1..PRIME).contains(&multiplier) && offset < PRIME);
        }
    }
    assert!(read_keys().iter().all(|&key| (key as u128) < PRIME));
}

#[test]
fn hash_pairs_of_the_program_are_the_ones_drawn_from_the_committed_seed() {
    let drawn = seeded_pairs(SEED);
    let held = rows().map(|row| (row.multiplier as u128, row.offset as u128));
    assert_eq!(held, drawn);
}

#[test]
fn share_of_overestimates_beyond_epsilon_n_over_128_draws_of_the_hashes_is_at_most_delta() {
    let keys = read_keys();
    let exact = exact_counts(&keys);
    let epsilon = std::f64::consts::E / WIDTH as f64;
    let delta = (-(DEPTH as f64)).exp();
    let allowed = epsilon * keys.len() as f64;
    let draws = 128;
    let mut beyond = 0;
    for seed in 0..draws {
        let rows = as_rows(seeded_pairs(seed));
        let sketch = keys.iter().fold(empty(), |sketch, &key| {
            add_with(rows, sketch, Event { key })
        });
        for (&key, &truth) in &exact {
            let found = frequency_with(rows, &sketch, key);
            assert!(found >= truth);
            beyond += ((found - truth) as f64 > allowed) as u64;
        }
    }
    let queries = draws * exact.len() as u64;
    assert!(
        beyond as f64 <= delta * queries as f64,
        "{beyond} of {queries} estimates are beyond the bound"
    );
}

#[test]
fn mean_excess_of_one_row_over_128_draws_is_within_a_twentieth_of_the_rest_of_the_stream_over_w() {
    let keys = read_keys();
    let exact = exact_counts(&keys);
    let draws = 128;
    let mut excess = 0.0;
    let mut expected = 0.0;
    for seed in 0..draws {
        let pairs = seeded_pairs(seed);
        let rows = as_rows(pairs);
        let sketch = keys.iter().fold(empty(), |sketch, &key| {
            add_with(rows, sketch, Event { key })
        });
        for (&key, &truth) in &exact {
            excess += (sketch[0][cell_under(pairs[0], key)] - truth) as f64;
            expected += (keys.len() as u32 - truth) as f64 / WIDTH as f64;
        }
    }
    assert!(
        (excess / expected - 1.0).abs() <= 0.05,
        "{excess} against {expected}"
    );
}

#[test]
fn sketch_of_the_instance_holds_the_cell_sums_of_the_exact_counts() {
    let keys = read_keys();
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_cells(&keys, &found[0]);
    for counts in &found[0] {
        assert_eq!(counts.iter().sum::<u32>() as usize, keys.len());
    }
}

#[test]
fn no_key_of_the_instance_is_underestimated() {
    let keys = read_keys();
    let sketch = block_on(run())[0];
    for (&key, &truth) in &exact_counts(&keys) {
        assert!(
            frequency(&sketch, key) >= truth,
            "key {key} is underestimated"
        );
    }
}

#[test]
fn share_of_keys_overestimated_by_more_than_epsilon_n_is_at_most_delta() {
    let keys = read_keys();
    let exact = exact_counts(&keys);
    let sketch = block_on(run())[0];
    let epsilon = std::f64::consts::E / WIDTH as f64;
    let delta = (-(DEPTH as f64)).exp();
    let allowed = epsilon * keys.len() as f64;
    let beyond = exact
        .iter()
        .filter(|(&key, &truth)| (frequency(&sketch, key) - truth) as f64 > allowed)
        .count() as f64;
    assert!(exact.len() > 1000);
    assert!(
        beyond <= delta * exact.len() as f64,
        "{beyond} keys are beyond the bound"
    );
}

#[test]
fn a_key_never_added_is_estimated_by_its_least_cell() {
    let found = run_on(&[5, 5, 5, 9]);
    assert_eq!(frequency(&found[0], 5), 3);
    assert_eq!(frequency(&found[0], 9), 1);
    let absent = 123_456;
    let least = (0..DEPTH)
        .map(|row| found[0][row][cell_of(row, absent)])
        .min()
        .unwrap();
    assert_eq!(frequency(&found[0], absent), least);
    assert_eq!(run_on(&[]), [[[0; WIDTH]; DEPTH]]);
}

#[test]
fn frequency_is_the_least_cell_whichever_row_holds_it() {
    for least in 0..DEPTH {
        let mut sketch = [[9; WIDTH]; DEPTH];
        sketch[least] = [least as u32 + 1; WIDTH];
        assert_eq!(frequency(&sketch, 77), least as u32 + 1);
    }
}

#[test]
fn the_largest_key_below_the_prime_is_counted() {
    let found = run_on(&[2_147_483_646, 2_147_483_646]);
    assert_eq!(frequency(&found[0], 2_147_483_646), 2);
}

#[test]
#[should_panic(expected = "must be below the prime 2147483647")]
fn a_key_at_or_above_the_prime_panics_and_does_not_alias_a_smaller_key() {
    run_on(&[0, 2_147_483_647]);
}

#[test]
fn stream_builds_the_sketch_and_the_test_queries_it_workaround_issue_499_e4() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
}

#[test]
fn four_row_updates_per_event_are_counted_as_one_step_gap_issue_416() {
    assert_eq!(analyze(SOURCE).exact_time, "O(2n)");
}

#[test]
fn space_for_four_rows_of_64_cells_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn holds_the_cell_sums_and_never_underestimates_on_random_files(
        keys in proptest::collection::vec(0u32..100_000, 0..=300),
    ) {
        let found = run_on(&keys);
        prop_assert_eq!(found.len(), 1);
        assert_cells(&keys, &found[0]);
        for (&key, &truth) in &exact_counts(&keys) {
            prop_assert!(frequency(&found[0], key) >= truth);
        }
    }

    #[test]
    fn sketch_of_two_files_joined_is_the_cell_wise_sum(
        first in proptest::collection::vec(0u32..5000, 0..=200),
        second in proptest::collection::vec(0u32..5000, 0..=200),
    ) {
        let joined: Vec<u32> = first.iter().chain(&second).copied().collect();
        let (a, b, both) = (run_on(&first)[0], run_on(&second)[0], run_on(&joined)[0]);
        for row in 0..DEPTH {
            for cell in 0..WIDTH {
                prop_assert_eq!(a[row][cell] + b[row][cell], both[row][cell]);
            }
        }
    }
}
