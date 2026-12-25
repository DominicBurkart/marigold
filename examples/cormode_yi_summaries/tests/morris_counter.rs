#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{
    analyze, assert_committed, cases, column, instance, mean_and_variance, read_column,
    skewed_keys, SplitMix64, GOLDEN_GAMMA,
};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::morris_counter::{
    count, empty, estimate, finalise, run, run_in, Event, Morris, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const SEED: u64 = 1978;
const BASE: f64 = 1.0625;

fn generated_keys() -> Vec<u32> {
    skewed_keys(1978, ROWS, 11)
}

fn read_keys() -> Vec<u32> {
    read_column(Path::new(INSTANCE_DIR), "events.csv", "key")
}

fn standard_deviation(events: f64) -> f64 {
    ((BASE - 1.0) * events * (events - 1.0) / 2.0).sqrt()
}

fn count_events(seed: u64, events: usize) -> Morris {
    let start = Morris {
        exponent: 0,
        generator: seed,
    };
    (0..events).fold(start, |counter, _| count(counter, Event { key: 0 }))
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
    assert!(read_keys().len() >= 10_000);
}

#[test]
fn generator_in_the_state_is_splitmix64_from_the_committed_seed() {
    assert_eq!(empty().generator, SEED);
    let outputs = SplitMix64::outputs(SEED, 2_000);
    let mut counter = empty();
    for (step, output) in outputs.into_iter().enumerate() {
        counter = count(counter, Event { key: 0 });
        let state = SEED.wrapping_add((step as u64 + 1).wrapping_mul(GOLDEN_GAMMA));
        assert_eq!(counter.generator, state);
        assert_eq!(finalise(state), output);
    }
}

#[test]
fn estimate_of_the_instance_is_within_three_standard_deviations() {
    let events = read_keys().len() as f64;
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert!(
        (found[0] - events).abs() <= 3.0 * standard_deviation(events),
        "{} against {events}",
        found[0]
    );
}

#[test]
fn mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean() {
    let events = ROWS;
    let seeds = 256;
    let mean = (0..seeds)
        .map(|seed| estimate(count_events(seed, events)))
        .sum::<f64>()
        / seeds as f64;
    let standard_error = standard_deviation(events as f64) / (seeds as f64).sqrt();
    assert!(
        (mean - events as f64).abs() <= 4.0 * standard_error,
        "{mean} against {events}"
    );
}

#[test]
fn standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula() {
    let events = 2_000;
    let estimates: Vec<f64> = (0..4096)
        .map(|seed| estimate(count_events(seed, events)))
        .collect();
    let deviation = mean_and_variance(&estimates).1.sqrt();
    let expected = standard_deviation(events as f64);
    assert!(
        (deviation / expected - 1.0).abs() <= 0.05,
        "{deviation} against {expected}"
    );
}

#[test]
fn an_exponent_of_twenty_rises_with_probability_base_to_the_minus_twenty() {
    let trials = 20_000;
    let rises = (0..trials)
        .filter(|&seed| {
            let before = Morris {
                exponent: 20,
                generator: seed,
            };
            count(before, Event { key: 0 }).exponent == 21
        })
        .count() as f64;
    let probability = BASE.powi(-20);
    let deviation = (trials as f64 * probability * (1.0 - probability)).sqrt();
    assert!(
        (rises - trials as f64 * probability).abs() <= 4.0 * deviation,
        "{rises}"
    );
}

#[test]
fn estimate_inverts_the_exponent() {
    let at = |exponent| {
        estimate(Morris {
            exponent,
            generator: 0,
        })
    };
    assert_eq!(at(0), 0.0);
    assert_eq!(at(1), 1.0);
    assert_eq!(at(2), 1.0 + BASE);
    assert_eq!(at(3), 1.0 + BASE + BASE * BASE);
    let expected = (0..100).map(|power| BASE.powi(power)).sum::<f64>();
    assert!((at(100) - expected).abs() <= 1e-9 * expected);
}

#[test]
fn an_empty_file_is_estimated_at_zero_and_one_event_at_one() {
    assert_eq!(run_on(&[]), [0.0]);
    assert_eq!(run_on(&[42]), [1.0]);
}

#[test]
fn events_are_counted_whatever_their_keys() {
    let keys = read_keys();
    let same: Vec<u32> = vec![7; keys.len()];
    assert_eq!(block_on(run()), run_on(&same));
}

#[test]
#[should_panic(expected = "the Morris exponent passed 255")]
fn a_full_exponent_panics_and_does_not_wrap() {
    let threshold = BASE.powi(-255);
    let generator = (0..u64::MAX)
        .find(|&state| {
            let next = state.wrapping_add(GOLDEN_GAMMA);
            ((finalise(next) >> 11) as f64) < threshold * 2f64.powi(53)
        })
        .unwrap();
    count(
        Morris {
            exponent: 255,
            generator,
        },
        Event { key: 0 },
    );
}

#[test]
fn analyzer_reports_linear_time_and_one_estimate() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "fold(...): 1",
            "map(...): 1"
        ]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.exact_time, "O(2n)");
}

#[test]
fn space_of_log_log_n_bits_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(3)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn exponent_rises_by_at_most_one_and_the_first_event_always_counts(
        seed in any::<u64>(),
        events in 1usize..=200,
    ) {
        let mut counter = Morris { exponent: 0, generator: seed };
        for seen in 0..events {
            let next = count(counter, Event { key: 0 });
            prop_assert!(
                next.exponent == counter.exponent || next.exponent == counter.exponent + 1
            );
            prop_assert!(seen > 0 || next.exponent == 1);
            counter = next;
        }
    }

    #[test]
    fn estimate_of_a_random_file_is_between_one_and_the_largest_reachable(
        keys in proptest::collection::vec(any::<u32>(), 0..=60),
    ) {
        let found = run_on(&keys);
        prop_assert_eq!(found.len(), 1);
        let largest = (0..keys.len() as i32).map(|power| BASE.powi(power)).sum::<f64>();
        prop_assert!(found[0] >= keys.len().min(1) as f64);
        prop_assert!(found[0] <= largest * (1.0 + 1e-12));
    }
}
