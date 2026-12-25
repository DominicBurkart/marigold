#![cfg(feature = "io")]

mod common;

use std::collections::BTreeSet;
use std::path::Path;

use common::{
    analyze, assert_committed, cases, instance, numbered, read_numbered, skewed_keys, SplitMix64,
};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::random_sample::{
    empty, offer_with, run, run_in, splitmix64, Arrival, Sampled, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const SAMPLE: usize = 16;
const SEED: u64 = 1985;
const HEADER: &str = "position,key";

fn generated_keys() -> Vec<u32> {
    skewed_keys(1985, ROWS, 11)
}

fn filled(sample: &[Sampled]) -> Vec<(u32, u32)> {
    let filled = sample.iter().filter(|slot| slot.filled).count();
    assert!(sample[..filled].iter().all(|slot| slot.filled));
    sample[..filled]
        .iter()
        .map(|slot| (slot.position, slot.key))
        .collect()
}

fn positions_sampled(seed: u64, arrivals: u32) -> BTreeSet<u32> {
    let sample = (0..arrivals).fold(empty(), |sample, position| {
        offer_with(
            seed,
            sample,
            Arrival {
                position,
                key: position,
            },
        )
    });
    sample.iter().map(|slot| slot.position).collect()
}

fn run_on(keys: &[u32]) -> Vec<[Sampled; SAMPLE]> {
    let dir = instance(&[("arrivals.csv", numbered(HEADER, keys))]);
    block_on(run_in(dir.path()))
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "arrivals.csv",
        &numbered(HEADER, &generated_keys()),
    );
}

#[test]
fn pushes_at_least_ten_thousand_arrivals() {
    assert!(read_numbered(Path::new(INSTANCE_DIR), "arrivals.csv", HEADER).len() >= 10_000);
}

#[test]
fn sample_of_the_instance_is_sixteen_arrivals_at_distinct_positions() {
    let keys = read_numbered(Path::new(INSTANCE_DIR), "arrivals.csv", HEADER);
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    let sample = filled(&found[0]);
    assert_eq!(sample.len(), SAMPLE);
    let positions: BTreeSet<u32> = sample.iter().map(|&(position, _)| position).collect();
    assert_eq!(positions.len(), SAMPLE);
    assert!(positions
        .iter()
        .any(|&position| position as usize >= SAMPLE));
    for (position, key) in sample {
        assert_eq!(keys[position as usize], key);
    }
}

#[test]
fn mixer_is_the_splitmix64_output_numbered_by_its_index() {
    for (index, output) in SplitMix64::outputs(SEED, 2_000).into_iter().enumerate() {
        assert_eq!(splitmix64(SEED, index as u32), output);
    }
}

#[test]
fn each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position() {
    let arrivals = 3_000;
    let marker = 1;
    let full = (0..SAMPLE as u32).fold(empty(), |sample, position| {
        offer_with(0, sample, Arrival { position, key: 0 })
    });
    for seed in [0, SEED, u64::MAX] {
        let outputs = SplitMix64::outputs(seed, arrivals);
        let mut entered = 0;
        for (position, &output) in outputs.iter().enumerate().skip(SAMPLE) {
            let arrival = Arrival {
                position: position as u32,
                key: marker,
            };
            let sample = offer_with(seed, full, arrival);
            let changed: Vec<usize> = (0..SAMPLE)
                .filter(|&slot| sample[slot].key == marker)
                .collect();
            let drawn = (output % (position as u64 + 1)) as usize;
            let expected: Vec<usize> = (drawn < SAMPLE).then_some(drawn).into_iter().collect();
            assert_eq!(changed, expected, "seed {seed}, position {position}");
            entered += changed.len();
        }
        assert!(entered >= SAMPLE);
    }
}

#[test]
fn program_offers_with_its_committed_seed() {
    let keys = read_numbered(Path::new(INSTANCE_DIR), "arrivals.csv", HEADER);
    let sample = keys
        .iter()
        .enumerate()
        .fold(empty(), |sample, (position, &key)| {
            let arrival = Arrival {
                position: position as u32,
                key,
            };
            offer_with(SEED, sample, arrival)
        });
    assert_eq!(block_on(run()), [sample]);
}

#[test]
fn sampled_positions_do_not_depend_on_the_keys() {
    let keys = read_numbered(Path::new(INSTANCE_DIR), "arrivals.csv", HEADER);
    let positions = |sample: &[Sampled]| -> Vec<u32> {
        filled(sample)
            .iter()
            .map(|&(position, _)| position)
            .collect()
    };
    let same_key = vec![7; keys.len()];
    assert_eq!(
        positions(&block_on(run())[0]),
        positions(&run_on(&same_key)[0])
    );
}

#[test]
fn the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike() {
    let seeds = 340_000u64;
    let full = (0..SAMPLE as u32).fold(empty(), |sample, position| {
        offer_with(0, sample, Arrival { position, key: 0 })
    });
    let mut entered = [0u32; SAMPLE];
    for seed in 0..seeds {
        let arrival = Arrival {
            position: SAMPLE as u32,
            key: 1,
        };
        let sample = offer_with(seed, full, arrival);
        let changed: Vec<usize> = (0..SAMPLE).filter(|&slot| sample[slot].key == 1).collect();
        assert!(changed.len() <= 1);
        for slot in changed {
            assert_eq!(sample[slot].position, SAMPLE as u32);
            entered[slot] += 1;
        }
    }
    let probability = 1.0 / (SAMPLE as f64 + 1.0);
    let deviation = (seeds as f64 * probability * (1.0 - probability)).sqrt();
    for (slot, &count) in entered.iter().enumerate() {
        assert!(
            (count as f64 - seeds as f64 * probability).abs() <= 4.0 * deviation,
            "slot {slot} was replaced {count} times"
        );
    }
}

#[test]
fn each_of_64_positions_is_sampled_a_quarter_of_the_time_over_2000_seeds() {
    let arrivals = 64;
    let seeds = 2_000;
    let mut sampled = vec![0u32; arrivals as usize];
    for seed in 0..seeds {
        for position in positions_sampled(seed, arrivals) {
            sampled[position as usize] += 1;
        }
    }
    let probability = SAMPLE as f64 / arrivals as f64;
    let deviation = (seeds as f64 * probability * (1.0 - probability)).sqrt();
    for (position, &count) in sampled.iter().enumerate() {
        assert!(
            (count as f64 - seeds as f64 * probability).abs() <= 5.0 * deviation,
            "position {position} was sampled {count} times"
        );
    }
}

#[test]
fn each_pair_of_64_positions_is_sampled_together_at_the_uniform_rate_over_2000_seeds() {
    let arrivals = 64usize;
    let seeds = 2_000;
    let mut together = vec![0u32; arrivals * arrivals];
    for seed in 0..seeds {
        let positions: Vec<u32> = positions_sampled(seed, arrivals as u32)
            .into_iter()
            .collect();
        for (index, &a) in positions.iter().enumerate() {
            for &b in &positions[index + 1..] {
                together[a as usize * arrivals + b as usize] += 1;
            }
        }
    }
    let probability = (SAMPLE * (SAMPLE - 1)) as f64 / (arrivals * (arrivals - 1)) as f64;
    let deviation = (seeds as f64 * probability * (1.0 - probability)).sqrt();
    for a in 0..arrivals {
        for b in a + 1..arrivals {
            let count = together[a * arrivals + b];
            assert!(
                (count as f64 - seeds as f64 * probability).abs() <= 5.0 * deviation,
                "positions {a} and {b} were sampled together {count} times"
            );
        }
    }
}

#[test]
fn an_empty_file_gives_an_unfilled_sample() {
    let found = run_on(&[]);
    assert_eq!(found.len(), 1);
    assert!(filled(&found[0]).is_empty());
}

#[test]
fn analyzer_reports_linear_time_and_one_sample() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.exact_time, "O(2n)");
}

#[test]
fn space_for_a_sample_of_sixteen_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order(
        keys in proptest::collection::vec(0u32..1000, 0..=16),
    ) {
        let found = run_on(&keys);
        prop_assert_eq!(found.len(), 1);
        let expected: Vec<(u32, u32)> = keys
            .iter()
            .enumerate()
            .map(|(position, &key)| (position as u32, key))
            .collect();
        prop_assert_eq!(filled(&found[0]), expected);
    }

    #[test]
    fn sample_holds_sixteen_arrivals_of_a_random_file_at_distinct_positions(
        keys in proptest::collection::vec(0u32..1000, 17..=300),
    ) {
        let found = run_on(&keys);
        let sample = filled(&found[0]);
        prop_assert_eq!(sample.len(), SAMPLE);
        let positions: BTreeSet<u32> = sample.iter().map(|&(position, _)| position).collect();
        prop_assert_eq!(positions.len(), SAMPLE);
        for (position, key) in sample {
            prop_assert_eq!(keys[position as usize], key);
        }
    }
}
