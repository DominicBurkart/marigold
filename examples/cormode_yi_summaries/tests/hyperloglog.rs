#![cfg(feature = "io")]

mod common;

use std::collections::BTreeSet;
use std::path::Path;

use common::{
    analyze, assert_committed, cases, column, instance, mean_and_variance, read_column,
    skewed_keys, SplitMix64,
};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::hyperloglog::{
    empty, estimate, hashed, observe, run, run_in, splitmix64, Event, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const REGISTERS: usize = 256;
const ADDRESS_BITS: usize = 8;
const SEED: u64 = 2007;
const ALPHA_NUMERATOR: f64 = 0.7213;
const ALPHA_DENOMINATOR_TERM: f64 = 1.079;
const STANDARD_ERROR_CONSTANT: f64 = 1.04;

fn generated_keys() -> Vec<u32> {
    skewed_keys(2007, ROWS, 11)
}

fn distinct(keys: &[u32]) -> BTreeSet<u32> {
    keys.iter().copied().collect()
}

fn registers_from_bit_strings(keys: &[u32]) -> Vec<usize> {
    let mut registers = vec![0; REGISTERS];
    for key in distinct(keys) {
        let bits = format!("{:064b}", hashed(Event { key }));
        let (address, rest) = bits.split_at(ADDRESS_BITS);
        let address = usize::from_str_radix(address, 2).unwrap();
        let rank = rest.find('1').unwrap_or(rest.len()) + 1;
        registers[address] = registers[address].max(rank);
    }
    registers
}

fn registers_as_bytes(registers: &[usize]) -> [u8; REGISTERS] {
    let mut bytes = [0; REGISTERS];
    for (byte, &rank) in bytes.iter_mut().zip(registers) {
        *byte = rank as u8;
    }
    bytes
}

fn alpha() -> f64 {
    ALPHA_NUMERATOR / (1.0 + ALPHA_DENOMINATOR_TERM / REGISTERS as f64)
}

fn close(found: f64, expected: f64) -> bool {
    (found - expected).abs() <= 1e-9 * expected.abs().max(1.0)
}

fn deviation_over_standard_error(keys: &[u32], seeds: u64) -> f64 {
    let estimates: Vec<f64> = (0..seeds)
        .map(|seed| {
            let registers = keys
                .iter()
                .map(|&key| splitmix64(seed, key))
                .fold(empty(), observe);
            estimate(registers)
        })
        .collect();
    let deviation = mean_and_variance(&estimates).1.sqrt();
    deviation / (STANDARD_ERROR_CONSTANT / (REGISTERS as f64).sqrt() * keys.len() as f64)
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
fn hash_is_the_splitmix64_output_numbered_by_the_key() {
    for (key, output) in SplitMix64::outputs(SEED, 2_000).into_iter().enumerate() {
        assert_eq!(hashed(Event { key: key as u32 }), output);
    }
}

#[test]
fn estimate_of_the_instance_comes_from_registers_read_off_bit_strings() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    let registers = registers_from_bit_strings(&keys);
    assert!(registers.contains(&0));
    assert!(distinct(&keys).len() as f64 > 2.5 * REGISTERS as f64);
    assert_eq!(block_on(run()), [estimate(registers_as_bytes(&registers))]);
}

#[test]
fn rank_is_the_position_of_the_first_one_bit_after_the_eight_address_bits() {
    let rank_at = |hash: u64, address: usize| observe(empty(), hash)[address];
    assert_eq!(rank_at(0xab80_0000_0000_0000, 0xab), 1);
    assert_eq!(rank_at(0xab40_0000_0000_0000, 0xab), 2);
    assert_eq!(rank_at(0x00ff_ffff_ffff_ffff, 0x00), 1);
    assert_eq!(rank_at(0xff00_0000_0000_0001, 0xff), 56);
    assert_eq!(rank_at(0x1200_0000_0000_0000, 0x12), 57);
    let touched = observe(empty(), 0xab40_0000_0000_0000);
    assert_eq!(touched.iter().filter(|&&rank| rank != 0).count(), 1);
    assert_eq!(observe(touched, 0xab01_0000_0000_0000)[0xab], 8);
    assert_eq!(observe(touched, 0xab80_0000_0000_0000)[0xab], 2);
}

#[test]
fn equal_registers_give_alpha_times_m_times_two_to_the_rank() {
    for rank in [1u8, 5, 20, 57] {
        let expected = alpha() * REGISTERS as f64 * 2f64.powi(rank as i32);
        let found = estimate([rank; REGISTERS]);
        assert!(close(found, expected), "{found} against {expected}");
    }
}

#[test]
fn a_low_estimate_with_untouched_registers_becomes_m_log_m_over_untouched() {
    let mut half = [1u8; REGISTERS];
    half[..128].fill(0);
    let raw = alpha() * 65536.0 / (128.0 + 64.0);
    assert!(raw <= 640.0);
    assert!(close(estimate(half), 256.0 * 2f64.ln()));
    assert_eq!(estimate([0; REGISTERS]), 0.0);
}

#[test]
fn the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register() {
    let raw_of = |registers: &[u8; REGISTERS]| {
        let indicator: f64 = registers
            .iter()
            .map(|&rank| 1.0 / (1u64 << rank) as f64)
            .sum();
        alpha() * 65536.0 / indicator
    };
    let mut at_most = [2u8; REGISTERS];
    at_most[0] = 0;
    at_most[1..37].fill(1);
    let mut above = at_most;
    above[36] = 2;
    assert!(raw_of(&at_most) <= 640.0 && raw_of(&above) > 640.0);
    assert!(raw_of(&at_most) > 638.0 && raw_of(&above) < 641.0);
    assert!(close(estimate(at_most), 256.0 * 256f64.ln()));
    assert!(close(estimate(above), raw_of(&above)));
    let low_without_untouched = [1u8; REGISTERS];
    assert!(raw_of(&low_without_untouched) <= 640.0);
    assert!(close(estimate(low_without_untouched), alpha() * 512.0));
}

#[test]
fn mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean() {
    let keys: Vec<u32> = distinct(&read_column(Path::new(INSTANCE_DIR), "events.csv", "key"))
        .into_iter()
        .collect();
    let truth = keys.len() as f64;
    let seeds = 1024;
    let mean = (0..seeds)
        .map(|seed| {
            let registers = keys
                .iter()
                .map(|&key| splitmix64(seed, key))
                .fold(empty(), observe);
            estimate(registers)
        })
        .sum::<f64>()
        / seeds as f64;
    let standard_error =
        STANDARD_ERROR_CONSTANT / (REGISTERS as f64).sqrt() * truth / (seeds as f64).sqrt();
    assert!(
        (mean - truth).abs() <= 4.0 * standard_error,
        "{mean} against {truth}"
    );
}

#[test]
fn standard_deviation_of_10000_keys_over_2048_seeds_is_within_a_twentieth_of_the_standard_error() {
    let keys: Vec<u32> = (0..10_000).collect();
    let ratio = deviation_over_standard_error(&keys, 2048);
    assert!((ratio - 1.0).abs() <= 0.05, "{ratio}");
}

#[test]
fn standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error() {
    let keys: Vec<u32> = distinct(&read_column(Path::new(INSTANCE_DIR), "events.csv", "key"))
        .into_iter()
        .collect();
    let ratio = deviation_over_standard_error(&keys, 1024);
    assert!((0.85..=1.0).contains(&ratio), "{ratio}");
}

#[test]
fn estimate_of_the_instance_is_within_three_standard_errors() {
    let keys = read_column(Path::new(INSTANCE_DIR), "events.csv", "key");
    let truth = distinct(&keys).len() as f64;
    assert!(truth > 2.5 * REGISTERS as f64);
    let found = block_on(run())[0];
    let standard_error = STANDARD_ERROR_CONSTANT / (REGISTERS as f64).sqrt() * truth;
    assert!(
        (found - truth).abs() <= 3.0 * standard_error,
        "{found} against {truth}"
    );
}

#[test]
fn small_range_correction_counts_a_few_keys_nearly_exactly() {
    assert_eq!(run_on(&[]), [0.0]);
    assert_eq!(run_on(&[7, 7, 7])[0].round(), 1.0);
    let forty: Vec<u32> = (100..140).chain(100..140).collect();
    let found = run_on(&forty)[0];
    assert!((found - 40.0).abs() <= 4.0, "{found}");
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
    assert_eq!(report.exact_time, "O(3n)");
}

#[test]
fn space_for_256_registers_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(4)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_registers_read_off_bit_strings_on_random_files(
        keys in proptest::collection::vec(0u32..3000, 0..=600),
    ) {
        let registers = registers_from_bit_strings(&keys);
        prop_assert_eq!(run_on(&keys), [estimate(registers_as_bytes(&registers))]);
    }

    #[test]
    fn repeats_and_order_do_not_change_the_estimate(
        keys in proptest::collection::vec(0u32..3000, 1..=200),
    ) {
        let mut repeated: Vec<u32> = keys.iter().rev().copied().collect();
        repeated.extend(&keys);
        prop_assert_eq!(run_on(&keys), run_on(&repeated));
    }
}
