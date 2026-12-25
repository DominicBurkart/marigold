#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{analyze, assert_committed, bit_rows, cases, instance, read_bits, SplitMix64};
use ieee_802_11a::block_on;
use ieee_802_11a::frame_check_sequence::{run, run_in, INSTANCE_DIR, SOURCE};
use proptest::prelude::*;

const OCTETS: usize = 1496;
const GENERATOR_EXPONENTS: [usize; 15] = [32, 26, 23, 22, 16, 12, 11, 10, 8, 7, 5, 4, 2, 1, 0];

fn generated_octets() -> Vec<u8> {
    let mut generator = SplitMix64::new(1662);
    (0..OCTETS).map(|_| generator.below(256) as u8).collect()
}

fn transmission_order(octets: &[u8]) -> Vec<u8> {
    octets
        .iter()
        .flat_map(|octet| (0..8).map(move |place| (octet >> place) & 1))
        .collect()
}

fn sent_first_is_lowest(bits: &[u8]) -> u32 {
    bits.iter()
        .enumerate()
        .fold(0, |word, (place, &bit)| word | (u32::from(bit) << place))
}

fn check_bits(fcs: u32) -> Vec<u8> {
    (0..32).map(|place| ((fcs >> place) & 1) as u8).collect()
}

fn fcs_by_long_division(bits: &[u8]) -> u32 {
    let mut dividend = bits.to_vec();
    dividend.extend([0u8; 32]);
    for coefficient in dividend.iter_mut().take(32) {
        *coefficient ^= 1;
    }
    for lead in 0..bits.len() {
        if dividend[lead] == 1 {
            for exponent in GENERATOR_EXPONENTS {
                dividend[lead + 32 - exponent] ^= 1;
            }
        }
    }
    let complemented: Vec<u8> = dividend[bits.len()..].iter().map(|bit| bit ^ 1).collect();
    sent_first_is_lowest(&complemented)
}

fn fcs_of(bits: &[u8]) -> u32 {
    let dir = instance(&[("bits.csv", bit_rows(bits))]);
    let output = block_on(run_in(dir.path()));
    assert_eq!(output.len(), 1);
    output[0]
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "bits.csv",
        &bit_rows(&transmission_order(&generated_octets())),
    );
}

#[test]
fn matches_long_division_and_crc32fast_on_the_instance() {
    let bits = read_bits(Path::new(INSTANCE_DIR), "bits.csv");
    let output = block_on(run());
    assert_eq!(output, [fcs_by_long_division(&bits)]);
    assert_eq!(output, [crc32fast::hash(&generated_octets())]);
}

#[test]
fn pushes_at_least_ten_thousand_bits() {
    assert_eq!(read_bits(Path::new(INSTANCE_DIR), "bits.csv").len(), 11_968);
}

#[test]
fn an_empty_frame_has_the_complement_of_the_preset() {
    assert_eq!(fcs_of(&[]), 0);
    assert_eq!(fcs_by_long_division(&[]), 0);
}

#[test]
fn a_frame_followed_by_its_check_bits_leaves_the_same_value_whatever_the_frame() {
    let residue = fcs_of(&check_bits(fcs_of(&[])));
    let mut generator = SplitMix64::new(32);
    for length in [1, 7, 8, 31, 32, 33, 64, 200] {
        let mut bits: Vec<u8> = (0..length).map(|_| generator.below(2) as u8).collect();
        bits.extend(check_bits(fcs_of(&bits)));
        assert_eq!(fcs_of(&bits), residue, "length {length}");
    }
}

#[test]
fn every_single_bit_error_changes_the_value() {
    let bits = common::random_bits(11, 96);
    let sent = fcs_of(&bits);
    for flipped in 0..bits.len() {
        let mut received = bits.clone();
        received[flipped] ^= 1;
        assert_ne!(fcs_of(&received), sent, "bit {flipped}");
    }
}

#[test]
#[should_panic]
fn a_value_that_is_not_a_bit_is_rejected() {
    let dir = instance(&[("bits.csv", "value\n1\n2\n0\n".to_string())]);
    block_on(run_in(dir.path()));
}

#[test]
fn reads_n_bits_and_emits_one_value_in_linear_time() {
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
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(3)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_crc32fast_on_random_octets(
        octets in proptest::collection::vec(any::<u8>(), 0..=48),
    ) {
        let bits = transmission_order(&octets);
        prop_assert_eq!(fcs_of(&bits), crc32fast::hash(&octets));
        prop_assert_eq!(fcs_by_long_division(&bits), crc32fast::hash(&octets));
    }

    #[test]
    fn matches_long_division_on_random_bit_strings(
        bits in proptest::collection::vec(0u8..=1, 0..=200),
    ) {
        prop_assert_eq!(fcs_of(&bits), fcs_by_long_division(&bits));
    }
}
