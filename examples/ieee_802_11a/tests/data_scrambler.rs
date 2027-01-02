#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{
    analyze, assert_committed, bit_rows, cases, instance, random_bits, read_bits, SplitMix64,
};
use ieee_802_11a::block_on;
use ieee_802_11a::data_scrambler::{
    run, run_in, shift_and_xor, Bit, DataBit, Scrambler, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const BITS: usize = 12_096;
const SEED_DIGITS: [u8; 7] = [1, 1, 1, 1, 0, 0, 1];
const PERIOD: usize = 127;

fn generated_bits() -> Vec<u8> {
    random_bits(52, BITS)
}

fn number(bit: Bit) -> u8 {
    match bit {
        Bit::Zero => 0,
        Bit::One => 1,
    }
}

fn final_state(bits: &[u8]) -> Scrambler {
    let dir = instance(&[("bits.csv", bit_rows(bits))]);
    let output = block_on(run_in(dir.path()));
    assert_eq!(output.len(), 1);
    output[0]
}

fn scrambled_by_prefixes(bits: &[u8]) -> Vec<u8> {
    (1..=bits.len())
        .map(|length| number(final_state(&bits[..length]).scrambled))
        .collect()
}

fn digits_then_sequence(length: usize) -> Vec<u8> {
    let mut sequence = SEED_DIGITS.to_vec();
    for place in 7..7 + length {
        sequence.push(sequence[place - 7] ^ sequence[place - 4]);
    }
    sequence
}

fn scramble_by_recurrence(bits: &[u8]) -> Vec<u8> {
    let sequence = digits_then_sequence(bits.len());
    bits.iter()
        .zip(&sequence[7..])
        .map(|(bit, mask)| bit ^ mask)
        .collect()
}

fn register_by_recurrence(steps: usize) -> u8 {
    digits_then_sequence(steps)[steps..]
        .iter()
        .fold(0, |register, digit| (register << 1) | digit)
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(INSTANCE_DIR, "bits.csv", &bit_rows(&generated_bits()));
}

#[test]
fn ends_the_instance_in_the_state_the_recurrence_gives() {
    let bits = read_bits(Path::new(INSTANCE_DIR), "bits.csv");
    assert_eq!(bits.len(), 12_096);
    let output = block_on(run());
    assert_eq!(output.len(), 1);
    assert_eq!(output[0].register, register_by_recurrence(bits.len()));
    assert_eq!(
        number(output[0].scrambled),
        *scramble_by_recurrence(&bits).last().unwrap()
    );
}

#[test]
fn scrambles_prefixes_of_the_instance_as_the_recurrence_does() {
    let bits = read_bits(Path::new(INSTANCE_DIR), "bits.csv");
    let expected = scramble_by_recurrence(&bits);
    let mut generator = SplitMix64::new(53);
    for _ in 0..48 {
        let length = 1 + generator.below(bits.len() as u64) as usize;
        let state = final_state(&bits[..length]);
        assert_eq!(number(state.scrambled), expected[length - 1], "{length}");
        assert_eq!(state.register, register_by_recurrence(length), "{length}");
    }
}

#[test]
fn an_empty_file_leaves_the_seed_in_the_register() {
    let state = final_state(&[]);
    assert_eq!(state.register, 0b111_1001);
    assert_eq!(state.scrambled, Bit::Zero);
    assert_eq!(register_by_recurrence(0), 0b111_1001);
}

#[test]
fn every_non_zero_register_returns_to_itself_after_127_steps_and_not_sooner() {
    let zero = DataBit { value: Bit::Zero };
    for start in 1..=127u8 {
        let mut state = Scrambler {
            register: start,
            scrambled: Bit::Zero,
        };
        for step in 1..=PERIOD {
            state = shift_and_xor(state, zero);
            assert_eq!(state.register == start, step == PERIOD, "{start} {step}");
        }
    }
    let stuck = Scrambler {
        register: 0,
        scrambled: Bit::Zero,
    };
    assert_eq!(shift_and_xor(stuck, zero).register, 0);
}

#[test]
fn the_sequence_repeats_after_127_bits_and_not_sooner() {
    let sequence = scrambled_by_prefixes(&[0; 2 * PERIOD]);
    assert_eq!(sequence[..PERIOD], sequence[PERIOD..]);
    assert_eq!(sequence.iter().filter(|&&bit| bit == 1).count(), 2 * 64);
    for shift in 1..PERIOD {
        assert_ne!(
            sequence[..PERIOD],
            sequence[shift..shift + PERIOD],
            "{shift}"
        );
    }
    assert_eq!(final_state(&[0; PERIOD]).register, 0b111_1001);
}

#[test]
fn scrambling_twice_restores_the_bits() {
    let bits = random_bits(54, 300);
    let once = scrambled_by_prefixes(&bits);
    assert_ne!(once, bits);
    assert_eq!(scrambled_by_prefixes(&once), bits);
}

#[test]
#[should_panic]
fn a_value_that_is_not_a_bit_is_rejected() {
    let dir = instance(&[("bits.csv", "value\n1\n2\n0\n".to_string())]);
    block_on(run_in(dir.path()));
}

#[test]
fn returns_one_final_state_where_n_scrambled_bits_are_wanted_gap_issue_502() {
    let report = analyze(SOURCE);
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
    #![proptest_config(cases(12))]

    #[test]
    fn scrambles_every_prefix_of_random_files_as_the_recurrence_does(
        bits in proptest::collection::vec(0u8..=1, 1..=160),
    ) {
        prop_assert_eq!(scrambled_by_prefixes(&bits), scramble_by_recurrence(&bits));
        prop_assert_eq!(final_state(&bits).register, register_by_recurrence(bits.len()));
    }
}
