#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{
    analyze, assert_committed, bit_rows, cases, instance, random_bits, read_bits, SplitMix64,
};
use ieee_802_11a::block_on;
use ieee_802_11a::convolutional_encoder::{
    run, run_in, shift_and_encode, Bit, Encoder, ScrambledBit, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const BITS: usize = 12_096;
const TAIL: usize = 6;
const X_DELAYS: [usize; 5] = [0, 2, 3, 5, 6];
const Y_DELAYS: [usize; 5] = [0, 1, 2, 3, 6];

fn generated_bits() -> Vec<u8> {
    let mut bits = random_bits(53, BITS - TAIL);
    bits.extend([0; TAIL]);
    bits
}

fn number(bit: Bit) -> u8 {
    match bit {
        Bit::Zero => 0,
        Bit::One => 1,
    }
}

fn final_state(bits: &[u8]) -> Encoder {
    let dir = instance(&[("bits.csv", bit_rows(bits))]);
    let output = block_on(run_in(dir.path()));
    assert_eq!(output.len(), 1);
    output[0]
}

fn encoded_by_prefixes(bits: &[u8]) -> (Vec<u8>, Vec<u8>) {
    (1..=bits.len())
        .map(|length| {
            let state = final_state(&bits[..length]);
            (number(state.x), number(state.y))
        })
        .unzip()
}

fn product(bits: &[u8], delays: &[usize]) -> Vec<u8> {
    let longest = delays.iter().max().copied().unwrap_or(0);
    let mut coefficients = vec![0u8; bits.len() + longest];
    for (place, _) in bits.iter().enumerate().filter(|(_, &bit)| bit == 1) {
        for delay in delays {
            coefficients[place + delay] ^= 1;
        }
    }
    coefficients
}

fn encode_by_multiplication(bits: &[u8]) -> (Vec<u8>, Vec<u8>) {
    let mut x = product(bits, &X_DELAYS);
    let mut y = product(bits, &Y_DELAYS);
    x.truncate(bits.len());
    y.truncate(bits.len());
    (x, y)
}

fn register_by_history(bits: &[u8]) -> u8 {
    (1..=TAIL).fold(0, |register, age| {
        let bit = if age <= bits.len() {
            bits[bits.len() - age]
        } else {
            0
        };
        (register << 1) | bit
    })
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(INSTANCE_DIR, "bits.csv", &bit_rows(&generated_bits()));
}

#[test]
fn ends_the_instance_with_the_last_pair_the_multiplication_gives() {
    let bits = read_bits(Path::new(INSTANCE_DIR), "bits.csv");
    assert_eq!(bits.len(), 12_096);
    let (x, y) = encode_by_multiplication(&bits);
    let output = block_on(run());
    assert_eq!(output.len(), 1);
    assert_eq!(number(output[0].x), x[bits.len() - 1]);
    assert_eq!(number(output[0].y), y[bits.len() - 1]);
}

#[test]
fn a_tail_of_six_zeros_clears_the_register() {
    let bits = read_bits(Path::new(INSTANCE_DIR), "bits.csv");
    assert_eq!(bits[bits.len() - TAIL..], [0; TAIL]);
    assert_eq!(block_on(run())[0].register, 0);
    assert_ne!(final_state(&bits[..bits.len() - TAIL]).register, 0);
    let ones = [1; 9];
    assert_ne!(final_state(&ones).register, 0);
    let mut terminated = ones.to_vec();
    terminated.extend([0; TAIL - 1]);
    assert_ne!(final_state(&terminated).register, 0);
    terminated.push(0);
    assert_eq!(final_state(&terminated).register, 0);
}

#[test]
fn encodes_prefixes_of_the_instance_as_the_multiplication_does() {
    let bits = read_bits(Path::new(INSTANCE_DIR), "bits.csv");
    let (x, y) = encode_by_multiplication(&bits);
    let mut generator = SplitMix64::new(54);
    for _ in 0..48 {
        let length = 1 + generator.below(bits.len() as u64) as usize;
        let state = final_state(&bits[..length]);
        assert_eq!(number(state.x), x[length - 1], "{length}");
        assert_eq!(number(state.y), y[length - 1], "{length}");
        assert_eq!(
            state.register,
            register_by_history(&bits[..length]),
            "{length}"
        );
    }
}

#[test]
fn a_single_one_reads_out_both_generators_from_their_leading_digit() {
    let (x, y) = encoded_by_prefixes(&[1, 0, 0, 0, 0, 0, 0, 0]);
    assert_eq!(x, [1, 0, 1, 1, 0, 1, 1, 0]);
    assert_eq!(y, [1, 1, 1, 1, 0, 0, 1, 0]);
    let digits = |octal: u32| -> Vec<u8> {
        (0..7)
            .rev()
            .map(|place| ((octal >> place) & 1) as u8)
            .collect()
    };
    assert_eq!(x[..7], digits(0o133));
    assert_eq!(y[..7], digits(0o171));
}

fn branch(register: u8, bit: Bit) -> (u8, u32) {
    let before = Encoder {
        register,
        x: Bit::Zero,
        y: Bit::Zero,
    };
    let after = shift_and_encode(before, ScrambledBit { value: bit });
    (
        after.register,
        u32::from(number(after.x)) + u32::from(number(after.y)),
    )
}

#[test]
fn the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten() {
    let mut lightest = [u32::MAX; 64];
    let (first, weight) = branch(0, Bit::One);
    lightest[first as usize] = weight;
    let mut free_distance = u32::MAX;
    for _ in 0..64 {
        for register in 1..64u8 {
            let so_far = lightest[register as usize];
            if so_far == u32::MAX {
                continue;
            }
            for bit in [Bit::Zero, Bit::One] {
                let (next, weight) = branch(register, bit);
                if next == 0 {
                    free_distance = free_distance.min(so_far + weight);
                } else {
                    let known = &mut lightest[next as usize];
                    *known = (*known).min(so_far + weight);
                }
            }
        }
    }
    assert_eq!(free_distance, 10);
}

#[test]
fn an_empty_file_leaves_the_zero_state() {
    let state = final_state(&[]);
    assert_eq!(
        (state.register, number(state.x), number(state.y)),
        (0, 0, 0)
    );
}

#[test]
#[should_panic]
fn a_value_that_is_not_a_bit_is_rejected() {
    let dir = instance(&[("bits.csv", "value\n1\n2\n0\n".to_string())]);
    block_on(run_in(dir.path()));
}

#[test]
fn returns_one_final_state_where_2n_coded_bits_are_wanted_gap_issue_502() {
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
    #![proptest_config(cases(24))]

    #[test]
    fn encodes_every_prefix_of_random_files_as_the_multiplication_does(
        bits in proptest::collection::vec(0u8..=1, 1..=64),
    ) {
        prop_assert_eq!(encoded_by_prefixes(&bits), encode_by_multiplication(&bits));
        prop_assert_eq!(final_state(&bits).register, register_by_history(&bits));
    }

    #[test]
    fn the_two_outputs_of_a_terminated_file_satisfy_the_parity_check(
        data in proptest::collection::vec(0u8..=1, 1..=48),
    ) {
        let mut bits = data.clone();
        bits.extend([0; TAIL]);
        let (x, y) = encoded_by_prefixes(&bits);
        prop_assert_eq!(product(&x, &Y_DELAYS), product(&y, &X_DELAYS));
    }
}
