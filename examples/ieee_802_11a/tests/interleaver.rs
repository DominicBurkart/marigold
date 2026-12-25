#![cfg(feature = "io")]

mod common;

use std::collections::BTreeSet;
use std::path::Path;

use common::{
    analyze, assert_committed, cases, indexed_rows, instance, random_bits, read_indexed_bits,
};
use ieee_802_11a::block_on;
use ieee_802_11a::interleaver::{
    first_permutation, run, run_in, second_permutation, Bit, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const SYMBOLS: usize = 84;
const BLOCK: usize = 192;
const PER_SUBCARRIER: usize = 4;
const COLUMNS: usize = 16;
const MODES: [(usize, usize); 4] = [(48, 1), (96, 2), (192, 4), (288, 6)];

fn generated_bits() -> Vec<u8> {
    random_bits(54, SYMBOLS * BLOCK)
}

fn numbers(bits: Vec<Bit>) -> Vec<u8> {
    bits.into_iter()
        .map(|bit| match bit {
            Bit::Zero => 0,
            Bit::One => 1,
        })
        .collect()
}

fn last_symbol(bits: &[u8]) -> Vec<u8> {
    let dir = instance(&[("coded.csv", indexed_rows(bits))]);
    let output = block_on(run_in(dir.path()));
    assert_eq!(output.len(), 1);
    numbers(output[0].to_vec())
}

fn interleaved_by_prefixes(bits: &[u8]) -> Vec<u8> {
    assert_eq!(bits.len() % BLOCK, 0);
    (1..=bits.len() / BLOCK)
        .flat_map(|symbols| last_symbol(&bits[..symbols * BLOCK]))
        .collect()
}

fn sources_by_matrix(block: usize, per_subcarrier: usize) -> Vec<usize> {
    let rows = block / COLUMNS;
    let matrix: Vec<Vec<usize>> = (0..rows)
        .map(|row| (0..COLUMNS).map(|column| COLUMNS * row + column).collect())
        .collect();
    let group = (per_subcarrier / 2).max(1);
    let mut sources = Vec::with_capacity(block);
    for column in 0..COLUMNS {
        let read_down: Vec<usize> = matrix.iter().map(|row| row[column]).collect();
        for run in read_down.chunks(group) {
            let mut turned = run.to_vec();
            turned.rotate_left(column % group);
            sources.extend(turned);
        }
    }
    sources
}

fn interleave_by_matrix(bits: &[u8], block: usize, per_subcarrier: usize) -> Vec<u8> {
    assert_eq!(bits.len() % block, 0);
    let sources = sources_by_matrix(block, per_subcarrier);
    bits.chunks(block)
        .flat_map(|symbol| sources.iter().map(|&source| symbol[source]))
        .collect()
}

fn destination(k: usize, block: usize, per_subcarrier: usize) -> usize {
    let i = first_permutation(k as u32, block as u32);
    second_permutation(i, block as u32, per_subcarrier as u32) as usize
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(INSTANCE_DIR, "coded.csv", &indexed_rows(&generated_bits()));
}

#[test]
fn ends_the_instance_with_its_last_symbol_interleaved() {
    let bits = read_indexed_bits(Path::new(INSTANCE_DIR), "coded.csv");
    assert_eq!(bits.len(), 16_128);
    let output = block_on(run());
    assert_eq!(output.len(), 1);
    let expected = interleave_by_matrix(&bits, BLOCK, PER_SUBCARRIER);
    assert_eq!(numbers(output[0].to_vec()), expected[bits.len() - BLOCK..]);
}

#[test]
fn interleaves_every_symbol_of_the_instance_one_prefix_at_a_time() {
    let bits = read_indexed_bits(Path::new(INSTANCE_DIR), "coded.csv");
    let output = interleaved_by_prefixes(&bits);
    assert_eq!(output, interleave_by_matrix(&bits, BLOCK, PER_SUBCARRIER));
    assert_ne!(output, bits);
}

#[test]
fn deinterleaving_the_output_restores_the_bits() {
    let bits = random_bits(57, 3 * BLOCK);
    let output = interleaved_by_prefixes(&bits);
    let sources = sources_by_matrix(BLOCK, PER_SUBCARRIER);
    let mut restored = vec![2u8; output.len()];
    for (position, &bit) in output.iter().enumerate() {
        restored[position / BLOCK * BLOCK + sources[position % BLOCK]] = bit;
    }
    assert_eq!(restored, bits);
}

#[test]
fn both_permutations_agree_with_the_matrix_for_every_mode() {
    for (block, per_subcarrier) in MODES {
        let sources = sources_by_matrix(block, per_subcarrier);
        for k in 0..block {
            assert_eq!(
                sources[destination(k, block, per_subcarrier)],
                k,
                "bit {k} of a block of {block}"
            );
        }
    }
}

#[test]
fn each_permutation_is_one_to_one_for_every_mode() {
    for (block, per_subcarrier) in MODES {
        let block = block as u32;
        let after_first: BTreeSet<u32> = (0..block).map(|k| first_permutation(k, block)).collect();
        let after_second: BTreeSet<u32> = (0..block)
            .map(|i| second_permutation(i, block, per_subcarrier as u32))
            .collect();
        let whole: BTreeSet<u32> = (0..block).collect();
        assert_eq!(after_first, whole);
        assert_eq!(after_second, whole);
    }
}

#[test]
fn neighbouring_coded_bits_go_to_subcarriers_that_are_not_neighbours() {
    for (block, per_subcarrier) in MODES {
        for k in 0..block - 1 {
            let here = destination(k, block, per_subcarrier) / per_subcarrier;
            let next = destination(k + 1, block, per_subcarrier) / per_subcarrier;
            assert!(here.abs_diff(next) > 1, "bits {k} and {} of {block}", k + 1);
        }
    }
}

#[test]
fn neighbouring_coded_bits_take_turns_at_each_significance() {
    for (block, per_subcarrier) in MODES {
        let levels = (per_subcarrier / 2).max(1);
        for k in 0..block - 1 {
            let here = destination(k, block, per_subcarrier) % levels;
            let next = destination(k + 1, block, per_subcarrier) % levels;
            if k % COLUMNS == COLUMNS - 1 {
                continue;
            }
            assert_eq!(next, (here + levels - 1) % levels, "bits {k} of {block}");
        }
    }
}

#[test]
fn an_empty_file_leaves_the_empty_symbol() {
    assert_eq!(last_symbol(&[]), [0; BLOCK]);
}

#[test]
#[should_panic]
fn a_value_that_is_not_a_bit_is_rejected() {
    let dir = instance(&[("coded.csv", "index,value\n0,1\n1,2\n".to_string())]);
    block_on(run_in(dir.path()));
}

#[test]
fn returns_one_symbol_where_n_interleaved_bits_are_wanted_gap_issue_502() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
}

#[test]
fn charges_one_unit_for_a_step_that_copies_the_whole_symbol_gap_issue_416() {
    let report = analyze(SOURCE);
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.exact_time, "O(2n)");
    let output = block_on(run());
    assert_eq!(std::mem::size_of_val(&output[0]), BLOCK);
}

#[test]
fn reports_constant_space_for_a_buffer_of_one_symbol_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

#[test]
fn does_not_notice_a_short_last_symbol_gap_issue_502() {
    let bits = random_bits(56, BLOCK + 5);
    let output = last_symbol(&bits);
    let first = interleave_by_matrix(&bits[..BLOCK], BLOCK, PER_SUBCARRIER);
    let late: Vec<usize> = (0..5)
        .map(|k| destination(k, BLOCK, PER_SUBCARRIER))
        .collect();
    for position in 0..BLOCK {
        match late.iter().position(|&place| place == position) {
            Some(k) => assert_eq!(output[position], bits[BLOCK + k]),
            None => assert_eq!(output[position], first[position]),
        }
    }
}

proptest! {
    #![proptest_config(cases(32))]

    #[test]
    fn matches_the_matrix_on_random_files_of_whole_symbols(
        symbols in 1usize..=3,
        seed in any::<u64>(),
    ) {
        let bits = random_bits(seed, symbols * BLOCK);
        prop_assert_eq!(
            interleaved_by_prefixes(&bits),
            interleave_by_matrix(&bits, BLOCK, PER_SUBCARRIER)
        );
    }
}
