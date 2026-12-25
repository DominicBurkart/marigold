#![cfg(feature = "io")]

mod common;

use cryptopals::break_repeating_key_xor::{
    add_distance, no_distances, run, run_in, Distance, KeySize, INSTANCE_DIR, SOURCE,
};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const BYTES: usize = 3_200;
const KEY: &[u8] = b"low tide at seven";
const SMALLEST: usize = 2;
const LARGEST: usize = 40;

fn encrypted(key: &[u8], plaintext: &[u8]) -> Vec<u8> {
    key.iter()
        .cycle()
        .zip(plaintext)
        .map(|(k, byte)| k ^ byte)
        .collect()
}

fn generated_ciphertext() -> Vec<u8> {
    encrypted(KEY, &common::prose(6, BYTES))
}

fn csv(ciphertext: &[u8]) -> String {
    let mut text = String::from("size,first,second\n");
    for size in SMALLEST..=LARGEST {
        let blocks: Vec<&[u8]> = ciphertext.chunks_exact(size).collect();
        for pair in blocks.windows(2) {
            text.push_str(&format!(
                "{size},{},{}\n",
                common::hex(pair[0]),
                common::hex(pair[1])
            ));
        }
    }
    text
}

fn key_size_in(file: &str) -> Vec<KeySize> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "block_pairs.csv", file);
    cryptopals::block_on(run_in(dir.path()))
}

fn found(size: u32, bits: u32, bytes: u32) -> KeySize {
    KeySize {
        found: true,
        size,
        bits,
        bytes,
    }
}

fn coincidence(ciphertext: &[u8], size: usize) -> f64 {
    let mut same = 0u64;
    let mut pairs = 0u64;
    for column in 0..size {
        let mut counts = [0u64; 256];
        for &byte in ciphertext.iter().skip(column).step_by(size) {
            counts[byte as usize] += 1;
        }
        let total: u64 = counts.iter().sum();
        same += counts
            .iter()
            .map(|count| count * count.saturating_sub(1))
            .sum::<u64>();
        pairs += total * total.saturating_sub(1);
    }
    same as f64 / pairs as f64
}

fn key_size_by_index_of_coincidence(ciphertext: &[u8]) -> u32 {
    let best = (SMALLEST..=LARGEST)
        .map(|size| coincidence(ciphertext, size))
        .fold(0.0, f64::max);
    (SMALLEST..=LARGEST)
        .find(|&size| coincidence(ciphertext, size) >= 0.75 * best)
        .unwrap() as u32
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(
        INSTANCE_DIR,
        "block_pairs.csv",
        &csv(&generated_ciphertext()),
    );
}

#[test]
fn pushes_at_least_ten_thousand_block_pairs() {
    assert_eq!(csv(&generated_ciphertext()).lines().count() - 1, 10_440);
}

#[test]
fn finds_the_length_of_the_key_of_the_instance() {
    assert_eq!(KEY.len(), 17);
    let sizes = cryptopals::block_on(run());
    assert_eq!(sizes.len(), 1);
    assert!(sizes[0].found);
    assert_eq!(sizes[0].size, 17);
    assert_eq!(sizes[0].bytes, 17 * (BYTES as u32 / 17 - 1));
}

#[test]
fn the_index_of_coincidence_finds_the_same_length() {
    assert_eq!(
        key_size_by_index_of_coincidence(&generated_ciphertext()),
        17
    );
}

#[test]
fn distance_counts_the_bits_in_which_two_blocks_differ() {
    let one = |first: &[u8], second: &[u8]| {
        key_size_in(&format!(
            "size,first,second\n{},{},{}\n",
            first.len(),
            common::hex(first),
            common::hex(second).to_uppercase()
        ))
    };
    assert_eq!(one(b"ab", b"ab"), [found(2, 0, 2)]);
    assert_eq!(one(&[0x00, 0xff], &[0xff, 0x00]), [found(2, 16, 2)]);
    assert_eq!(one(b"tide", b"tidy"), [found(4, 3, 4)]);
    assert_eq!(
        one(&[0b1010_0000, 1, 2], &[0b0000_0101, 1, 3]),
        [found(3, 5, 3)]
    );
}

#[test]
fn distances_of_one_size_are_added_and_the_least_per_octet_wins() {
    let rows = "size,first,second\n\
                2,0000,00ff\n\
                3,000000,000001\n\
                2,0000,0000\n\
                3,000000,000003\n";
    assert_eq!(key_size_in(rows), [found(3, 3, 6)]);
    let other_order = "size,first,second\n\
                       3,000000,000003\n\
                       2,0000,0000\n\
                       2,0000,00ff\n\
                       3,000000,000001\n";
    assert_eq!(key_size_in(other_order), [found(3, 3, 6)]);
}

#[test]
fn the_smallest_size_within_a_sixteenth_of_the_least_distance_is_chosen() {
    let pair = |size: usize, bits: usize| {
        let second: String = (0..size)
            .map(|i| if i < bits / 8 { "ff" } else { "00" })
            .collect();
        format!("{size},{},{second}\n", "00".repeat(size))
    };
    let near = format!("size,first,second\n{}{}", pair(16, 16), pair(32, 32));
    assert_eq!(key_size_in(&near), [found(16, 16, 16)]);
    let just_inside = format!("size,first,second\n{}{}", pair(16, 64), pair(34, 128));
    assert_eq!(key_size_in(&just_inside), [found(16, 64, 16)]);
    let just_outside = format!("size,first,second\n{}{}", pair(15, 64), pair(34, 136));
    assert_eq!(key_size_in(&just_outside), [found(34, 136, 34)]);
    let equal = format!("size,first,second\n{}{}", pair(30, 80), pair(15, 40));
    assert_eq!(key_size_in(&equal), [found(15, 40, 15)]);
}

#[test]
fn an_empty_file_reports_that_nothing_was_found() {
    assert_eq!(
        key_size_in("size,first,second\n"),
        [KeySize {
            found: false,
            size: 0,
            bits: 0,
            bytes: 0
        }]
    );
}

#[test]
#[should_panic(expected = "both blocks hold as many octets as the key size")]
fn a_size_past_forty_cannot_hold_its_blocks_and_is_refused() {
    key_size_in("size,first,second\n41,00,00\n");
}

#[test]
#[should_panic(expected = "a key size is from 2 to 40")]
fn a_distance_for_size_forty_one_is_refused_before_it_indexes_the_totals() {
    add_distance(
        no_distances(),
        Distance {
            size: 41,
            bits: 0,
            bytes: 41,
        },
    );
}

#[test]
#[should_panic(expected = "a key size is from 2 to 40")]
fn a_size_of_one_is_refused() {
    key_size_in("size,first,second\n1,00,00\n");
}

#[test]
#[should_panic(expected = "both blocks hold as many octets as the key size")]
fn a_block_shorter_than_its_size_is_refused() {
    key_size_in("size,first,second\n3,0000,0000\n");
}

#[test]
#[should_panic(expected = "both blocks hold as many octets as the key size")]
fn blocks_of_different_lengths_are_refused() {
    key_size_in("size,first,second\n2,0000,000000\n");
}

#[test]
#[should_panic(expected = "not a hexadecimal digit")]
fn a_letter_past_f_is_refused() {
    key_size_in("size,first,second\n2,00g0,0000\n");
}

#[test]
fn forty_one_totals_are_reported_as_constant_space_gap_issue_501() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "map(...): $n to $n",
            "fold(...): 1 to 1",
            "map(...): 1 to 1"
        ]
    );
    assert_eq!(report.cardinality, "1");
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
    assert_eq!(report.exact_space, "O(4)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(16, 6))]

    #[test]
    fn finds_random_key_lengths_as_the_index_of_coincidence_does(
        seed in 0u64..1_000_000,
        key in proptest::collection::vec(any::<u8>(), 2..=13),
    ) {
        let ciphertext = encrypted(&key, &common::prose(seed, 1_600));
        let sizes = key_size_in(&csv(&ciphertext));
        prop_assert_eq!(sizes.len(), 1);
        prop_assert_eq!(sizes[0].size as usize, key.len());
        prop_assert_eq!(key_size_by_index_of_coincidence(&ciphertext) as usize, key.len());
    }
}
