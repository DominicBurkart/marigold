#![cfg(feature = "io")]

mod common;

use std::collections::HashSet;

use cryptopals::detect_aes_in_ecb_mode::{block_value, run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const LINES: u32 = 60;
const BLOCKS_PER_LINE: usize = 10;
const ECB_LINE: u32 = 37;
const KEY: [u8; 16] = [
    0x2b, 0x7e, 0x15, 0x16, 0x28, 0xae, 0xd2, 0xa6, 0xab, 0xf7, 0x15, 0x88, 0x09, 0xcf, 0x4f, 0x3c,
];

type Row = (u32, [u8; 16]);

fn plaintext_with_a_repeated_block(line: u32) -> Vec<[u8; 16]> {
    let mut blocks =
        common::blocks_of(&common::prose(3800 + u64::from(line), 16 * BLOCKS_PER_LINE));
    blocks[7] = blocks[2];
    blocks
}

fn generated_rows() -> Vec<Row> {
    let cipher = common::Cipher::new(KEY);
    let mut random = common::Lcg::new(38);
    let mut rows = Vec::new();
    for line in 0..LINES {
        let plaintext = plaintext_with_a_repeated_block(line);
        let iv = random.block();
        let ciphertext = if line == ECB_LINE {
            cipher.ecb_encrypt(&plaintext)
        } else {
            cipher.cbc_encrypt(iv, &plaintext)
        };
        rows.extend(ciphertext.into_iter().map(|block| (line, block)));
    }
    rows
}

fn csv(rows: &[Row]) -> String {
    let mut text = String::from("line,hex\n");
    for (line, block) in rows {
        text.push_str(&format!("{line},{}\n", common::hex(block)));
    }
    text
}

fn lowest_line_with_a_block_seen_before(rows: &[Row]) -> Vec<u32> {
    let mut seen = HashSet::new();
    rows.iter()
        .filter(|&&row| !seen.insert(row))
        .map(|&(line, _)| line)
        .min()
        .into_iter()
        .collect()
}

fn found_in(file: &str) -> Vec<u32> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "blocks.csv", file);
    cryptopals::block_on(run_in(dir.path()))
}

fn pairs(rows: usize) -> usize {
    rows * (rows - 1) / 2
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "blocks.csv", &csv(&generated_rows()));
}

#[test]
fn every_line_encrypts_a_plaintext_that_repeats_a_block() {
    for line in 0..LINES {
        let plaintext = plaintext_with_a_repeated_block(line);
        let distinct: HashSet<[u8; 16]> = plaintext.iter().copied().collect();
        assert_eq!(distinct.len(), BLOCKS_PER_LINE - 1, "line {line}");
    }
}

#[test]
fn finds_the_one_line_encrypted_in_ecb_mode() {
    let rows = generated_rows();
    assert_eq!(lowest_line_with_a_block_seen_before(&rows), [ECB_LINE]);
    assert_eq!(cryptopals::block_on(run()), [ECB_LINE]);
}

#[test]
fn pushes_at_least_ten_thousand_pairs() {
    let rows = generated_rows().len();
    assert_eq!(rows, 600);
    assert_eq!(pairs(rows), 179_700);
}

#[test]
fn a_block_shared_by_two_lines_is_not_a_repeat() {
    let shared = "000102030405060708090a0b0c0d0e0f";
    let other = "ffeeddccbbaa99887766554433221100";
    assert_eq!(
        found_in(&format!(
            "line,hex\n0,{shared}\n0,{other}\n1,{shared}\n1,{other}\n"
        )),
        [] as [u32; 0]
    );
}

#[test]
fn the_lowest_of_several_repeating_lines_is_returned() {
    let a = "000102030405060708090a0b0c0d0e0f";
    let b = "ffeeddccbbaa99887766554433221100";
    assert_eq!(
        found_in(&format!(
            "line,hex\n9,{a}\n9,{b}\n4,{a}\n9,{a}\n4,{b}\n4,{b}\n7,{a}\n"
        )),
        [4]
    );
}

#[test]
fn blocks_that_differ_in_one_bit_are_not_a_repeat() {
    let a = "000102030405060708090a0b0c0d0e0f";
    let first_bit = "800102030405060708090a0b0c0d0e0f";
    let last_bit = "000102030405060708090a0b0c0d0e0e";
    assert_eq!(
        found_in(&format!("line,hex\n0,{a}\n0,{first_bit}\n0,{last_bit}\n")),
        [] as [u32; 0]
    );
}

#[test]
fn the_same_block_in_either_case_is_a_repeat() {
    assert_eq!(
        found_in(
            "line,hex\n3,000102030405060708090a0b0c0d0e0f\n3,000102030405060708090A0B0C0D0E0F\n"
        ),
        [3]
    );
}

#[test]
fn a_block_is_read_as_a_big_endian_number() {
    assert_eq!(
        block_value("000102030405060708090a0b0c0d0e0f"),
        u128::from_be_bytes(std::array::from_fn(|i| i as u8))
    );
    assert_eq!(block_value("ffffffffffffffffffffffffffffffff"), u128::MAX);
}

#[test]
#[should_panic(expected = "a block is 32 hexadecimal digits")]
fn a_short_block_is_refused() {
    found_in("line,hex\n0,0001\n");
}

#[test]
#[should_panic(expected = "not a hexadecimal digit")]
fn a_block_with_a_letter_past_f_is_refused() {
    found_in("line,hex\n0,g00102030405060708090a0b0c0d0e0f\n");
}

#[test]
fn an_empty_file_and_a_single_block_have_no_pairs() {
    assert_eq!(found_in("line,hex\n"), [] as [u32; 0]);
    assert_eq!(
        found_in("line,hex\n0,000102030405060708090a0b0c0d0e0f\n"),
        [] as [u32; 0]
    );
}

#[test]
fn all_pairs_are_n_choose_2_where_a_fold_per_key_is_linear_gap_issue_502() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "map(...): $n to $n",
            "combinations(2): C($n, 2) to C($n, 2)",
            "filter(...): 0 to C($n, 2)",
            "map(...): 0 to C($n, 2)",
            "keep_first_n(1, ...): 0 to min(C($n, 2), 1)"
        ]
    );
    assert_eq!(report.time_class, ComplexityClass::OCombinatorial(2));
    assert_eq!(report.space_class, ComplexityClass::ON);
    assert!(report.collects_input);
}

fn small_block() -> impl Strategy<Value = [u8; 16]> {
    (0u8..6).prop_map(|value| [value; 16])
}

proptest! {
    #![proptest_config(common::seeded(64, 38))]

    #[test]
    fn matches_a_hash_set_scan_on_random_files(
        rows in proptest::collection::vec((0u32..5, small_block()), 0..=14),
    ) {
        prop_assert_eq!(found_in(&csv(&rows)), lowest_line_with_a_block_seen_before(&rows));
    }
}
