#![cfg(feature = "io")]

mod common;

use cryptopals::repeating_key_xor::{key, key_byte, run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const BYTES: usize = 16_384;
const KEY: &[u8] = b"heron";

fn generated_plaintext() -> Vec<u8> {
    common::prose(5, BYTES)
}

fn csv(rows: &[(u32, u8)]) -> String {
    let mut text = String::from("position,byte\n");
    for (position, byte) in rows {
        text.push_str(&format!("{position},{byte}\n"));
    }
    text
}

fn in_order(bytes: &[u8]) -> Vec<(u32, u8)> {
    bytes
        .iter()
        .enumerate()
        .map(|(position, &byte)| (position as u32, byte))
        .collect()
}

fn encrypted_with_a_cycled_key(key: &[u8], bytes: &[u8]) -> Vec<u8> {
    key.iter()
        .cycle()
        .zip(bytes)
        .map(|(k, byte)| k ^ byte)
        .collect()
}

fn encrypted_rows(rows: &[(u32, u8)]) -> Vec<u8> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "plaintext.csv", &csv(rows));
    cryptopals::block_on(run_in(dir.path()))
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(
        INSTANCE_DIR,
        "plaintext.csv",
        &csv(&in_order(&generated_plaintext())),
    );
}

#[test]
fn key_is_the_documented_one() {
    assert_eq!(key().as_slice(), KEY);
}

#[test]
fn encrypts_the_instance_with_the_key_repeated_along_it() {
    let plaintext = generated_plaintext();
    let found = cryptopals::block_on(run());
    assert_eq!(found.len(), BYTES);
    assert!(found == encrypted_with_a_cycled_key(KEY, &plaintext));
    assert!(found != plaintext);
    assert!(encrypted_rows(&in_order(&found)) == plaintext);
}

#[test]
fn seven_equal_bytes_show_the_key_start_again_after_five() {
    assert_eq!(
        encrypted_rows(&in_order(&[0x61; 7])),
        [0x09, 0x04, 0x13, 0x0e, 0x0f, 0x09, 0x04]
    );
}

#[test]
fn the_position_column_and_not_the_row_order_picks_the_key_byte() {
    assert_eq!(
        encrypted_rows(&[
            (4, 0x61),
            (0, 0x61),
            (7, 0x61),
            (300, 0x61),
            (4_000_000_003, 0x61)
        ]),
        [0x0f, 0x09, 0x13, 0x09, 0x0e]
    );
}

#[test]
fn key_byte_wraps_at_the_key_length() {
    let key = [10, 20, 30];
    let picked: Vec<u8> = (0..8).map(|position| key_byte(&key, position)).collect();
    assert_eq!(picked, [10, 20, 30, 10, 20, 30, 10, 20]);
    assert_eq!(key_byte(&[7], u32::MAX), 7);
}

#[test]
fn an_empty_file_gives_no_bytes() {
    assert!(encrypted_rows(&[]).is_empty());
}

#[test]
fn byte_count_is_n_and_time_is_linear() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "map(...): $n to $n"
        ]
    );
    assert_eq!(report.cardinality, "$n");
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(64, 5))]

    #[test]
    fn matches_the_cycled_key_on_random_messages(
        bytes in proptest::collection::vec(any::<u8>(), 0..=80),
    ) {
        let found = encrypted_rows(&in_order(&bytes));
        prop_assert_eq!(&found, &encrypted_with_a_cycled_key(KEY, &bytes));
        prop_assert_eq!(encrypted_rows(&in_order(&found)), bytes);
    }

    #[test]
    fn key_byte_matches_a_cycled_key_of_any_length(
        key in proptest::collection::vec(any::<u8>(), 1..=12),
        position in 0u32..200,
    ) {
        let cycled = *key.iter().cycle().nth(position as usize).unwrap();
        prop_assert_eq!(key_byte(&key, position), cycled);
    }
}
