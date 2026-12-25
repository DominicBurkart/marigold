#![cfg(feature = "io")]

mod common;

use cryptopals::pkcs7_padding::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const BLOCK: usize = 16;
const WHOLE_BLOCKS: usize = 1_000;
const TAIL: usize = 11;

fn generated_message() -> Vec<u8> {
    common::prose(5652, BLOCK * WHOLE_BLOCKS + TAIL)
}

fn csv(message: &[u8]) -> String {
    let mut text = String::from("byte\n");
    for byte in message {
        text.push_str(&format!("{byte}\n"));
    }
    text
}

fn padded_as_one_message(message: &[u8]) -> Vec<u8> {
    let count = BLOCK - message.len() % BLOCK;
    let mut padded = message.to_vec();
    padded.resize(message.len() + count, count as u8);
    padded
}

fn unpadded(padded: &[u8]) -> Option<Vec<u8>> {
    let &count = padded.last()?;
    let count = count as usize;
    if count == 0 || count > BLOCK || count > padded.len() || !padded.len().is_multiple_of(BLOCK) {
        return None;
    }
    let (message, padding) = padded.split_at(padded.len() - count);
    padding
        .iter()
        .all(|&byte| byte as usize == count)
        .then(|| message.to_vec())
}

fn last_block_of_file(file: &str) -> [u8; 16] {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "message.csv", file);
    let blocks = cryptopals::block_on(run_in(dir.path()));
    assert_eq!(blocks.len(), 1);
    blocks[0]
}

fn padded(message: &[u8]) -> Vec<u8> {
    let whole = message.len() - message.len() % BLOCK;
    let mut padded = message[..whole].to_vec();
    padded.extend_from_slice(&last_block_of_file(&csv(message)));
    padded
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "message.csv", &csv(&generated_message()));
}

#[test]
fn returns_the_last_block_of_the_padded_instance() {
    let message = generated_message();
    assert_eq!(message.len(), 16_011);
    let blocks = cryptopals::block_on(run());
    assert_eq!(blocks.len(), 1);
    let expected = padded_as_one_message(&message);
    assert_eq!(blocks[0][..], expected[expected.len() - BLOCK..]);
    assert_eq!(blocks[0][..TAIL], message[message.len() - TAIL..]);
    assert_eq!(blocks[0][TAIL..], [5; 5]);
}

#[test]
fn nine_octets_get_seven_octets_of_value_seven() {
    assert_eq!(
        last_block_of_file(&csv(b"tide out.")),
        *b"tide out.\x07\x07\x07\x07\x07\x07\x07",
        "RFC 5652, section 6.3"
    );
}

#[test]
fn every_tail_length_gets_sixteen_minus_length_octets_of_that_value() {
    for whole_blocks in 0..3 {
        for length in 0..BLOCK {
            let message: Vec<u8> = (0..(BLOCK * whole_blocks + length) as u8)
                .map(|i| 0x60 + i)
                .collect();
            let found = last_block_of_file(&csv(&message));
            let tail = &message[BLOCK * whole_blocks..];
            assert_eq!(found[..length], tail[..], "{whole_blocks} {length}");
            assert_eq!(
                found[length..],
                vec![(BLOCK - length) as u8; BLOCK - length][..],
                "{whole_blocks} {length}"
            );
        }
    }
}

#[test]
fn the_program_adds_a_block_of_sixteens_to_a_whole_number_of_blocks() {
    let one: Vec<u8> = (0..16).collect();
    let two: Vec<u8> = (0..32).collect();
    assert!(!csv(&one).contains("\"\""));
    assert_eq!(csv(&one).lines().count(), 17);
    assert_eq!(last_block_of_file(&csv(&one)), [16; 16]);
    assert_eq!(last_block_of_file(&csv(&two)), [16; 16]);
    assert_eq!(padded(&two).len(), 48);
}

#[test]
fn the_program_pads_an_empty_file_to_one_block_of_sixteens() {
    assert_eq!(last_block_of_file("byte\n"), [16; 16]);
}

#[test]
fn octets_of_any_value_are_kept_in_order() {
    let message = [0, 255, 16, 1, 128];
    let mut expected = [11; 16];
    expected[..5].copy_from_slice(&message);
    assert_eq!(last_block_of_file(&csv(&message)), expected);
}

#[test]
fn the_unpadding_check_refuses_malformed_padding() {
    let block = |last: &[u8]| {
        let mut bytes = vec![0x41; BLOCK - last.len()];
        bytes.extend_from_slice(last);
        bytes
    };
    assert_eq!(unpadded(&block(&[1])), Some(vec![0x41; 15]));
    assert_eq!(unpadded(&[16; 16]), Some(vec![]));
    assert_eq!(unpadded(&block(&[0])), None);
    assert_eq!(unpadded(&block(&[17])), None);
    assert_eq!(unpadded(&block(&[2, 3, 3])), None);
    assert_eq!(unpadded(&[1; 15]), None);
    assert_eq!(unpadded(&[]), None);
}

#[test]
#[should_panic(expected = "InvalidDigit")]
fn a_row_that_is_not_a_number_is_refused() {
    last_block_of_file("byte\nff\n");
}

#[test]
#[should_panic(expected = "PosOverflow")]
fn a_value_past_255_is_refused() {
    last_block_of_file("byte\n256\n");
}

#[test]
fn one_block_comes_out_of_n_octets_where_padding_emits_them_all_gap_issue_502() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "fold(...): 1 to 1",
            "map(...): 1 to 1"
        ]
    );
    assert_eq!(report.cardinality, "1");
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(64, 5652))]

    #[test]
    fn matches_padding_the_message_in_one_piece(
        message in proptest::collection::vec(any::<u8>(), 0..=70),
    ) {
        let found = padded(&message);
        prop_assert_eq!(&found, &padded_as_one_message(&message));
        prop_assert_eq!(unpadded(&found), Some(message));
    }
}
