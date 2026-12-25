#![cfg(feature = "io")]

mod common;

use cryptopals::fixed_xor::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const BYTES: usize = 16_384;

fn generated_buffers() -> (Vec<u8>, Vec<u8>) {
    (common::prose(2, BYTES), common::Lcg::new(2).bytes(BYTES))
}

fn csv(left: &[u8], right: &[u8]) -> String {
    assert_eq!(left.len(), right.len());
    let mut text = String::from("left,right\n");
    for (a, b) in left.iter().zip(right) {
        text.push_str(&format!("{a},{b}\n"));
    }
    text
}

fn combined_sixteen_bytes_at_a_time(left: &[u8], right: &[u8]) -> Vec<u8> {
    let word = |bytes: &[u8]| {
        let mut padded = [0u8; 16];
        padded[..bytes.len()].copy_from_slice(bytes);
        u128::from_le_bytes(padded)
    };
    left.chunks(16)
        .zip(right.chunks(16))
        .flat_map(|(a, b)| (word(a) ^ word(b)).to_le_bytes()[..a.len()].to_vec())
        .collect()
}

fn combined(left: &[u8], right: &[u8]) -> Vec<u8> {
    combined_file(&csv(left, right))
}

fn combined_file(file: &str) -> Vec<u8> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "pairs.csv", file);
    cryptopals::block_on(run_in(dir.path()))
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    let (left, right) = generated_buffers();
    common::assert_instance_is_generated(INSTANCE_DIR, "pairs.csv", &csv(&left, &right));
}

#[test]
fn combines_the_two_buffers_of_the_instance() {
    let (left, right) = generated_buffers();
    let found = cryptopals::block_on(run());
    assert_eq!(found.len(), BYTES);
    assert!(found == combined_sixteen_bytes_at_a_time(&left, &right));
    assert!(combined(&found, &right) == left);
}

#[test]
fn each_output_bit_is_set_when_exactly_one_input_bit_is() {
    assert_eq!(
        combined(
            &[
                0b0000_0000,
                0b1111_1111,
                0b1111_0000,
                0b1100_1100,
                0b1010_1010,
                0b0000_0001
            ],
            &[
                0b0000_0000,
                0b1111_1111,
                0b0000_1111,
                0b1010_1010,
                0b1010_1011,
                0b1000_0000
            ]
        ),
        [
            0b0000_0000,
            0b0000_0000,
            0b1111_1111,
            0b0110_0110,
            0b0000_0001,
            0b1000_0001
        ]
    );
}

#[test]
fn an_empty_file_gives_no_bytes() {
    assert!(combined(&[], &[]).is_empty());
}

#[test]
#[should_panic(expected = "PosOverflow")]
fn a_value_past_255_is_refused() {
    combined_file("left,right\n256,1\n");
}

#[test]
#[should_panic(expected = "UnequalLengths")]
fn a_row_with_a_byte_of_one_buffer_only_is_refused() {
    combined_file("left,right\n1,2\n3\n");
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
    #![proptest_config(common::seeded(64, 2))]

    #[test]
    fn matches_the_word_wise_reference_on_random_buffers(
        pairs in proptest::collection::vec(any::<(u8, u8)>(), 0..=80),
    ) {
        let (left, right): (Vec<u8>, Vec<u8>) = pairs.into_iter().unzip();
        let found = combined(&left, &right);
        prop_assert_eq!(&found, &combined_sixteen_bytes_at_a_time(&left, &right));
        prop_assert_eq!(combined(&found, &right), left);
    }
}
