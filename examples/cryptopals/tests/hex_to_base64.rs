#![cfg(feature = "io")]

mod common;

use cryptopals::hex_to_base64::{alphabet, run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const BYTES: usize = 32_768;
const ALPHABET: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
const RFC_4648_SECTION_10: [(&str, &str); 7] = [
    ("", ""),
    ("66", "Zg=="),
    ("666F", "Zm8="),
    ("666F6F", "Zm9v"),
    ("666F6F62", "Zm9vYg=="),
    ("666F6F6261", "Zm9vYmE="),
    ("666F6F626172", "Zm9vYmFy"),
];

fn generated_bytes() -> Vec<u8> {
    common::Lcg::new(4648).bytes(BYTES)
}

fn csv_of_hex(hex: &str) -> String {
    let mut text = String::from("hex\n");
    for start in (0..hex.len()).step_by(6) {
        text.push_str(&hex[start..hex.len().min(start + 6)]);
        text.push('\n');
    }
    text
}

fn csv(bytes: &[u8]) -> String {
    csv_of_hex(&common::hex(bytes))
}

fn text_of<T: AsRef<str>>(groups: &[T]) -> String {
    groups.iter().map(AsRef::as_ref).collect()
}

fn encoded_file(file: &str) -> String {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "groups.csv", file);
    text_of(&cryptopals::block_on(run_in(dir.path())))
}

fn decoded(text: &str) -> Option<Vec<u8>> {
    if !text.len().is_multiple_of(4) {
        return None;
    }
    let body = text.trim_end_matches('=');
    if text.len() - body.len() > 2 {
        return None;
    }
    let mut bytes = Vec::new();
    let mut held: u32 = 0;
    let mut bits = 0;
    for character in body.bytes() {
        let value = ALPHABET.iter().position(|&letter| letter == character)?;
        held = (held << 6) | value as u32;
        bits += 6;
        if bits >= 8 {
            bits -= 8;
            bytes.push((held >> bits) as u8);
            held &= (1 << bits) - 1;
        }
    }
    if held != 0 {
        return None;
    }
    Some(bytes)
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "groups.csv", &csv(&generated_bytes()));
}

#[test]
fn a_decoder_recovers_the_instance() {
    let bytes = generated_bytes();
    let groups = cryptopals::block_on(run());
    assert_eq!(groups.len(), 10_923);
    let text = text_of(&groups);
    assert!(text.ends_with("="));
    assert!(!text.ends_with("=="));
    assert!(decoded(&text) == Some(bytes));
}

#[test]
fn encodes_the_test_vectors_of_rfc_4648_section_10() {
    for (base16, base64) in RFC_4648_SECTION_10 {
        assert_eq!(
            encoded_file(&csv_of_hex(base16)),
            base64,
            "RFC 4648, section 10"
        );
        assert_eq!(
            encoded_file(&csv_of_hex(&base16.to_lowercase())),
            base64,
            "RFC 4648, section 10"
        );
    }
}

#[test]
fn the_sixty_four_values_map_to_the_alphabet_of_rfc_4648_section_4() {
    assert_eq!(&alphabet(), ALPHABET);
    let mut bytes = Vec::new();
    for group in 0..16u32 {
        let packed = (0..4).fold(0, |bits, value| (bits << 6) | (4 * group + value));
        bytes.extend_from_slice(&packed.to_be_bytes()[1..]);
    }
    assert_eq!(encoded_file(&csv(&bytes)).as_bytes(), ALPHABET);
}

#[test]
fn a_short_group_in_the_middle_is_padded_where_it_stands() {
    let text = encoded_file("hex\n66\n666F6F\n666F\n66\n");
    assert_eq!(text, "Zg==Zm9vZm8=Zg==");
    assert_eq!(decoded(&text), None);
}

#[test]
#[should_panic(expected = "a group is one, two or three octets")]
fn half_an_octet_is_refused() {
    encoded_file("hex\n666\n");
}

#[test]
#[should_panic(expected = "a group is one, two or three octets")]
fn an_empty_group_is_refused() {
    encoded_file("hex\n666F6F\n\"\"\n");
}

#[test]
#[should_panic(expected = "expected a string no more than 6 bytes long")]
fn a_group_longer_than_its_field_is_refused() {
    encoded_file("hex\n666F6F6\n");
}

#[test]
#[should_panic(expected = "not a hexadecimal digit")]
fn a_letter_past_f_is_refused() {
    encoded_file("hex\n66g6\n");
}

#[test]
fn group_count_is_n_and_time_is_linear() {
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
    #![proptest_config(common::seeded(64, 4648))]

    #[test]
    fn a_decoder_recovers_random_messages(
        bytes in proptest::collection::vec(any::<u8>(), 0..=40),
    ) {
        let text = encoded_file(&csv(&bytes));
        prop_assert_eq!(text.len(), 4 * bytes.len().div_ceil(3));
        let padding = text.len() - text.trim_end_matches('=').len();
        prop_assert_eq!(padding, (3 - bytes.len() % 3) % 3);
        prop_assert_eq!(decoded(&text), Some(bytes));
    }
}
