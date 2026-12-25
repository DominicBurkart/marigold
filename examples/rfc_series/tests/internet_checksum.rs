#![cfg(feature = "io")]

mod common;

use std::path::Path;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::internet_checksum::{run, run_in, INSTANCE_DIR, SOURCE};

const OCTETS: usize = 15_000;
const RFC_1071_SECTION_3_OCTETS: [u8; 8] = [0x00, 0x01, 0xf2, 0x03, 0xf4, 0xf5, 0xf6, 0xf7];
const RFC_1071_SECTION_3_SUM: u16 = 0xddf2;

fn generated_octets() -> Vec<u8> {
    let mut random = common::Lcg::new(1071);
    (0..OCTETS).map(|_| random.below(256) as u8).collect()
}

fn csv(octets: &[u8]) -> String {
    let mut text = String::from("value\n");
    for octet in octets {
        text.push_str(&format!("{octet}\n"));
    }
    text
}

fn sum_by_one_reduction(octets: &[u8]) -> u16 {
    let total: u64 = octets
        .chunks(2)
        .map(|pair| u64::from(pair[0]) * 256 + u64::from(*pair.get(1).unwrap_or(&0)))
        .sum();
    if total == 0 {
        0
    } else {
        ((total - 1) % 65_535 + 1) as u16
    }
}

fn checksum_of(octets: &[u8]) -> Vec<u16> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "octets.csv", &csv(octets));
    rfc_series::block_on(run_in(dir.path()))
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "octets.csv", &csv(&generated_octets()));
}

#[test]
fn checksum_of_the_instance_is_the_complement_of_the_reduced_sum() {
    let expected = !sum_by_one_reduction(&generated_octets());
    assert_eq!(rfc_series::block_on(run()), [expected]);
    assert_eq!(
        rfc_series::block_on(run_in(Path::new(INSTANCE_DIR))),
        [expected]
    );
}

#[test]
fn rfc_1071_section_3_example_sums_to_ddf2() {
    assert_eq!(
        sum_by_one_reduction(&RFC_1071_SECTION_3_OCTETS),
        RFC_1071_SECTION_3_SUM
    );
    assert_eq!(
        checksum_of(&RFC_1071_SECTION_3_OCTETS),
        [!RFC_1071_SECTION_3_SUM]
    );
}

#[test]
fn an_odd_length_is_padded_with_a_zero_octet() {
    assert_eq!(checksum_of(&[0x12, 0x34, 0x56]), [!(0x1234 + 0x5600)]);
    assert_eq!(checksum_of(&[0x12]), [!0x1200]);
}

#[test]
fn no_octets_and_all_zero_octets_sum_to_zero() {
    assert_eq!(checksum_of(&[]), [0xffff]);
    assert_eq!(checksum_of(&[0, 0, 0, 0]), [0xffff]);
}

#[test]
fn a_sum_of_all_ones_stays_all_ones() {
    assert_eq!(checksum_of(&[0xff, 0xff]), [0]);
    assert_eq!(checksum_of(&[0xff, 0xfe, 0x00, 0x01]), [0]);
    assert_eq!(checksum_of(&[0xff, 0xff, 0xff, 0xff, 0x00, 0x01]), [0xfffe]);
}

#[test]
fn reads_n_octets_and_returns_one_checksum_in_linear_time() {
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
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
}

proptest! {
    #![proptest_config(common::seeded(64, 1071))]

    #[test]
    fn matches_the_reduced_sum_on_random_octets(
        octets in proptest::collection::vec(any::<u8>(), 0..=65),
    ) {
        prop_assert_eq!(checksum_of(&octets), [!sum_by_one_reduction(&octets)]);
    }

    #[test]
    fn data_followed_by_its_checksum_sums_to_all_ones(
        words in proptest::collection::vec(any::<u16>(), 1..=32),
    ) {
        let mut octets: Vec<u8> = words.iter().flat_map(|word| word.to_be_bytes()).collect();
        let checksum = checksum_of(&octets)[0];
        octets.extend(checksum.to_be_bytes());
        prop_assert_eq!(checksum_of(&octets), [0]);
    }
}
