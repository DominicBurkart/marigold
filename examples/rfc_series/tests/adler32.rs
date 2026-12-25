#![cfg(feature = "io")]

mod common;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::adler32::{modulus, run, run_in, INSTANCE_DIR, SOURCE};

const OCTETS: usize = 15_000;
const MODULUS: u64 = 65_521;

fn generated_octets() -> Vec<u8> {
    let mut random = common::Lcg::new(1950);
    (0..OCTETS)
        .map(|_| match random.below(4) {
            0 => 255,
            _ => random.below(256) as u8,
        })
        .collect()
}

fn csv(octets: &[u8]) -> String {
    let mut text = String::from("value\n");
    for octet in octets {
        text.push_str(&format!("{octet}\n"));
    }
    text
}

fn checksum_by_closed_form(octets: &[u8]) -> u32 {
    let n = octets.len() as u64;
    let plain: u64 = octets.iter().map(|&octet| u64::from(octet)).sum();
    let weighted: u64 = octets
        .iter()
        .zip(0u64..)
        .map(|(&octet, index)| (n - index) * u64::from(octet))
        .sum();
    let octet_sum = (1 + plain) % MODULUS;
    let sum_of_sums = (n + weighted) % MODULUS;
    (sum_of_sums * 65_536 + octet_sum) as u32
}

fn checksum_of(octets: &[u8]) -> Vec<u32> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "octets.csv", &csv(octets));
    rfc_series::block_on(run_in(dir.path()))
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "octets.csv", &csv(&generated_octets()));
}

#[test]
fn checksum_of_the_instance_matches_the_closed_form_and_the_adler2_crate() {
    let octets = generated_octets();
    let found = rfc_series::block_on(run());
    assert_eq!(found, [checksum_by_closed_form(&octets)]);
    assert_eq!(found, [adler2::adler32_slice(&octets)]);
}

#[test]
fn instance_makes_both_sums_pass_the_modulus() {
    let octets = generated_octets();
    let plain: u64 = octets.iter().map(|&octet| u64::from(octet)).sum();
    assert!(plain > 2 * MODULUS);
    let prefix_sums: u64 = octets
        .iter()
        .scan(1u64, |sum, &octet| {
            *sum += u64::from(octet);
            Some(*sum)
        })
        .sum();
    assert!(prefix_sums > 2 * MODULUS);
}

#[test]
fn modulus_is_the_documented_one() {
    assert_eq!(u64::from(modulus()), MODULUS);
}

#[test]
fn checksum_of_no_octets_is_one() {
    assert_eq!(checksum_of(&[]), [1]);
}

#[test]
fn second_sum_is_in_the_high_half() {
    assert_eq!(checksum_of(&[1]), [2 * 65_536 + 2]);
    assert_eq!(checksum_of(&[0, 0, 0]), [3 * 65_536 + 1]);
}

#[test]
fn first_sum_is_reduced_before_it_enters_the_second() {
    let octets = [255u8; 300];
    let octet_sum = 1 + 300 * 255 - 65_521;
    assert_eq!(checksum_of(&octets)[0] & 0xffff, octet_sum);
    assert_eq!(checksum_of(&octets), [checksum_by_closed_form(&octets)]);
    assert_eq!(checksum_of(&octets), [adler2::adler32_slice(&octets)]);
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
    #![proptest_config(common::seeded(64, 1950))]

    #[test]
    fn matches_the_closed_form_on_random_octets(
        octets in proptest::collection::vec(any::<u8>(), 0..=600),
    ) {
        let found = checksum_of(&octets);
        prop_assert_eq!(&found, &[checksum_by_closed_form(&octets)]);
        prop_assert_eq!(&found, &[adler2::adler32_slice(&octets)]);
    }
}
