#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{
    analyze, assert_committed, cases, indexed_rows, instance, random_bits, read_indexed_bits,
};
use ieee_802_11a::block_on;
use ieee_802_11a::puncture::{run, run_in, Bit, INSTANCE_DIR, SOURCE};
use proptest::prelude::*;

const CODED_BITS: usize = 24_192;
const DATA_BITS: usize = 12_096;
const CODED_BITS_PER_SYMBOL: usize = 192;
const KEPT_PLACES_OF_SIX: [usize; 4] = [0, 1, 2, 5];

fn generated_bits() -> Vec<u8> {
    random_bits(34, CODED_BITS)
}

fn numbers(bits: Vec<Bit>) -> Vec<u8> {
    bits.into_iter()
        .map(|bit| match bit {
            Bit::Zero => 0,
            Bit::One => 1,
        })
        .collect()
}

fn punctured(bits: &[u8]) -> Vec<u8> {
    let dir = instance(&[("coded.csv", indexed_rows(bits))]);
    numbers(block_on(run_in(dir.path())))
}

fn by_transmitted_sequence(bits: &[u8]) -> Vec<u8> {
    let first: Vec<u8> = bits.iter().copied().step_by(2).collect();
    let second: Vec<u8> = bits.iter().copied().skip(1).step_by(2).collect();
    let mut sent = Vec::new();
    for period in 0..first.len().div_ceil(3) {
        let start = 3 * period;
        sent.extend(first.get(start));
        sent.extend(second.get(start));
        sent.extend(first.get(start + 1));
        sent.extend(second.get(start + 2));
    }
    sent
}

fn place_before_puncturing(sent: usize) -> usize {
    6 * (sent / 4) + KEPT_PLACES_OF_SIX[sent % 4]
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(INSTANCE_DIR, "coded.csv", &indexed_rows(&generated_bits()));
}

#[test]
fn sends_the_transmitted_sequence_of_the_instance() {
    let bits = read_indexed_bits(Path::new(INSTANCE_DIR), "coded.csv");
    assert_eq!(bits.len(), CODED_BITS);
    assert_eq!(numbers(block_on(run())), by_transmitted_sequence(&bits));
}

#[test]
fn raises_the_code_rate_from_one_half_to_three_quarters() {
    let sent = block_on(run()).len();
    assert_eq!(6 * sent, 4 * CODED_BITS);
    assert_eq!(3 * sent, 4 * DATA_BITS);
    assert_eq!(
        3 * sent,
        2 * read_indexed_bits(Path::new(INSTANCE_DIR), "coded.csv").len()
    );
    assert_eq!(sent % CODED_BITS_PER_SYMBOL, 0);
}

#[test]
fn every_sent_bit_is_found_again_at_its_place_before_puncturing() {
    let bits = read_indexed_bits(Path::new(INSTANCE_DIR), "coded.csv");
    let sent = numbers(block_on(run()));
    assert_eq!(sent.len(), bits.len() / 6 * 4);
    for (place, &bit) in sent.iter().enumerate() {
        assert_eq!(
            bit,
            bits[place_before_puncturing(place)],
            "sent bit {place}"
        );
    }
}

#[test]
fn drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other() {
    let ones_where_dropped: Vec<u8> = (0..12)
        .map(|index| u8::from(index % 6 == 3 || index % 6 == 4))
        .collect();
    assert_eq!(punctured(&ones_where_dropped), [0; 8]);
    let zeros_where_dropped: Vec<u8> = ones_where_dropped.iter().map(|bit| bit ^ 1).collect();
    assert_eq!(punctured(&zeros_where_dropped), [1; 8]);
}

#[test]
fn sends_nothing_for_an_empty_file() {
    assert_eq!(punctured(&[]), [0u8; 0]);
}

#[test]
#[should_panic]
fn a_value_that_is_not_a_bit_is_rejected() {
    let dir = instance(&[("coded.csv", "index,value\n0,1\n1,2\n".to_string())]);
    block_on(run_in(dir.path()));
}

#[test]
fn selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499() {
    let rows = "index,value\n4,1\n3,1\n0,0\n4,1\n5,0\n3,1\n".to_string();
    let dir = instance(&[("coded.csv", rows)]);
    assert_eq!(numbers(block_on(run_in(dir.path()))), [0, 0]);
}

#[test]
fn reports_at_most_n_because_a_filter_is_opaque() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "filter(...): 0 to $n",
            "map(...): 0 to $n"
        ]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.exact_time, "O(3n)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(3)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_the_transmitted_sequence_on_random_files(
        bits in proptest::collection::vec(0u8..=1, 0..=60),
    ) {
        let sent = punctured(&bits);
        prop_assert_eq!(&sent, &by_transmitted_sequence(&bits));
        for (place, &bit) in sent.iter().enumerate() {
            prop_assert_eq!(bit, bits[place_before_puncturing(place)]);
        }
    }
}
