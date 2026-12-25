#![cfg(feature = "io")]

mod common;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::slip_encode::{end, esc, run, run_in, Sent, INSTANCE_DIR, SOURCE};

const OCTETS: usize = 15_000;
const END: u8 = 192;
const ESC: u8 = 219;
const ESCAPED_END: u8 = 220;
const ESCAPED_ESC: u8 = 221;

fn generated_octets() -> Vec<u8> {
    let mut random = common::Lcg::new(1055);
    (0..OCTETS)
        .map(|_| match random.below(10) {
            0 => END,
            1 => ESC,
            2 => ESCAPED_END,
            3 => ESCAPED_ESC,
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

fn on_the_wire(sent: &[Sent]) -> Vec<u8> {
    let mut wire = Vec::new();
    for item in sent {
        assert!(item.length == 1 || item.length == 2, "{item:?}");
        wire.push(item.first);
        if item.length == 2 {
            wire.push(item.second);
        } else {
            assert_eq!(item.second, 0);
        }
    }
    wire.push(END);
    wire
}

fn received(wire: &[u8]) -> Option<Vec<u8>> {
    let (&last, body) = wire.split_last()?;
    if last != END {
        return None;
    }
    let mut packet = Vec::new();
    let mut octets = body.iter();
    while let Some(&octet) = octets.next() {
        packet.push(match octet {
            END => return None,
            ESC => match octets.next() {
                Some(&ESCAPED_END) => END,
                Some(&ESCAPED_ESC) => ESC,
                _ => return None,
            },
            plain => plain,
        });
    }
    Some(packet)
}

fn sent_for(octets: &[u8]) -> Vec<Sent> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "octets.csv", &csv(octets));
    rfc_series::block_on(run_in(dir.path()))
}

fn special(octets: &[u8]) -> usize {
    octets
        .iter()
        .filter(|&&octet| octet == END || octet == ESC)
        .count()
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "octets.csv", &csv(&generated_octets()));
}

#[test]
fn a_receiver_recovers_the_instance_from_what_is_sent() {
    let octets = generated_octets();
    assert!(special(&octets) >= 2000);
    let sent = rfc_series::block_on(run());
    assert_eq!(sent.len(), octets.len());
    let wire = on_the_wire(&sent);
    assert_eq!(wire.len(), octets.len() + special(&octets) + 1);
    assert_eq!(received(&wire), Some(octets));
}

#[test]
fn the_two_special_octets_are_sent_as_two_octets() {
    let pair = |second| Sent {
        first: ESC,
        second,
        length: 2,
    };
    let single = |first| Sent {
        first,
        second: 0,
        length: 1,
    };
    assert_eq!(
        sent_for(&[END, ESC, ESCAPED_END, ESCAPED_ESC, 0, 191, 193, 218, 255]),
        [
            pair(ESCAPED_END),
            pair(ESCAPED_ESC),
            single(ESCAPED_END),
            single(ESCAPED_ESC),
            single(0),
            single(191),
            single(193),
            single(218),
            single(255)
        ]
    );
}

#[test]
fn special_octets_are_the_documented_ones() {
    assert_eq!([end(), esc()], [END, ESC]);
}

#[test]
fn an_empty_packet_sends_no_items() {
    assert_eq!(sent_for(&[]), []);
}

#[test]
fn frame_octet_count_is_reported_as_n_items_gap_issue_502() {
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
}

fn octet() -> impl Strategy<Value = u8> {
    prop_oneof![
        Just(END),
        Just(ESC),
        Just(ESCAPED_END),
        Just(ESCAPED_ESC),
        any::<u8>()
    ]
}

proptest! {
    #![proptest_config(common::seeded(64, 1055))]

    #[test]
    fn a_receiver_recovers_random_packets(
        octets in proptest::collection::vec(octet(), 0..=80),
    ) {
        let wire = on_the_wire(&sent_for(&octets));
        prop_assert!(wire.len() > octets.len());
        prop_assert!(wire.len() <= 2 * octets.len() + 1);
        prop_assert_eq!(wire.len(), octets.len() + special(&octets) + 1);
        prop_assert_eq!(received(&wire), Some(octets));
    }
}
