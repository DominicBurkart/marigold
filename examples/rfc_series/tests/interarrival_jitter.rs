#![cfg(feature = "io")]

mod common;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::interarrival_jitter::{run, run_in, INSTANCE_DIR, SOURCE};

const PACKETS: usize = 10_000;
const FRAME: u64 = 160;
const ROUNDING_SLACK: f64 = 16.0 / 65_536.0;

#[derive(Clone, Copy, Debug)]
struct Heard {
    sent: u64,
    received: u64,
}

fn generated_packets() -> Vec<Heard> {
    let mut random = common::Lcg::new(3550);
    let first_sent = (1u64 << 32) - 800_000;
    let first_received = first_sent - 200;
    (0..PACKETS as u64)
        .map(|index| {
            let delay = match random.below(20) {
                0 => 400 + random.below(2000),
                _ => random.below(400),
            };
            Heard {
                sent: first_sent + FRAME * index,
                received: first_received + FRAME * index + u64::from(delay),
            }
        })
        .collect()
}

fn csv(packets: &[Heard]) -> String {
    let mut text = String::from("rtp_timestamp,arrival\n");
    for packet in packets {
        text.push_str(&format!(
            "{},{}\n",
            packet.sent as u32, packet.received as u32
        ));
    }
    text
}

fn jitter_over_the_reals(packets: &[Heard]) -> f64 {
    packets.windows(2).fold(0.0, |jitter, pair| {
        let spacing_received = pair[1].received as f64 - pair[0].received as f64;
        let spacing_sent = pair[1].sent as f64 - pair[0].sent as f64;
        jitter + ((spacing_received - spacing_sent).abs() - jitter) / 16.0
    })
}

fn jitter_of(packets: &[Heard]) -> u32 {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "arrivals.csv", &csv(packets));
    let reports = rfc_series::block_on(run_in(dir.path()));
    assert_eq!(reports.len(), 1);
    reports[0]
}

fn is_the_whole_part(report: u32, jitter: f64) -> bool {
    let lowest = (jitter - ROUNDING_SLACK).max(0.0).floor();
    lowest <= f64::from(report) && f64::from(report) <= jitter.floor()
}

fn heard(sent: u64, received: u64) -> Heard {
    Heard { sent, received }
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "arrivals.csv", &csv(&generated_packets()));
}

#[test]
fn jitter_of_the_instance_is_the_whole_part_of_the_formula_over_the_reals() {
    let packets = generated_packets();
    assert!(packets.iter().any(|packet| packet.sent >= 1 << 32));
    assert!(packets.iter().any(|packet| packet.received < 1 << 32));
    let earlier_than_sent = packets
        .iter()
        .filter(|packet| packet.received < packet.sent)
        .count();
    assert!((1000..=PACKETS - 1000).contains(&earlier_than_sent));
    let jitter = jitter_over_the_reals(&packets);
    assert!(jitter > 50.0);
    let reports = rfc_series::block_on(run());
    assert_eq!(reports.len(), 1);
    assert!(
        is_the_whole_part(reports[0], jitter),
        "{} {jitter}",
        reports[0]
    );
}

#[test]
fn every_prefix_of_the_first_packets_matches_the_formula_over_the_reals() {
    let packets = generated_packets();
    for length in 0..=200 {
        let report = jitter_of(&packets[..length]);
        let jitter = jitter_over_the_reals(&packets[..length]);
        assert!(
            is_the_whole_part(report, jitter),
            "{length}: {report} {jitter}"
        );
    }
}

#[test]
fn fewer_than_two_packets_have_no_jitter() {
    assert_eq!(jitter_of(&[]), 0);
    assert_eq!(jitter_of(&[heard(1000, 99_000)]), 0);
}

#[test]
fn constant_transit_time_has_no_jitter() {
    let packets: Vec<Heard> = (0..100)
        .map(|i| heard(5000 + FRAME * i, 77_000 + FRAME * i))
        .collect();
    assert_eq!(jitter_of(&packets), 0);
}

#[test]
fn one_change_in_transit_time_moves_the_estimate_a_sixteenth_of_the_way() {
    let late = [heard(0, 500), heard(160, 820)];
    assert_eq!(jitter_of(&late), 10);
    let early = [heard(160, 820), heard(320, 820)];
    assert_eq!(jitter_of(&early), 10);
    let settled = [heard(0, 500), heard(160, 820), heard(320, 980)];
    assert_eq!(jitter_of(&settled), 9);
    let larger = [heard(0, 500), heard(160, 820), heard(320, 1300)];
    assert_eq!(jitter_of(&larger), 29);
}

#[test]
fn rounding_is_downward_so_the_report_never_exceeds_the_formula() {
    let mut packets = vec![heard(0, 0)];
    packets.extend((1..=9).map(|i| heard(FRAME * i, FRAME * i + 50_114)));
    let jitter = jitter_over_the_reals(&packets);
    assert!(jitter < 1869.0 && jitter > 1869.0 - ROUNDING_SLACK);
    assert_eq!(jitter_of(&packets), 1868);
}

#[test]
fn a_longer_decay_also_rounds_downward() {
    let mut packets = vec![heard(0, 0)];
    packets.extend((1..=13).map(|i| heard(FRAME * i, FRAME * i + 9962)));
    let jitter = jitter_over_the_reals(&packets);
    assert!(jitter < 287.0 && jitter > 287.0 - ROUNDING_SLACK);
    assert_eq!(jitter_of(&packets), 286);
}

#[test]
fn timestamps_may_wrap_around() {
    let wrap = 1u64 << 32;
    let steady = [heard(wrap - 80, 40), heard(wrap + 80, 200)];
    assert_eq!(jitter_of(&steady), 0);
    let late = [heard(wrap - 80, wrap - 40), heard(wrap + 80, wrap + 440)];
    assert_eq!(jitter_of(&late), 20);
}

#[test]
fn a_transit_time_may_wrap_around() {
    let wrap = 1u64 << 32;
    let upward = [heard(0, wrap - 100), heard(160, wrap + 380)];
    assert_eq!(jitter_of(&upward), 20);
    let downward = [heard(0, wrap + 220), heard(160, wrap + 60)];
    assert_eq!(jitter_of(&downward), 20);
    let there_and_back = [
        heard(0, wrap - 100),
        heard(160, wrap + 380),
        heard(320, wrap + 220),
    ];
    assert_eq!(jitter_of(&there_and_back), 38);
    let far = [heard(0, wrap - 40_000), heard(160, wrap + 40_160)];
    assert_eq!(jitter_of(&far), 5000);
}

#[test]
fn folds_n_packets_into_one_estimate_in_linear_time() {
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

fn packets() -> impl Strategy<Value = Vec<Heard>> {
    (
        0u64..1 << 32,
        prop_oneof![0u64..1 << 32, (1u64 << 32) - 50_000..1 << 32],
        proptest::collection::vec((0u64..=2000, 0u64..=50_000), 0..=60),
    )
        .prop_map(|(first_sent, offset, steps)| {
            let mut sent = first_sent;
            steps
                .into_iter()
                .map(|(spacing, delay)| {
                    sent += spacing;
                    heard(sent, sent + offset + delay)
                })
                .collect()
        })
}

proptest! {
    #![proptest_config(common::seeded(96, 3550))]

    #[test]
    fn matches_the_formula_over_the_reals_on_random_packets(packets in packets()) {
        let report = jitter_of(&packets);
        let jitter = jitter_over_the_reals(&packets);
        prop_assert!(is_the_whole_part(report, jitter), "{} {}", report, jitter);
    }
}
