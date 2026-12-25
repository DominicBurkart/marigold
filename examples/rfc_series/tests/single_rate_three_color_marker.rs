#![cfg(feature = "io")]

mod common;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::single_rate_three_color_marker::{
    committed_burst_size, committed_information_rate, excess_burst_size, run, run_in, Meter,
    INSTANCE_DIR, SOURCE,
};

const PACKETS: usize = 10_000;
const COMMITTED_INFORMATION_RATE: u64 = 125_000;
const COMMITTED_BURST_SIZE: u32 = 4000;
const EXCESS_BURST_SIZE: u32 = 8000;

#[derive(Clone, Copy, Debug)]
struct Arrived {
    arrival_micros: u64,
    size_bytes: u32,
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Colour {
    Green,
    Yellow,
    Red,
}

struct Ticked {
    committed_tokens: u32,
    excess_tokens: u32,
    colours: Vec<Colour>,
}

fn generated_packets() -> Vec<Arrived> {
    let mut random = common::Lcg::new(2697);
    let mut arrival_micros = 0;
    (0..PACKETS)
        .map(|_| {
            arrival_micros += u64::from(match random.below(40) {
                0..=3 => 40_000 + random.below(160_000),
                4..=12 => 0,
                _ => random.below(5_000),
            });
            Arrived {
                arrival_micros,
                size_bytes: 64 + random.below(1437),
            }
        })
        .collect()
}

fn csv(packets: &[Arrived]) -> String {
    let mut text = String::from("arrival_micros,size_bytes\n");
    for packet in packets {
        text.push_str(&format!(
            "{},{}\n",
            packet.arrival_micros, packet.size_bytes
        ));
    }
    text
}

fn meter_by_ticks(packets: &[Arrived]) -> Ticked {
    let rate = u128::from(COMMITTED_INFORMATION_RATE);
    let mut committed_tokens = COMMITTED_BURST_SIZE;
    let mut excess_tokens = EXCESS_BURST_SIZE;
    let mut next_tick: u128 = 1;
    let mut colours = Vec::new();
    for packet in packets {
        while next_tick * 1_000_000 <= u128::from(packet.arrival_micros) * rate {
            if committed_tokens < COMMITTED_BURST_SIZE {
                committed_tokens += 1;
            } else if excess_tokens < EXCESS_BURST_SIZE {
                excess_tokens += 1;
            }
            next_tick += 1;
        }
        colours.push(if committed_tokens >= packet.size_bytes {
            committed_tokens -= packet.size_bytes;
            Colour::Green
        } else if excess_tokens >= packet.size_bytes {
            excess_tokens -= packet.size_bytes;
            Colour::Yellow
        } else {
            Colour::Red
        });
    }
    Ticked {
        committed_tokens,
        excess_tokens,
        colours,
    }
}

fn count(ticked: &Ticked, colour: Colour) -> u32 {
    ticked.colours.iter().filter(|&&c| c == colour).count() as u32
}

fn agrees(meter: Meter, ticked: &Ticked) -> bool {
    meter.committed_tokens == ticked.committed_tokens
        && meter.excess_tokens == ticked.excess_tokens
        && meter.green == count(ticked, Colour::Green)
        && meter.yellow == count(ticked, Colour::Yellow)
        && meter.red == count(ticked, Colour::Red)
}

fn meter_of(packets: &[Arrived]) -> Meter {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "packets.csv", &csv(packets));
    let meters = rfc_series::block_on(run_in(dir.path()));
    assert_eq!(meters.len(), 1);
    meters[0]
}

fn at(arrival_micros: u64, size_bytes: u32) -> Arrived {
    Arrived {
        arrival_micros,
        size_bytes,
    }
}

fn colours_of(packets: &[Arrived]) -> [u32; 3] {
    let meter = meter_of(packets);
    [meter.green, meter.yellow, meter.red]
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "packets.csv", &csv(&generated_packets()));
}

#[test]
fn meter_after_the_instance_matches_the_tick_by_tick_meter() {
    let packets = generated_packets();
    let ticked = meter_by_ticks(&packets);
    for colour in [Colour::Green, Colour::Yellow, Colour::Red] {
        let marked = count(&ticked, colour);
        assert!(marked >= 500, "{marked} {colour:?}");
    }
    let meters = rfc_series::block_on(run());
    assert_eq!(meters.len(), 1);
    assert!(agrees(meters[0], &ticked), "{:?}", meters[0]);
}

#[test]
fn every_prefix_of_the_first_packets_matches_the_tick_by_tick_meter() {
    let packets = generated_packets();
    for length in 0..=200 {
        let meter = meter_of(&packets[..length]);
        assert!(
            agrees(meter, &meter_by_ticks(&packets[..length])),
            "{length}: {meter:?}"
        );
    }
}

#[test]
fn green_volume_of_the_tick_by_tick_meter_stays_within_burst_plus_rate() {
    let packets = generated_packets();
    let ticked = meter_by_ticks(&packets);
    let green_bytes: u64 = packets
        .iter()
        .zip(&ticked.colours)
        .filter(|(_, &colour)| colour == Colour::Green)
        .map(|(packet, _)| u64::from(packet.size_bytes))
        .sum();
    let span = packets.last().unwrap().arrival_micros;
    let earned = span * COMMITTED_INFORMATION_RATE / 1_000_000;
    assert!(green_bytes <= u64::from(COMMITTED_BURST_SIZE) + earned);
}

#[test]
fn rate_and_burst_sizes_are_the_documented_ones() {
    assert_eq!(committed_information_rate(), COMMITTED_INFORMATION_RATE);
    assert_eq!(committed_burst_size(), COMMITTED_BURST_SIZE);
    assert_eq!(excess_burst_size(), EXCESS_BURST_SIZE);
}

#[test]
fn tokens_arrive_at_exactly_125_000_a_second() {
    let drained = [at(0, 4000), at(0, 8000)];
    let refilled = [at(64_000, 4000), at(64_000, 4000)];
    let one_token_short = [at(127_999, 4000), at(127_999, 4000)];
    let packets = [drained, refilled, one_token_short].concat();
    let meter = meter_of(&packets);
    assert_eq!([meter.green, meter.yellow, meter.red], [3, 2, 1]);
    assert_eq!([meter.committed_tokens, meter.excess_tokens], [0, 3999]);
    let in_time = [drained, refilled, [at(128_000, 4000), at(128_000, 4000)]].concat();
    assert_eq!(colours_of(&in_time), [3, 3, 0]);
    let slow = [at(0, 4000), at(0, 8000), at(95_999, 4000), at(95_999, 8000)];
    assert_eq!(colours_of(&slow), [2, 1, 1]);
    let whole = [at(0, 4000), at(0, 8000), at(96_000, 4000), at(96_000, 8000)];
    assert_eq!(colours_of(&whole), [2, 2, 0]);
}

#[test]
fn both_buckets_start_full() {
    let meter = meter_of(&[]);
    assert_eq!(meter.committed_tokens, COMMITTED_BURST_SIZE);
    assert_eq!(meter.excess_tokens, EXCESS_BURST_SIZE);
    assert_eq!(colours_of(&[at(0, 4000), at(0, 8000), at(0, 1)]), [1, 1, 1]);
}

#[test]
fn a_packet_needs_the_whole_of_its_size_in_one_bucket() {
    assert_eq!(colours_of(&[at(0, 4001)]), [0, 1, 0]);
    assert_eq!(colours_of(&[at(0, 8001)]), [0, 0, 1]);
    assert_eq!(colours_of(&[at(0, 3000), at(0, 1001)]), [1, 1, 0]);
    let meter = meter_of(&[at(0, 3000), at(0, 1001)]);
    assert_eq!(meter.committed_tokens, 1000);
    assert_eq!(meter.excess_tokens, 6999);
}

#[test]
fn a_red_packet_takes_no_tokens() {
    let meter = meter_of(&[at(0, 9000)]);
    assert_eq!(meter.committed_tokens, COMMITTED_BURST_SIZE);
    assert_eq!(meter.excess_tokens, EXCESS_BURST_SIZE);
    assert_eq!(meter.red, 1);
}

#[test]
fn one_token_arrives_every_eight_microseconds() {
    let drained = [at(0, 4000), at(0, 8000)];
    let meter = meter_of(&[drained[0], drained[1], at(7, 1)]);
    assert_eq!([meter.committed_tokens, meter.red], [0, 1]);
    let meter = meter_of(&[drained[0], drained[1], at(8, 1)]);
    assert_eq!([meter.committed_tokens, meter.green], [0, 2]);
    let meter = meter_of(&[drained[0], drained[1], at(5, 1), at(8, 1)]);
    assert_eq!([meter.committed_tokens, meter.green, meter.red], [0, 2, 1]);
}

#[test]
fn the_committed_bucket_fills_before_the_excess_bucket() {
    let drained = [at(0, 4000), at(0, 8000)];
    let meter = meter_of(&[drained[0], drained[1], at(32_000, 1)]);
    assert_eq!([meter.committed_tokens, meter.excess_tokens], [3999, 0]);
    let meter = meter_of(&[drained[0], drained[1], at(32_800, 1)]);
    assert_eq!([meter.committed_tokens, meter.excess_tokens], [3999, 100]);
}

#[test]
fn neither_bucket_grows_past_its_burst_size() {
    let meter = meter_of(&[at(0, 4000), at(0, 8000), at(10_000_000, 1)]);
    assert_eq!(meter.committed_tokens, COMMITTED_BURST_SIZE - 1);
    assert_eq!(meter.excess_tokens, EXCESS_BURST_SIZE);
}

#[test]
fn folds_n_packets_into_one_meter_in_linear_time() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "fold(...): 1 to 1"
        ]
    );
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
}

fn packets() -> impl Strategy<Value = Vec<Arrived>> {
    proptest::collection::vec((0u64..=30_000, 1u32..=9000), 0..=40).prop_map(|steps| {
        let mut arrival_micros = 0;
        steps
            .into_iter()
            .map(|(gap, size_bytes)| {
                arrival_micros += gap;
                at(arrival_micros, size_bytes)
            })
            .collect()
    })
}

proptest! {
    #![proptest_config(common::seeded(96, 2697))]

    #[test]
    fn matches_the_tick_by_tick_meter_on_random_packets(packets in packets()) {
        let meter = meter_of(&packets);
        prop_assert!(agrees(meter, &meter_by_ticks(&packets)), "{:?}", meter);
    }
}
