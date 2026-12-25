#![cfg(feature = "io")]

mod common;

use std::collections::BTreeSet;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::reno_congestion_window::{run, run_in, smss, Window, INSTANCE_DIR, SOURCE};

const EVENTS: usize = 10_000;
const SMSS: u32 = 1460;
const INITIAL_WINDOW: u32 = 3 * SMSS;
const NO_THRESHOLD: u32 = u32::MAX;
const SAMPLED_EVERY: usize = 23;

#[derive(Clone, Copy, Debug, PartialEq)]
enum Seen {
    NewAck { acked_bytes: u32 },
    DuplicateAck { flight_size: u32 },
    Timeout { flight_size: u32 },
}

fn generated_events() -> Vec<Seen> {
    let mut random = common::Lcg::new(5681);
    let mut events = Vec::new();
    while events.len() < EVENTS {
        let flight_size = (1 + random.below(40)) * SMSS + random.below(SMSS);
        match random.below(100) {
            0..=2 => {
                for _ in 0..1 + random.below(2) {
                    events.push(Seen::Timeout { flight_size });
                }
            }
            3..=22 => {
                for _ in 0..1 + random.below(7) {
                    events.push(Seen::DuplicateAck { flight_size });
                }
            }
            _ => {
                for _ in 0..1 + random.below(30) {
                    let acked_bytes = match random.below(10) {
                        0 => 1 + random.below(SMSS - 1),
                        1 | 2 => 2 * SMSS,
                        _ => SMSS,
                    };
                    events.push(Seen::NewAck { acked_bytes });
                }
            }
        }
    }
    events.truncate(EVENTS);
    events
}

fn csv(events: &[Seen]) -> String {
    let mut text = String::from("kind,acked_bytes,flight_size\n");
    for event in events {
        text.push_str(&match event {
            Seen::NewAck { acked_bytes } => format!("new_ack,{acked_bytes},0\n"),
            Seen::DuplicateAck { flight_size } => format!("duplicate_ack,0,{flight_size}\n"),
            Seen::Timeout { flight_size } => format!("timeout,0,{flight_size}\n"),
        });
    }
    text
}

fn window_of(events: &[Seen]) -> Window {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "events.csv", &csv(events));
    let windows = rfc_series::block_on(run_in(dir.path()));
    assert_eq!(windows.len(), 1);
    windows[0]
}

fn windows_after_each_event(events: &[Seen]) -> Vec<Window> {
    (0..=events.len())
        .map(|length| window_of(&events[..length]))
        .collect()
}

fn new_ack(acked_bytes: u32) -> Seen {
    Seen::NewAck { acked_bytes }
}

fn duplicate_ack(flight_size: u32) -> Seen {
    Seen::DuplicateAck { flight_size }
}

fn timeout(flight_size: u32) -> Seen {
    Seen::Timeout { flight_size }
}

fn open(cwnd: u32, ssthresh: u32, duplicate_acks: u32) -> Window {
    Window {
        cwnd,
        ssthresh,
        duplicate_acks,
        recovering: false,
        timed_out: false,
    }
}

fn recovering(cwnd: u32, ssthresh: u32) -> Window {
    Window {
        cwnd,
        ssthresh,
        duplicate_acks: 3,
        recovering: true,
        timed_out: false,
    }
}

fn after_timeout(window: Window) -> Window {
    Window {
        timed_out: true,
        ..window
    }
}

struct Step {
    event: Seen,
    after: Window,
    rule: &'static str,
}

fn step(event: Seen, after: Window, rule: &'static str) -> Step {
    Step { event, after, rule }
}

struct Trace {
    name: &'static str,
    steps: Vec<Step>,
}

fn slow_start_then_congestion_avoidance() -> Trace {
    Trace {
        name: "slow start, a timeout, slow start again, congestion avoidance",
        steps: vec![
            step(new_ack(1460), open(5840, NO_THRESHOLD, 0), "3.1 equation 2"),
            step(
                new_ack(100),
                open(5940, NO_THRESHOLD, 0),
                "3.1 equation 2, fewer bytes than a segment",
            ),
            step(
                new_ack(4380),
                open(7400, NO_THRESHOLD, 0),
                "3.1 equation 2, at most one segment",
            ),
            step(
                timeout(11_680),
                after_timeout(open(1460, 5840, 0)),
                "3.1 equation 4 and the loss window",
            ),
            step(new_ack(1460), open(2920, 5840, 0), "3.1 equation 2"),
            step(new_ack(1460), open(4380, 5840, 0), "3.1 equation 2"),
            step(new_ack(1460), open(5840, 5840, 0), "3.1 equation 2"),
            step(
                new_ack(1460),
                open(6205, 5840, 0),
                "3.1 equation 3, chosen when cwnd equals ssthresh",
            ),
            step(new_ack(1460), open(6548, 5840, 0), "3.1 equation 3"),
            step(
                new_ack(2920),
                open(6873, 5840, 0),
                "3.1 equation 3, whatever the bytes acknowledged",
            ),
        ],
    }
}

fn fast_retransmit_and_fast_recovery() -> Trace {
    Trace {
        name: "three duplicates, inflation, deflation",
        steps: vec![
            step(new_ack(1460), open(5840, NO_THRESHOLD, 0), "3.1 equation 2"),
            step(
                duplicate_ack(40_000),
                open(5840, NO_THRESHOLD, 1),
                "3.2 step 1",
            ),
            step(
                duplicate_ack(50_000),
                open(5840, NO_THRESHOLD, 2),
                "3.2 step 1",
            ),
            step(
                duplicate_ack(29_200),
                recovering(18_980, 14_600),
                "3.2 steps 2 and 3, equation 4",
            ),
            step(
                duplicate_ack(1000),
                recovering(20_440, 14_600),
                "3.2 step 4",
            ),
            step(
                duplicate_ack(1000),
                recovering(21_900, 14_600),
                "3.2 step 4",
            ),
            step(new_ack(1460), open(14_600, 14_600, 0), "3.2 step 6"),
            step(new_ack(1460), open(14_746, 14_600, 0), "3.1 equation 3"),
            step(duplicate_ack(29_200), open(14_746, 14_600, 1), "3.2 step 1"),
            step(
                new_ack(1460),
                open(14_890, 14_600, 0),
                "3.1 equation 3; 3.2, the count starts again",
            ),
            step(duplicate_ack(29_200), open(14_890, 14_600, 1), "3.2 step 1"),
            step(duplicate_ack(29_200), open(14_890, 14_600, 2), "3.2 step 1"),
        ],
    }
}

fn timeouts_in_and_after_recovery() -> Trace {
    Trace {
        name: "a timeout in recovery, a repeated timeout, duplicates after a timeout",
        steps: vec![
            step(
                duplicate_ack(29_200),
                open(4380, NO_THRESHOLD, 1),
                "3.2 step 1",
            ),
            step(
                duplicate_ack(29_200),
                open(4380, NO_THRESHOLD, 2),
                "3.2 step 1",
            ),
            step(
                duplicate_ack(29_200),
                recovering(18_980, 14_600),
                "3.2 steps 2 and 3",
            ),
            step(
                timeout(23_360),
                after_timeout(open(1460, 11_680, 0)),
                "3.1 equation 4 and the loss window",
            ),
            step(
                timeout(8760),
                after_timeout(open(1460, 11_680, 0)),
                "3.1, ssthresh held for a segment the timer already resent",
            ),
            step(
                duplicate_ack(5840),
                after_timeout(open(1460, 11_680, 1)),
                "3.2 step 1",
            ),
            step(
                duplicate_ack(5840),
                after_timeout(open(1460, 11_680, 2)),
                "3.2 step 1",
            ),
            step(
                duplicate_ack(5840),
                after_timeout(recovering(7300, 2920)),
                "3.2 steps 2 and 3; no new data acknowledged yet",
            ),
            step(
                timeout(17_520),
                after_timeout(open(1460, 2920, 0)),
                "3.1, ssthresh held: the same segment times out again",
            ),
            step(new_ack(1460), open(2920, 2920, 0), "3.1 equation 2"),
            step(
                timeout(17_520),
                after_timeout(open(1460, 8760, 0)),
                "3.1 equation 4, a segment the timer has not resent",
            ),
        ],
    }
}

fn two_segment_floor() -> Trace {
    Trace {
        name: "the floor of two segments under ssthresh",
        steps: vec![
            step(
                timeout(2920),
                after_timeout(open(1460, 2920, 0)),
                "3.1 equation 4, the floor",
            ),
            step(new_ack(1460), open(2920, 2920, 0), "3.1 equation 2"),
            step(duplicate_ack(0), open(2920, 2920, 1), "3.2 step 1"),
            step(duplicate_ack(0), open(2920, 2920, 2), "3.2 step 1"),
            step(
                duplicate_ack(5843),
                recovering(7301, 2921),
                "3.2 steps 2 and 3, half of an odd flight size",
            ),
            step(new_ack(1460), open(2921, 2921, 0), "3.2 step 6"),
            step(duplicate_ack(1000), open(2921, 2921, 1), "3.2 step 1"),
            step(duplicate_ack(1000), open(2921, 2921, 2), "3.2 step 1"),
            step(
                duplicate_ack(1000),
                recovering(7300, 2920),
                "3.2 steps 2 and 3, equation 4, the floor",
            ),
        ],
    }
}

fn one_byte_minimum() -> Trace {
    Trace {
        name: "a window wider than a segment squared grows by one byte",
        steps: vec![
            step(
                duplicate_ack(8_526_404),
                open(4380, NO_THRESHOLD, 1),
                "3.2 step 1",
            ),
            step(
                duplicate_ack(8_526_404),
                open(4380, NO_THRESHOLD, 2),
                "3.2 step 1",
            ),
            step(
                duplicate_ack(8_526_404),
                recovering(4_267_582, 4_263_202),
                "3.2 steps 2 and 3",
            ),
            step(new_ack(1460), open(4_263_202, 4_263_202, 0), "3.2 step 6"),
            step(
                new_ack(1460),
                open(4_263_203, 4_263_202, 0),
                "3.1 equation 3, implementation note",
            ),
        ],
    }
}

fn slow_start_past_the_threshold() -> Trace {
    Trace {
        name: "slow start ends once cwnd passes ssthresh",
        steps: vec![
            step(
                timeout(11_680),
                after_timeout(open(1460, 5840, 0)),
                "3.1 equation 4 and the loss window",
            ),
            step(new_ack(4380), open(2920, 5840, 0), "3.1 equation 2"),
            step(new_ack(1), open(2921, 5840, 0), "3.1 equation 2"),
            step(new_ack(1460), open(4381, 5840, 0), "3.1 equation 2"),
            step(new_ack(1460), open(5841, 5840, 0), "3.1 equation 2"),
            step(new_ack(1460), open(6205, 5840, 0), "3.1 equation 3"),
        ],
    }
}

fn hand_worked_traces() -> Vec<Trace> {
    vec![
        slow_start_then_congestion_avoidance(),
        fast_retransmit_and_fast_recovery(),
        timeouts_in_and_after_recovery(),
        two_segment_floor(),
        one_byte_minimum(),
        slow_start_past_the_threshold(),
    ]
}

fn loss_threshold(flight_size: u32) -> u64 {
    u64::from(flight_size / 2).max(2 * u64::from(SMSS))
}

struct SequenceSender {
    snd_una: u64,
    duplicates_of_snd_una: u64,
    resent_by_the_timer: BTreeSet<u64>,
    cwnd: u64,
    ssthresh: u64,
}

impl SequenceSender {
    fn new() -> SequenceSender {
        SequenceSender {
            snd_una: 0,
            duplicates_of_snd_una: 0,
            resent_by_the_timer: BTreeSet::new(),
            cwnd: u64::from(INITIAL_WINDOW),
            ssthresh: u64::from(NO_THRESHOLD),
        }
    }

    fn receive_ack(&mut self, ack_number: u64, flight_size: u32) {
        let smss = u64::from(SMSS);
        if ack_number > self.snd_una {
            if self.duplicates_of_snd_una >= 3 {
                self.cwnd = self.ssthresh;
            } else if self.cwnd < self.ssthresh {
                self.cwnd += (ack_number - self.snd_una).min(smss);
            } else {
                self.cwnd += (smss * smss / self.cwnd).max(1);
            }
            self.snd_una = ack_number;
            self.duplicates_of_snd_una = 0;
        } else {
            self.duplicates_of_snd_una += 1;
            if self.duplicates_of_snd_una == 3 {
                self.ssthresh = loss_threshold(flight_size);
            }
            if self.duplicates_of_snd_una >= 3 {
                self.cwnd = self.ssthresh + self.duplicates_of_snd_una * smss;
            }
        }
    }

    fn timer_expires(&mut self, flight_size: u32) {
        if self.resent_by_the_timer.insert(self.snd_una) {
            self.ssthresh = loss_threshold(flight_size);
        }
        self.cwnd = u64::from(SMSS);
        self.duplicates_of_snd_una = 0;
    }

    fn see(&mut self, event: Seen) {
        match event {
            Seen::NewAck { acked_bytes } => {
                self.receive_ack(self.snd_una + u64::from(acked_bytes), 0);
            }
            Seen::DuplicateAck { flight_size } => self.receive_ack(self.snd_una, flight_size),
            Seen::Timeout { flight_size } => self.timer_expires(flight_size),
        }
    }

    fn disagreement(&self, window: Window) -> Option<String> {
        let agrees = u64::from(window.cwnd) == self.cwnd
            && u64::from(window.ssthresh) == self.ssthresh
            && u64::from(window.duplicate_acks) == self.duplicates_of_snd_una.min(3)
            && window.recovering == (self.duplicates_of_snd_una >= 3)
            && window.timed_out == self.resent_by_the_timer.contains(&self.snd_una);
        if agrees {
            None
        } else {
            Some(format!(
                "{window:?} against cwnd {} ssthresh {} duplicates {} snd_una {} resent {:?}",
                self.cwnd,
                self.ssthresh,
                self.duplicates_of_snd_una,
                self.snd_una,
                self.resent_by_the_timer.last()
            ))
        }
    }
}

fn duplicates_since_the_last_other_event(events: &[Seen]) -> usize {
    events
        .iter()
        .rev()
        .take_while(|event| matches!(event, Seen::DuplicateAck { .. }))
        .count()
}

fn broken_rule(events: &[Seen], windows: &[Window]) -> Option<String> {
    let smss = u64::from(SMSS);
    for (index, event) in events.iter().enumerate() {
        let before = windows[index];
        let after = windows[index + 1];
        let cwnd = u64::from(after.cwnd);
        let ssthresh = u64::from(after.ssthresh);
        let growth = cwnd.saturating_sub(u64::from(before.cwnd));
        let in_recovery = duplicates_since_the_last_other_event(&events[..=index]) >= 3;
        let broken = if cwnd < smss {
            Some("cwnd is below the loss window")
        } else if ssthresh < 2 * smss {
            Some("ssthresh is below two segments")
        } else if after.recovering != in_recovery {
            Some("fast recovery does not span the third duplicate to the next other event")
        } else {
            match *event {
                Seen::Timeout { flight_size } => {
                    let allowed = [u64::from(before.ssthresh), loss_threshold(flight_size)];
                    if cwnd != smss {
                        Some("cwnd after a timeout is not the loss window")
                    } else if !allowed.contains(&ssthresh) {
                        Some("a timeout set ssthresh to neither equation 4 nor its old value")
                    } else {
                        None
                    }
                }
                Seen::DuplicateAck { flight_size } => {
                    if !after.recovering
                        && (after.cwnd, after.ssthresh) != (before.cwnd, before.ssthresh)
                    {
                        Some("one of the first two duplicates changed cwnd or ssthresh")
                    } else if after.recovering
                        && !before.recovering
                        && ssthresh != loss_threshold(flight_size)
                    {
                        Some("the third duplicate did not set ssthresh by equation 4")
                    } else if after.recovering && !before.recovering && cwnd != ssthresh + 3 * smss
                    {
                        Some("the third duplicate did not set cwnd to ssthresh plus three segments")
                    } else if before.recovering
                        && (growth != smss || after.ssthresh != before.ssthresh)
                    {
                        Some("a further duplicate did not add one segment")
                    } else {
                        None
                    }
                }
                Seen::NewAck { acked_bytes } => {
                    let squared = smss * smss;
                    let before_cwnd = u64::from(before.cwnd);
                    if after.ssthresh != before.ssthresh {
                        Some("an acknowledgement of new data changed ssthresh")
                    } else if before.recovering {
                        (cwnd != ssthresh).then_some("recovery did not end at ssthresh")
                    } else if growth == 0 || growth > smss {
                        Some("growth is not between one byte and one segment")
                    } else if before.cwnd < before.ssthresh {
                        (growth != u64::from(acked_bytes).min(smss))
                            .then_some("slow start did not add the bytes acknowledged")
                    } else if growth > 1 && growth * before_cwnd > squared {
                        Some("congestion avoidance added more than equation 3")
                    } else if (growth + 1) * before_cwnd <= squared {
                        Some("congestion avoidance added less than equation 3")
                    } else {
                        None
                    }
                }
            }
        };
        if let Some(rule) = broken {
            return Some(format!(
                "event {index} {event:?}: {rule}: {before:?} to {after:?}"
            ));
        }
    }
    None
}

fn acks(count: usize) -> Vec<Seen> {
    vec![Seen::NewAck { acked_bytes: SMSS }; count]
}

fn duplicates(count: usize, flight_size: u32) -> Vec<Seen> {
    vec![Seen::DuplicateAck { flight_size }; count]
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "events.csv", &csv(&generated_events()));
}

#[test]
fn every_step_of_the_hand_worked_traces_gives_the_state_derived_from_rfc_5681() {
    for trace in hand_worked_traces() {
        let events: Vec<Seen> = trace.steps.iter().map(|step| step.event).collect();
        assert_eq!(
            window_of(&[]),
            open(INITIAL_WINDOW, NO_THRESHOLD, 0),
            "{}",
            trace.name
        );
        for (index, step) in trace.steps.iter().enumerate() {
            assert_eq!(
                window_of(&events[..=index]),
                step.after,
                "{}, step {} ({:?}), RFC 5681 section {}",
                trace.name,
                index + 1,
                step.event,
                step.rule
            );
        }
    }
}

#[test]
fn hand_worked_traces_break_no_rule_and_match_the_sequence_number_sender() {
    for trace in hand_worked_traces() {
        let events: Vec<Seen> = trace.steps.iter().map(|step| step.event).collect();
        let mut windows = vec![open(INITIAL_WINDOW, NO_THRESHOLD, 0)];
        windows.extend(trace.steps.iter().map(|step| step.after));
        assert_eq!(broken_rule(&events, &windows), None, "{}", trace.name);
        let mut sender = SequenceSender::new();
        for step in &trace.steps {
            sender.see(step.event);
            assert_eq!(sender.disagreement(step.after), None, "{}", trace.name);
        }
    }
}

#[test]
fn window_after_the_instance_matches_the_sequence_number_sender() {
    let mut sender = SequenceSender::new();
    for event in generated_events() {
        sender.see(event);
    }
    let windows = rfc_series::block_on(run());
    assert_eq!(windows.len(), 1);
    assert_eq!(sender.disagreement(windows[0]), None);
}

#[test]
fn prefixes_spread_over_the_instance_match_the_sequence_number_sender() {
    let events = generated_events();
    let mut sender = SequenceSender::new();
    let mut compared = 0;
    let mut in_recovery = 0;
    let mut timed_out = 0;
    for (index, event) in events.iter().enumerate() {
        sender.see(*event);
        let length = index + 1;
        if length % SAMPLED_EVERY == 0 || matches!(event, Seen::Timeout { .. }) {
            let window = window_of(&events[..length]);
            assert_eq!(sender.disagreement(window), None, "after {length} events");
            compared += 1;
            in_recovery += usize::from(window.recovering);
            timed_out += usize::from(window.timed_out);
        }
    }
    assert!(compared >= EVENTS / SAMPLED_EVERY + 20, "{compared}");
    assert!(in_recovery >= 20, "{in_recovery}");
    assert!(timed_out >= 20, "{timed_out}");
}

#[test]
fn the_first_events_of_the_instance_break_no_rule() {
    let events = &generated_events()[..400];
    assert_eq!(broken_rule(events, &windows_after_each_event(events)), None);
}

#[test]
fn segment_size_is_the_documented_one() {
    assert_eq!(smss(), SMSS);
}

#[test]
fn starts_with_three_segments_and_no_threshold() {
    let window = window_of(&[]);
    assert_eq!(window.cwnd, INITIAL_WINDOW);
    assert_eq!(window.ssthresh, u32::MAX);
}

#[test]
fn slow_start_adds_one_segment_per_full_sized_ack() {
    for count in [1, 2, 50] {
        assert_eq!(
            window_of(&acks(count)).cwnd,
            INITIAL_WINDOW + count as u32 * SMSS
        );
    }
}

#[test]
fn slow_start_adds_no_more_than_the_bytes_acknowledged() {
    let small = Seen::NewAck { acked_bytes: 100 };
    let large = Seen::NewAck {
        acked_bytes: 3 * SMSS,
    };
    assert_eq!(window_of(&[small]).cwnd, INITIAL_WINDOW + 100);
    assert_eq!(window_of(&[large]).cwnd, INITIAL_WINDOW + SMSS);
}

#[test]
fn two_duplicate_acks_change_nothing_but_the_count() {
    let window = window_of(&duplicates(2, 20 * SMSS));
    assert_eq!(window.cwnd, INITIAL_WINDOW);
    assert_eq!(window.ssthresh, u32::MAX);
    assert_eq!(window.duplicate_acks, 2);
    assert!(!window.recovering);
}

#[test]
fn third_duplicate_ack_halves_the_flight_and_inflates_by_three_segments() {
    let window = window_of(&duplicates(3, 20 * SMSS));
    assert_eq!(window.ssthresh, 10 * SMSS);
    assert_eq!(window.cwnd, 13 * SMSS);
    assert!(window.recovering);
}

#[test]
fn the_duplicate_count_stays_at_three_during_fast_recovery() {
    for count in [3, 4, 9] {
        let window = window_of(&duplicates(count, 20 * SMSS));
        assert!(window.recovering);
        assert_eq!(window.duplicate_acks, 3);
    }
}

#[test]
fn threshold_is_never_below_two_segments() {
    assert_eq!(window_of(&duplicates(3, 3 * SMSS)).ssthresh, 2 * SMSS);
    assert_eq!(
        window_of(&duplicates(3, 4 * SMSS + 2)).ssthresh,
        2 * SMSS + 1
    );
    let timeout = Seen::Timeout {
        flight_size: 3 * SMSS,
    };
    assert_eq!(window_of(&[timeout]).ssthresh, 2 * SMSS);
    assert_eq!(
        window_of(&[Seen::Timeout { flight_size: 0 }]).ssthresh,
        2 * SMSS
    );
}

#[test]
fn each_further_duplicate_ack_inflates_by_one_segment_and_a_new_ack_deflates() {
    let mut events = duplicates(5, 20 * SMSS);
    assert_eq!(window_of(&events).cwnd, 15 * SMSS);
    events.extend(acks(1));
    let window = window_of(&events);
    assert_eq!(window.cwnd, 10 * SMSS);
    assert_eq!(window.ssthresh, 10 * SMSS);
    assert_eq!(window.duplicate_acks, 0);
    assert!(!window.recovering);
}

#[test]
fn a_new_ack_resets_the_duplicate_count() {
    let mut events = duplicates(2, 20 * SMSS);
    events.extend(acks(1));
    events.extend(duplicates(2, 20 * SMSS));
    let window = window_of(&events);
    assert!(!window.recovering);
    assert_eq!(window.duplicate_acks, 2);
    assert_eq!(window.cwnd, INITIAL_WINDOW + SMSS);
}

#[test]
fn congestion_avoidance_adds_a_segment_squared_over_the_window() {
    let mut events = duplicates(3, 20 * SMSS);
    events.extend(acks(2));
    assert_eq!(window_of(&events).cwnd, 10 * SMSS + SMSS / 10);
    events.extend(acks(1));
    let grown = 10 * SMSS + SMSS / 10;
    assert_eq!(window_of(&events).cwnd, grown + SMSS * SMSS / grown);
}

#[test]
fn congestion_avoidance_adds_at_least_one_byte() {
    let wide = 2 * SMSS * SMSS + 2;
    let mut events = duplicates(3, 2 * wide);
    events.extend(acks(2));
    assert_eq!(window_of(&events).cwnd, wide + 1);
}

#[test]
fn timeout_restarts_from_one_segment_with_half_the_flight_as_threshold() {
    let mut events = acks(30);
    events.push(Seen::Timeout {
        flight_size: 24 * SMSS,
    });
    let window = window_of(&events);
    assert_eq!(window.cwnd, SMSS);
    assert_eq!(window.ssthresh, 12 * SMSS);
    events.extend(acks(3));
    assert_eq!(window_of(&events).cwnd, 4 * SMSS);
}

#[test]
fn a_repeated_timeout_holds_the_threshold_until_new_data_is_acknowledged() {
    let first = Seen::Timeout {
        flight_size: 24 * SMSS,
    };
    let second = Seen::Timeout {
        flight_size: 8 * SMSS,
    };
    assert_eq!(window_of(&[first, second]).ssthresh, 12 * SMSS);
    assert_eq!(window_of(&[first, second, second]).ssthresh, 12 * SMSS);
    let mut events = vec![first];
    events.extend(acks(1));
    events.push(second);
    assert_eq!(window_of(&events).ssthresh, 4 * SMSS);
}

#[test]
fn duplicate_acks_between_two_timeouts_do_not_release_the_threshold() {
    let mut events = vec![Seen::Timeout {
        flight_size: 24 * SMSS,
    }];
    events.extend(duplicates(3, 10 * SMSS));
    let window = window_of(&events);
    assert!(window.recovering);
    assert!(window.timed_out);
    assert_eq!(window.ssthresh, 5 * SMSS);
    events.push(Seen::Timeout {
        flight_size: 30 * SMSS,
    });
    let window = window_of(&events);
    assert_eq!(window.cwnd, SMSS);
    assert_eq!(window.ssthresh, 5 * SMSS);
}

#[test]
fn timeout_ends_fast_recovery() {
    let mut events = duplicates(4, 20 * SMSS);
    events.push(Seen::Timeout {
        flight_size: 16 * SMSS,
    });
    let window = window_of(&events);
    assert_eq!(window.cwnd, SMSS);
    assert_eq!(window.ssthresh, 8 * SMSS);
    assert_eq!(window.duplicate_acks, 0);
    assert!(!window.recovering);
}

#[test]
fn folds_n_events_into_one_window_in_linear_time() {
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

fn event() -> impl Strategy<Value = Seen> {
    prop_oneof![
        5 => (1..=3 * SMSS).prop_map(|acked_bytes| Seen::NewAck { acked_bytes }),
        4 => (0..=60 * SMSS).prop_map(|flight_size| Seen::DuplicateAck { flight_size }),
        1 => (0..=60 * SMSS).prop_map(|flight_size| Seen::Timeout { flight_size }),
    ]
}

proptest! {
    #![proptest_config(common::seeded(96, 5681))]

    #[test]
    fn random_events_break_no_rule_of_rfc_5681(
        events in proptest::collection::vec(event(), 0..=40),
    ) {
        prop_assert_eq!(broken_rule(&events, &windows_after_each_event(&events)), None);
    }

    #[test]
    fn matches_the_sequence_number_sender_after_every_random_event(
        events in proptest::collection::vec(event(), 0..=40),
    ) {
        let windows = windows_after_each_event(&events);
        let mut sender = SequenceSender::new();
        prop_assert_eq!(sender.disagreement(windows[0]), None);
        for (event, window) in events.iter().zip(&windows[1..]) {
            sender.see(*event);
            prop_assert_eq!(sender.disagreement(*window), None);
        }
    }
}
