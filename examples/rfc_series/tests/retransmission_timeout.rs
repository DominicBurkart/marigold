#![cfg(feature = "io")]

mod common;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::retransmission_timeout::{
    clock_granularity_nanos, minimum_rto_micros, run, run_in, Timer, INSTANCE_DIR, SOURCE,
};

const SAMPLES: usize = 10_000;
const ONE_SECOND_MICROS: f64 = 1_000_000.0;
const GRANULARITY_MICROS: f64 = 1_000.0;
const SRTT_ERROR_NANOS: f64 = 8.0;
const RTTVAR_ERROR_NANOS: f64 = 12.0;
const RTTVAR_OVER_NANOS: f64 = 8.0;
const RTO_SHORT_MICROS: f64 = (SRTT_ERROR_NANOS + 4.0 * RTTVAR_ERROR_NANOS) / 1000.0;
const RTO_OVER_MICROS: f64 = 1.0 + 4.0 * RTTVAR_OVER_NANOS / 1000.0;

#[derive(Clone, Copy, Debug)]
struct Taken {
    rtt_micros: u64,
    retransmitted: bool,
}

struct RealTimer {
    srtt: f64,
    rttvar: f64,
    rto: f64,
}

fn generated_samples() -> Vec<Taken> {
    let mut random = common::Lcg::new(6298);
    (0..SAMPLES)
        .map(|index| {
            let base = if index < SAMPLES / 2 { 20_000 } else { 250_000 };
            let rtt_micros = u64::from(base + random.below(3 * base));
            let retransmitted = random.below(10) == 0;
            Taken {
                rtt_micros: if retransmitted {
                    4 * rtt_micros
                } else {
                    rtt_micros
                },
                retransmitted,
            }
        })
        .collect()
}

fn csv(samples: &[Taken]) -> String {
    let mut text = String::from("rtt_micros,retransmitted\n");
    for sample in samples {
        text.push_str(&format!("{},{}\n", sample.rtt_micros, sample.retransmitted));
    }
    text
}

fn timer_over_the_reals(samples: &[Taken]) -> Option<RealTimer> {
    let mut state: Option<(f64, f64)> = None;
    for sample in samples.iter().filter(|sample| !sample.retransmitted) {
        let r = sample.rtt_micros as f64;
        state = Some(match state {
            None => (r, r / 2.0),
            Some((srtt, rttvar)) => (
                0.875 * srtt + 0.125 * r,
                0.75 * rttvar + 0.25 * (srtt - r).abs(),
            ),
        });
    }
    state.map(|(srtt, rttvar)| RealTimer {
        srtt,
        rttvar,
        rto: (srtt + GRANULARITY_MICROS.max(4.0 * rttvar)).max(ONE_SECOND_MICROS),
    })
}

fn timer_of(samples: &[Taken]) -> Timer {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "samples.csv", &csv(samples));
    let timers = rfc_series::block_on(run_in(dir.path()));
    assert_eq!(timers.len(), 1);
    timers[0]
}

fn once(rtt_micros: u64) -> Taken {
    Taken {
        rtt_micros,
        retransmitted: false,
    }
}

fn check(timer: Timer, samples: &[Taken]) -> Result<(), String> {
    let Some(real) = timer_over_the_reals(samples) else {
        return if timer.measured || timer.rto_micros != 1_000_000 {
            Err(format!("{timer:?} without a measurement"))
        } else {
            Ok(())
        };
    };
    let srtt_short = real.srtt * 1000.0 - timer.srtt_nanos as f64;
    let rttvar_over = timer.rttvar_nanos as f64 - real.rttvar * 1000.0;
    let rto_over = timer.rto_micros as f64 - real.rto;
    if timer.measured
        && (-0.01..SRTT_ERROR_NANOS).contains(&srtt_short)
        && (-RTTVAR_ERROR_NANOS..RTTVAR_OVER_NANOS).contains(&rttvar_over)
        && (-RTO_SHORT_MICROS..RTO_OVER_MICROS).contains(&rto_over)
    {
        Ok(())
    } else {
        Err(format!(
            "{timer:?} against srtt {} rttvar {} rto {}",
            real.srtt, real.rttvar, real.rto
        ))
    }
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "samples.csv", &csv(&generated_samples()));
}

#[test]
fn timer_of_the_instance_matches_the_rules_over_the_reals() {
    let samples = generated_samples();
    assert!(samples.iter().any(|sample| sample.retransmitted));
    let timers = rfc_series::block_on(run());
    assert_eq!(timers.len(), 1);
    assert!(timers[0].rto_micros > 1_000_000);
    assert_eq!(check(timers[0], &samples), Ok(()));
}

#[test]
fn granularity_and_minimum_are_the_documented_ones() {
    assert_eq!(
        clock_granularity_nanos() as f64,
        GRANULARITY_MICROS * 1000.0
    );
    assert_eq!(minimum_rto_micros() as f64, ONE_SECOND_MICROS);
}

#[test]
fn timer_of_the_first_half_of_the_instance_rests_on_the_one_second_floor() {
    let samples = &generated_samples()[..SAMPLES / 2];
    let timer = timer_of(samples);
    assert_eq!(timer.rto_micros, 1_000_000);
    assert!(timer.srtt_nanos + 4 * timer.rttvar_nanos < 500_000_000);
    assert_eq!(check(timer, samples), Ok(()));
}

#[test]
fn timeout_is_one_second_until_a_measurement_is_made() {
    let expected = Timer {
        measured: false,
        srtt_nanos: 0,
        rttvar_nanos: 0,
        rto_micros: 1_000_000,
    };
    assert_eq!(timer_of(&[]), expected);
    let ambiguous = Taken {
        rtt_micros: 700_000,
        retransmitted: true,
    };
    assert_eq!(timer_of(&[ambiguous, ambiguous]), expected);
}

#[test]
fn first_measurement_sets_the_timeout_to_three_round_trips() {
    assert_eq!(
        timer_of(&[once(400_000)]),
        Timer {
            measured: true,
            srtt_nanos: 400_000_000,
            rttvar_nanos: 200_000_000,
            rto_micros: 1_200_000,
        }
    );
}

#[test]
fn second_measurement_updates_the_variation_from_the_old_smoothed_time() {
    assert_eq!(
        timer_of(&[once(400_000), once(800_000)]),
        Timer {
            measured: true,
            srtt_nanos: 450_000_000,
            rttvar_nanos: 250_000_000,
            rto_micros: 1_450_000,
        }
    );
}

#[test]
fn a_timeout_below_one_second_is_raised_to_one_second() {
    assert_eq!(timer_of(&[once(100_000)]).rto_micros, 1_000_000);
    assert_eq!(timer_of(&[once(333_333)]).rto_micros, 1_000_000);
    assert_eq!(timer_of(&[once(333_334)]).rto_micros, 1_000_002);
}

#[test]
fn a_part_of_a_microsecond_rounds_the_timeout_up() {
    assert_eq!(
        timer_of(&[once(400_000), once(800_001)]),
        Timer {
            measured: true,
            srtt_nanos: 450_000_125,
            rttvar_nanos: 250_000_250,
            rto_micros: 1_450_002,
        }
    );
    assert_eq!(
        timer_of(&[once(400_000), once(800_008)]),
        Timer {
            measured: true,
            srtt_nanos: 450_001_000,
            rttvar_nanos: 250_002_000,
            rto_micros: 1_450_009,
        }
    );
    assert_eq!(
        timer_of(&[once(2_000_000), once(2_000_001)]).rto_micros,
        5_000_002
    );
}

#[test]
fn a_steady_round_trip_leaves_one_clock_tick_of_margin() {
    let steady = vec![once(2_000_000); 200];
    let timer = timer_of(&steady);
    assert_eq!(timer.srtt_nanos, 2_000_000_000);
    assert_eq!(timer.rttvar_nanos, 0);
    assert_eq!(timer.rto_micros, 2_001_000);
}

#[test]
fn the_clock_tick_takes_over_once_four_variations_are_smaller() {
    for count in 20..=35 {
        let steady = vec![once(1_000_000); count];
        assert_eq!(check(timer_of(&steady), &steady), Ok(()));
    }
    assert!(timer_of(&[once(1_000_000); 27]).rto_micros > 1_001_000);
    assert_eq!(timer_of(&[once(1_000_000); 29]).rto_micros, 1_001_000);
}

#[test]
fn samples_from_retransmitted_segments_are_not_used() {
    let samples = &generated_samples()[..500];
    let unambiguous: Vec<Taken> = samples
        .iter()
        .copied()
        .filter(|sample| !sample.retransmitted)
        .collect();
    assert!(unambiguous.len() < samples.len());
    assert_eq!(timer_of(samples), timer_of(&unambiguous));
}

#[test]
fn filters_n_samples_and_returns_one_timer_in_linear_time() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "filter(...): 0 to $n",
            "fold(...): 1 to 1"
        ]
    );
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
}

fn sample() -> impl Strategy<Value = Taken> {
    (1u64..=5_000_000, proptest::bool::weighted(0.2)).prop_map(|(rtt_micros, retransmitted)| {
        Taken {
            rtt_micros,
            retransmitted,
        }
    })
}

proptest! {
    #![proptest_config(common::seeded(64, 6298))]

    #[test]
    fn matches_the_rules_over_the_reals_on_random_samples(
        samples in proptest::collection::vec(sample(), 0..=60),
    ) {
        prop_assert_eq!(check(timer_of(&samples), &samples), Ok(()));
    }
}
