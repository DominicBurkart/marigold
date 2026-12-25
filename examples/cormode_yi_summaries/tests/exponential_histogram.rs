#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{analyze, assert_committed, cases, instance, pairs, read_pairs, SplitMix64};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::exponential_histogram::{
    arrive, empty, run, run_in, Bucket, Tick, WindowCount, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const WINDOW: u32 = 4096;
const KEPT_PER_SIZE: u32 = 4;
const CAPACITY: usize = 64;
const HEADER: &str = "time,bit";

fn generated_ticks() -> Vec<(u32, u32)> {
    let mut generator = SplitMix64::new(2002);
    let mut ticks = Vec::new();
    while ticks.len() < ROWS {
        let eighths = [1, 4, 7][generator.below(3) as usize];
        let burst = 200 + generator.below(1800) as usize;
        for _ in 0..burst.min(ROWS - ticks.len()) {
            let bit = (generator.below(8) < eighths) as u32;
            ticks.push((ticks.len() as u32, bit));
        }
    }
    ticks
}

fn read_ticks() -> Vec<(u32, u32)> {
    read_pairs(Path::new(INSTANCE_DIR), "ticks.csv", HEADER)
}

fn ones_in_the_window(ticks: &[(u32, u32)]) -> u32 {
    let now = ticks.last().map_or(0, |&(time, _)| time);
    ticks
        .iter()
        .filter(|&&(time, bit)| bit == 1 && time + WINDOW > now)
        .count() as u32
}

fn live(buckets: &[Bucket]) -> &[Bucket] {
    let length = buckets.iter().filter(|bucket| bucket.size > 0).count();
    assert!(buckets[..length].iter().all(|bucket| bucket.size > 0));
    &buckets[..length]
}

fn assert_structure(seen: &[(u32, u32)], buckets: &[Bucket]) {
    let buckets = live(buckets);
    let exact = ones_in_the_window(seen);
    let now = seen.last().unwrap().0;
    assert!(buckets.iter().all(|bucket| bucket.size.is_power_of_two()));
    assert!(buckets.iter().all(|bucket| bucket.newest + WINDOW > now));
    assert!(buckets.windows(2).all(|pair| pair[0].size <= pair[1].size));
    assert!(buckets
        .windows(2)
        .all(|pair| pair[0].newest > pair[1].newest));
    let oldest = buckets.last().map_or(0, |bucket| bucket.size);
    let mut size = 1;
    while size <= oldest {
        let same = buckets.iter().filter(|bucket| bucket.size == size).count() as u32;
        assert!(same <= KEPT_PER_SIZE + 1, "{same} buckets of size {size}");
        assert!(
            size == oldest || same >= KEPT_PER_SIZE,
            "{same} buckets of size {size}"
        );
        size *= 2;
    }
    let total: u32 = buckets.iter().map(|bucket| bucket.size).sum();
    assert!(total >= exact && total - oldest < exact.max(1));
    assert_eq!(buckets.is_empty(), exact == 0);
}

fn assert_estimate(ticks: &[(u32, u32)], found: &WindowCount) {
    let exact = ones_in_the_window(ticks);
    let miss = found.estimate.abs_diff(exact);
    assert!(
        miss <= found.uncertainty,
        "{} against {exact}",
        found.estimate
    );
    assert!(
        (KEPT_PER_SIZE + 2) * miss <= exact,
        "{} against {exact} is off by more than one part in {}",
        found.estimate,
        KEPT_PER_SIZE + 2
    );
    assert!((found.buckets as usize) < CAPACITY);
}

fn run_on(ticks: &[(u32, u32)]) -> Vec<WindowCount> {
    let dir = instance(&[("ticks.csv", pairs(HEADER, ticks))]);
    block_on(run_in(dir.path()))
}

fn ticks_with_gaps() -> impl Strategy<Value = Vec<(u32, u32)>> {
    proptest::collection::vec((0u32..700, 0u32..=1, 0u32..=1), 1..=400).prop_map(|steps| {
        let mut time = 0;
        steps
            .into_iter()
            .map(|(gap, jump, bit)| {
                time += 1 + gap * jump * (gap % 2);
                (time, bit)
            })
            .collect()
    })
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "ticks.csv",
        &pairs(HEADER, &generated_ticks()),
    );
}

#[test]
fn pushes_at_least_ten_thousand_ticks() {
    assert!(read_ticks().len() >= 10_000);
}

#[test]
fn count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six() {
    let ticks = read_ticks();
    assert!(ticks.len() > 2 * WINDOW as usize);
    assert!(ones_in_the_window(&ticks) > 1000);
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert!(found[0].uncertainty > 0);
    assert_estimate(&ticks, &found[0]);
}

#[test]
fn buckets_of_the_instance_keep_their_structure_as_the_window_slides() {
    let ticks = read_ticks();
    let mut buckets = empty();
    let mut most = 0;
    for (seen, &(time, bit)) in ticks.iter().enumerate() {
        buckets = arrive(
            buckets,
            Tick {
                time,
                bit: bit as u8,
            },
        );
        most = most.max(live(&buckets).len());
        if (seen + 1) % 499 == 0 || seen + 1 == ticks.len() {
            assert_structure(&ticks[..=seen], &buckets);
        }
    }
    assert!(
        most <= 55,
        "{most} buckets, above the bound for this window"
    );
    assert_eq!(live(&buckets).len() as u32, block_on(run())[0].buckets);
}

#[test]
fn six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time() {
    let ticks: Vec<(u32, u32)> = vec![(1, 1), (2, 0), (3, 1), (4, 1), (5, 1), (6, 1), (9, 1)];
    let buckets = ticks.iter().fold(empty(), |buckets, &(time, bit)| {
        arrive(
            buckets,
            Tick {
                time,
                bit: bit as u8,
            },
        )
    });
    let expected = [
        Bucket { size: 1, newest: 9 },
        Bucket { size: 1, newest: 6 },
        Bucket { size: 1, newest: 5 },
        Bucket { size: 1, newest: 4 },
        Bucket { size: 2, newest: 3 },
    ];
    assert_eq!(live(&buckets), &expected[..]);
    assert_eq!(
        run_on(&ticks),
        [WindowCount {
            estimate: 5,
            uncertainty: 1,
            buckets: 5
        }]
    );
}

#[test]
fn a_one_leaves_the_count_when_its_time_leaves_the_window() {
    let inside = [(10, 1), (10 + WINDOW - 1, 0)];
    assert_eq!(
        run_on(&inside),
        [WindowCount {
            estimate: 1,
            uncertainty: 0,
            buckets: 1
        }]
    );
    let outside = [(10, 1), (10 + WINDOW, 0)];
    assert_eq!(
        run_on(&outside),
        [WindowCount {
            estimate: 0,
            uncertainty: 0,
            buckets: 0
        }]
    );
}

#[test]
#[should_panic(expected = "passed its capacity of 64 buckets")]
fn a_histogram_that_needs_a_65th_bucket_panics_and_drops_nothing() {
    let mut full = empty();
    for (slot, bucket) in full.iter_mut().enumerate() {
        *bucket = Bucket {
            size: 1 << (slot / 5),
            newest: 1000 - slot as u32,
        };
    }
    arrive(full, Tick { time: 1001, bit: 1 });
}

#[test]
fn zeros_may_share_a_time_with_a_one() {
    assert_eq!(
        run_on(&[(5, 0), (5, 1), (5, 0), (6, 1)]),
        [WindowCount {
            estimate: 2,
            uncertainty: 0,
            buckets: 2
        }]
    );
}

#[test]
fn an_empty_file_gives_a_count_of_zero() {
    assert_eq!(
        run_on(&[]),
        [WindowCount {
            estimate: 0,
            uncertainty: 0,
            buckets: 0
        }]
    );
}

#[test]
#[should_panic(expected = "a tick's bit must be 0 or 1")]
fn a_bit_other_than_zero_or_one_panics() {
    arrive(empty(), Tick { time: 1, bit: 2 });
}

#[test]
#[should_panic(expected = "a one must be later than the one before it")]
fn a_second_one_at_the_same_time_panics() {
    let one = arrive(empty(), Tick { time: 9, bit: 1 });
    arrive(one, Tick { time: 9, bit: 1 });
}

#[test]
#[should_panic(expected = "a one must be later than the one before it")]
fn a_one_earlier_than_the_one_before_it_panics() {
    let one = arrive(empty(), Tick { time: 9, bit: 1 });
    arrive(one, Tick { time: 8, bit: 1 });
}

#[test]
fn analyzer_reports_linear_time_and_one_count() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "fold(...): 1",
            "map(...): 1"
        ]
    );
    assert_eq!(report.time, "O(n)");
}

#[test]
fn scan_of_the_buckets_per_tick_is_counted_as_one_step_gap_issue_416() {
    assert_eq!(analyze(SOURCE).exact_time, "O(2n)");
}

#[test]
fn space_for_up_to_64_buckets_is_reported_as_constant_gap_issue_501() {
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(3)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn count_is_within_its_uncertainty_on_random_files_with_gaps(ticks in ticks_with_gaps()) {
        let found = run_on(&ticks);
        prop_assert_eq!(found.len(), 1);
        assert_estimate(&ticks, &found[0]);
    }

    #[test]
    fn buckets_keep_their_structure_on_random_streams_with_gaps(ticks in ticks_with_gaps()) {
        let mut buckets = empty();
        for (seen, &(time, bit)) in ticks.iter().enumerate() {
            buckets = arrive(buckets, Tick { time, bit: bit as u8 });
            assert_structure(&ticks[..=seen], &buckets);
        }
    }
}
