#![cfg(feature = "io")]

mod common;

use std::path::Path;

use common::{analyze, assert_committed, cases, column, instance, read_column, shuffled};
use cormode_yi_summaries::block_on;
use cormode_yi_summaries::greenwald_khanna::{
    band, compress, empty, insert, quantile, run, run_in, Quartiles, Reading, Tuple, INSTANCE_DIR,
    SOURCE,
};
use proptest::prelude::*;

const ROWS: usize = 10_000;
const CAPACITY: usize = 128;
const TWO_EPSILON_INVERSE: u32 = 16;

fn generated_values() -> Vec<u32> {
    shuffled(2001, (0..ROWS as u32).map(|row| 3 * row + 1).collect())
}

fn read_values() -> Vec<u32> {
    read_column(Path::new(INSTANCE_DIR), "readings.csv", "value")
}

fn sorted(values: &[u32]) -> Vec<u32> {
    let mut sorted = values.to_vec();
    sorted.sort_unstable();
    sorted
}

fn ranks_of(sorted: &[u32], value: u32) -> (u32, u32) {
    let below = sorted.partition_point(|&other| other < value) as u32;
    let up_to = sorted.partition_point(|&other| other <= value) as u32;
    assert!(up_to > below, "{value} is not in the input");
    (below + 1, up_to)
}

fn rank_error(sorted: &[u32], value: u32, rank: u32) -> u32 {
    let (lowest, highest) = ranks_of(sorted, value);
    lowest
        .saturating_sub(rank)
        .max(rank.saturating_sub(highest))
}

fn allowed_error(count: u32) -> u32 {
    count / TWO_EPSILON_INVERSE / 2
}

fn live(summary: &[Tuple]) -> &[Tuple] {
    let length = summary.iter().filter(|tuple| tuple.gap > 0).count();
    assert!(summary[..length].iter().all(|tuple| tuple.gap > 0));
    &summary[..length]
}

fn summarize(values: &[u32]) -> [Tuple; CAPACITY] {
    values.iter().fold(empty(), |summary, &value| {
        insert(summary, Reading { value })
    })
}

fn assert_invariants(seen: &[u32], summary: &[Tuple]) {
    let sorted = sorted(seen);
    let tuples = live(summary);
    let count = seen.len() as u32;
    assert_eq!(tuples.iter().map(|tuple| tuple.gap).sum::<u32>(), count);
    assert!(tuples.windows(2).all(|pair| pair[0].value <= pair[1].value));
    if let (Some(first), Some(last)) = (tuples.first(), tuples.last()) {
        assert_eq!((first.value, first.delta), (sorted[0], 0));
        assert_eq!((last.value, last.delta), (sorted[sorted.len() - 1], 0));
    }
    let mut lowest = 0;
    for tuple in tuples {
        lowest += tuple.gap;
        let (first_rank, last_rank) = ranks_of(&sorted, tuple.value);
        assert!(
            lowest <= last_rank,
            "the lowest rank of {} is too high",
            tuple.value
        );
        assert!(
            lowest + tuple.delta >= first_rank,
            "the highest rank of {} is too low",
            tuple.value
        );
        assert!(
            tuple.gap + tuple.delta <= (count / TWO_EPSILON_INVERSE).max(1),
            "the tuple of {} is wider than 2 epsilon n",
            tuple.value
        );
    }
}

fn assert_quartiles(values: &[u32], found: &Quartiles) {
    let sorted = sorted(values);
    let count = values.len() as u32;
    assert_eq!(found.count, count);
    let asked = [
        (found.lower, count.div_ceil(4)),
        (found.median, count.div_ceil(2)),
        (found.upper, (3 * count).div_ceil(4)),
    ];
    for (value, rank) in asked {
        let error = rank_error(&sorted, value, rank);
        assert!(
            error <= allowed_error(count),
            "rank {rank} was answered with {value}, {error} ranks away"
        );
    }
}

fn summary_of(tuples: &[(u32, u32, u32)]) -> [Tuple; CAPACITY] {
    let mut summary = empty();
    for (slot, &(value, gap, delta)) in tuples.iter().enumerate() {
        summary[slot] = Tuple { value, gap, delta };
    }
    summary
}

fn compressed(tuples: &[(u32, u32, u32)]) -> Vec<(u32, u32, u32)> {
    let before = summary_of(tuples);
    assert_eq!(
        tuples.iter().map(|tuple| tuple.1).sum::<u32>(),
        320,
        "the worked cases are for n = 320, where 2 epsilon n = 20"
    );
    live(&compress(before))
        .iter()
        .map(|tuple| (tuple.value, tuple.gap, tuple.delta))
        .collect()
}

fn bands_at(limit: u32) -> Vec<u32> {
    (0..=limit).map(|delta| band(delta, limit)).collect()
}

fn run_on(values: &[u32]) -> Vec<Quartiles> {
    let dir = instance(&[("readings.csv", column("value", values))]);
    block_on(run_in(dir.path()))
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "readings.csv",
        &column("value", &generated_values()),
    );
}

#[test]
fn pushes_at_least_ten_thousand_readings() {
    assert!(read_values().len() >= 10_000);
}

#[test]
fn quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks() {
    let values = read_values();
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_eq!(allowed_error(values.len() as u32), 312);
    assert_quartiles(&values, &found[0]);
}

#[test]
fn summary_of_the_instance_brackets_every_stored_rank_as_it_grows() {
    let values = read_values();
    let mut summary = empty();
    for (seen, &value) in values.iter().enumerate() {
        summary = insert(summary, Reading { value });
        if (seen + 1) % 997 == 0 || seen + 1 == values.len() {
            assert_invariants(&values[..=seen], &summary);
        }
    }
    assert_eq!(live(&summary).len() as u32, block_on(run())[0].tuples);
}

#[test]
fn every_97th_rank_of_the_instance_is_answered_within_epsilon_n() {
    let values = read_values();
    let sorted = sorted(&values);
    let summary = summarize(&values);
    let count = values.len() as u32;
    for rank in (1..=count).step_by(97) {
        let value = quantile(&summary, rank);
        assert!(rank_error(&sorted, value, rank) <= allowed_error(count));
    }
}

#[test]
fn bands_of_every_delta_at_sixteen_and_at_twenty_are_the_hand_worked_ones() {
    assert_eq!(
        bands_at(16),
        [5, 4, 4, 4, 4, 4, 4, 4, 4, 3, 3, 3, 3, 2, 2, 1, 0]
    );
    assert_eq!(
        bands_at(20),
        [5, 4, 4, 4, 4, 4, 4, 4, 4, 3, 3, 3, 3, 3, 3, 3, 3, 2, 2, 1, 0]
    );
}

#[test]
fn a_band_holds_a_power_of_two_of_deltas_or_half_of_it() {
    for limit in 1..=700 {
        let bands = bands_at(limit);
        assert!(bands.windows(2).all(|pair| pair[0] >= pair[1]));
        assert_eq!(bands.iter().filter(|&&alpha| alpha == 0).count(), 1);
        assert_eq!(bands.iter().filter(|&&alpha| alpha == bands[0]).count(), 1);
        for alpha in 1..bands[0] {
            let held = bands.iter().filter(|&&other| other == alpha).count();
            assert!(
                held == 1 << alpha || held == 1 << (alpha - 1),
                "band {alpha} at {limit} holds {held} deltas"
            );
        }
    }
}

#[test]
fn deltas_that_share_a_band_share_it_ever_after() {
    for limit in 1..=300 {
        let now = bands_at(limit);
        let later = bands_at(limit + 1);
        for delta in 1..=limit as usize {
            if now[delta - 1] == now[delta] {
                assert_eq!(later[delta - 1], later[delta]);
            }
        }
    }
}

#[test]
fn compress_merges_a_pair_whose_sum_is_one_below_two_epsilon_n() {
    assert_eq!(
        compressed(&[(10, 1, 0), (20, 6, 11), (30, 5, 8), (40, 308, 0)]),
        [(10, 1, 0), (30, 11, 8), (40, 308, 0)]
    );
}

#[test]
fn compress_leaves_a_pair_whose_sum_equals_two_epsilon_n() {
    let full = [(10, 1, 0), (20, 7, 11), (30, 5, 8), (40, 307, 0)];
    assert_eq!(compressed(&full), full);
}

#[test]
fn compress_leaves_a_tuple_whose_band_is_above_its_successors() {
    let banded = [(10, 1, 0), (20, 3, 8), (30, 5, 11), (40, 311, 0)];
    assert_eq!(compressed(&banded), banded);
}

#[test]
fn compress_merges_a_tuple_together_with_its_descendants() {
    assert_eq!(
        compressed(&[
            (10, 1, 0),
            (20, 9, 17),
            (30, 3, 11),
            (40, 4, 3),
            (50, 303, 0)
        ]),
        [(10, 1, 0), (40, 16, 3), (50, 303, 0)]
    );
}

#[test]
fn compress_counts_the_gaps_of_the_descendants_against_two_epsilon_n() {
    let heavy = [
        (10, 1, 0),
        (20, 10, 17),
        (30, 3, 11),
        (40, 4, 3),
        (50, 302, 0),
    ];
    assert_eq!(compressed(&heavy), heavy);
}

#[test]
fn compress_never_removes_the_smallest_or_the_largest_tuple() {
    assert_eq!(
        compressed(&[(10, 1, 0), (20, 1, 0), (30, 1, 0), (40, 317, 0)]),
        [(10, 1, 0), (30, 2, 0), (40, 317, 0)]
    );
}

#[test]
fn forty_nine_ascending_readings_are_compressed_once_before_the_49th() {
    let values: Vec<u32> = (0..49).collect();
    let expected: Vec<(u32, u32, u32)> = [(0, 1, 0), (1, 1, 0)]
        .into_iter()
        .chain((1..=23).map(|pair| (2 * pair + 1, 2, 0)))
        .chain([(48, 1, 0)])
        .collect();
    let found: Vec<(u32, u32, u32)> = live(&summarize(&values))
        .iter()
        .map(|tuple| (tuple.value, tuple.gap, tuple.delta))
        .collect();
    assert_eq!(found, expected);
}

#[test]
fn summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40() {
    let mut summary = empty();
    let mut peak = 0;
    for value in read_values() {
        summary = insert(summary, Reading { value });
        peak = peak.max(live(&summary).len());
    }
    assert_eq!((peak, live(&summary).len()), (49, 40));
}

#[test]
fn fewer_than_sixteen_readings_are_kept_exactly() {
    let values = [50, 10, 40, 20, 30, 60, 5];
    let summary = summarize(&values);
    let expected: Vec<Tuple> = sorted(&values)
        .into_iter()
        .map(|value| Tuple {
            value,
            gap: 1,
            delta: 0,
        })
        .collect();
    assert_eq!(live(&summary), &expected[..]);
    assert_eq!(
        run_on(&values),
        [Quartiles {
            count: 7,
            tuples: 7,
            lower: 10,
            median: 30,
            upper: 50
        }]
    );
}

#[test]
fn an_empty_file_gives_zero_quartiles() {
    assert_eq!(
        run_on(&[]),
        [Quartiles {
            count: 0,
            tuples: 0,
            lower: 0,
            median: 0,
            upper: 0
        }]
    );
}

#[test]
fn summary_of_the_instance_stays_under_the_cap_of_128_tuples() {
    let found = block_on(run());
    assert!(found[0].tuples >= TWO_EPSILON_INVERSE);
    assert!((found[0].tuples as usize) < CAPACITY);
}

#[test]
#[should_panic(expected = "passed its capacity of 128 tuples")]
fn a_summary_that_needs_a_129th_tuple_panics_and_drops_nothing() {
    let mut full = empty();
    for (slot, tuple) in full.iter_mut().enumerate() {
        *tuple = Tuple {
            value: 10 * slot as u32,
            gap: 1,
            delta: 0,
        };
    }
    full[CAPACITY - 1].gap = 2;
    insert(full, Reading { value: 55 });
}

#[test]
fn analyzer_reports_linear_time_and_one_answer() {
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
fn scan_and_shift_of_the_tuples_per_reading_is_counted_as_one_step_gap_issue_416() {
    assert_eq!(analyze(SOURCE).exact_time, "O(2n)");
}

#[test]
fn space_is_reported_as_constant_and_the_capacity_of_128_is_a_cap_not_the_true_bound_gap_issue_501()
{
    let report = analyze(SOURCE);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(3)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn quartiles_are_within_epsilon_n_on_random_files_with_repeats(
        values in proptest::collection::vec(0u32..60, 1..=400),
    ) {
        let found = run_on(&values);
        prop_assert_eq!(found.len(), 1);
        assert_quartiles(&values, &found[0]);
    }

    #[test]
    fn summary_brackets_every_stored_rank_on_random_streams(
        values in proptest::collection::vec(0u32..5000, 1..=500),
    ) {
        let summary = summarize(&values);
        assert_invariants(&values, &summary);
        let sorted = sorted(&values);
        let count = values.len() as u32;
        for rank in 1..=count {
            let value = quantile(&summary, rank);
            prop_assert!(rank_error(&sorted, value, rank) <= allowed_error(count));
        }
    }
}
