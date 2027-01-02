# exponential_histogram

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround, in two ways. The program answers for one window,
  the one that ends at the last tick; `scan`, [#502][i502] S1, removes
  that. Each tick's arrival position is a column of the data file;
  `enumerate`, [#499][i499] E7, removes that, and so does an array beside
  a counter in the state, [#499][i499] E8.
- Source: Datar, Gionis, Indyk and Motwani (2002),
  <https://doi.org/10.1137/S0097539701398363>, section 2, read in a
  course-hosted copy of the journal version. [#503][i503] lists the
  summary as a member of this collection. That Cormode and Yi (2020)
  describes it, and where, is UNVERIFIED: the book was not read and the
  publisher's contents page names no such section.
- Computes: an estimate of how many ticks of
  `programs/exponential_histogram/ticks.csv` with bit 1 fall in the last
  4,096 time units, without keeping the window. The estimate is within
  one sixth of the exact count; that bound is derived on this page and is
  not the paper's 1/k.
- Output: one `WindowCount`: the estimate, an `uncertainty` such that the
  exact count is within it of the estimate, and the number of buckets
  held.
- Canonical: n items in, one count out. With k/2 to k/2 + 1 buckets kept
  per size and a window of N, at most (k/2 + 1)(log2(2N/k + 1) + 1)
  buckets (Theorem 1 of the paper); here k/2 = 4 and N = 4,096, which
  gives 55. Time O(n) amortised with linked buckets, O(n s) with the array
  of s buckets used here.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the
  `fold`, 1 out, time `O(n)`, exact `O(2n)`. The scan of the buckets
  inside `arrive` is not counted ([#416][i416]). Space is reported as
  `O(1)`, exact `O(3)` ([#501][i501]).

## Program

```text
read_file("ticks.csv", csv, struct=Tick)
    .ok_or_panic()
    .fold(empty, arrive)
    .map(recent)
    .return
```

A bucket stands for a run of 1-bits: `size` says how many, always a power
of two, and `newest` is the time of the latest of them. Buckets are kept
newest first, so sizes never fall along the list.

`arrive` handles one tick:

- a bucket whose `newest` is 4,096 or more time units old is dropped;
- a tick with bit 1 becomes a new bucket of size 1 at the front. Its time
  must be later than the time of the 1 before it, so each time unit holds
  at most one 1; ticks with bit 0 may share a time;
- while some size has six buckets, its two oldest are merged into one
  bucket of twice the size, which keeps the newer of their two times. A
  merge can make a sixth bucket of the next size, so the step repeats.

After a merge a size has four buckets left. A size other than the oldest
bucket's loses buckets only by merging, so every size smaller than the
oldest bucket's has four or five.

`recent` adds the sizes and takes off half of the oldest bucket's. Every
other bucket lies wholly inside the window. The oldest holds between 1 and
`size` ones that are inside, so the count is off by at most half its size,
which is the `uncertainty`.

The estimate is within one sixth of the exact count. The working: let C
be the size of the oldest bucket and S the sum of the others, so the
estimate is S + C/2 and the exact count x lies between S + 1 and S + C.
The relative error |S + C/2 - x| / x is largest at one of the two ends:
(C/2 - 1) / (S + 1) at the low end and (C/2) / (S + C) at the high end.
Four buckets of every smaller size give S >= 4 (C - 1). Then:

- C = 1: the estimate is exact;
- C = 2: the low end is 0 and the high end is at most 1/6, reached at
  S = 4, where the estimate is 5 and the exact count may be 6;
- C = 4: at most 1/13 and 1/8;
- C >= 8: the high end is at most 1/9, and the low end is
  (C/2 - 1) / (4C - 3), which is below 1/8 for every C.

Each time unit holds at most one 1, so the buckets besides the oldest
hold at most 4,096 ones. The oldest bucket's size is then at most 1,024,
there are at most 11 sizes, and at most 55 buckets. The state has 64
slots, which this bound covers; `arrive` still panics if it would need a
65th. It also panics on a bit other than 0 or 1, and on a 1 whose time is
not later than the 1 before it: the first would be miscounted and the
second would break the bound of 55.

## The workaround

There are two.

The point of a sliding window is an answer after every arrival. A fold
emits its state once, at the end, so the program reports one window. With
`scan` ([#502][i502] S1) the same two functions would emit a count per
tick: `.scan(empty, arrive).map(recent)`.

In the paper a bucket is stamped with the arrival position of its newest
1, which the algorithm counts for itself. A fold whose state is an array
cannot also hold a counter ([#499][i499] E8), so the position comes from
the `time` column, which the generator writes as the row number. This is
the job the `position` column does in `random_sample`. With `enumerate`
([#499][i499] E7) the file would hold bits only. The program also accepts
times that jump, and the random tests use them; in the committed instance
the time is the row number.

## Where the rules come from

The bucket rules and the estimate are section 2 of the paper, which the
implementer read: buckets of power-of-two sizes stamped
with the time of their newest 1, dropping the oldest bucket when its
stamp leaves the window, merging the two oldest of a size and keeping the
newer stamp, and the estimate of the total less half the oldest bucket.
Nothing is quoted.

Four to five buckets per size is the paper's Invariant 2 with k/2 = 4:
every size but the oldest bucket's has at least k/2 and at most k/2 + 1
buckets, and a merge happens when a size reaches k/2 + 2. The bound of 55
buckets is the paper's Theorem 1 at k/2 = 4 and N = 4,096, and the
paragraph above reaches the same number another way.

The error bound is not the paper's. As this page reads section 2.1, the
paper sets k to 1/epsilon rounded up and states a relative error of at
most 1/k, which would be 1/8 at k/2 = 4. Four buckets per size do not
give that when the oldest bucket has size 2: the case S = 4, C = 2 above
is off by 1/6. This page therefore states and tests one sixth, with the
working above. The capacity of 64 slots, the panics and the rule for
ticks that share a time are this program's.

The program does not follow the book's presentation; the book was not
read.

## Differences

- The window and the number of buckets per size are constants.
- The paper keeps two counters, the total and the size of the oldest
  bucket, so that a query takes constant time. `recent` sums the buckets
  once, on the one item the fold emits.
- Ticks with bit 0 may share a time with a 1. The paper's model has one
  arrival per position and no such case.
- `arrive` and `merge_oldest_pairs` are loops over the buckets inside one
  step function. That is the algorithm's shape, not a pattern for work
  that stream stages could do.

## Instance

`ticks.csv` has the columns `time` and `bit`, and 10,000 rows, written by
`generated_ticks` in `tests/exponential_histogram.rs` with seed 2002. The
time is the row number. The bits come in bursts of 200 to 1,999 ticks,
each burst with a density of 1/8, 1/2 or 7/8. The last window holds 2,792
ones; the program's estimate is 2,854 with uncertainty 256, from 41
buckets. That is 2.2 percent high.

## Tests

`tests/exponential_histogram.rs`, built with the `io` feature.

- The oracle keeps every tick and counts the ones in the window, which is
  the buffer the summary avoids.
- `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`
  and `count_is_within_its_uncertainty_on_random_files_with_gaps` compare
  the program with it; the second uses `run_in` on streams whose times
  jump, so buckets expire. Both assert the uncertainty and the bound of
  one sixth.
- `buckets_of_the_instance_keep_their_structure_as_the_window_slides` and
  `buckets_keep_their_structure_on_random_streams_with_gaps` fold the
  program's `arrive` and check the list: sizes are powers of two and in
  order, times fall along the list and are inside the window, every size
  has at most five buckets and every size but the largest at least four,
  and the exact count lies between the total less the oldest bucket and
  the total. The first also checks the bound of 55 buckets.
- `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`,
  `a_one_leaves_the_count_when_its_time_leaves_the_window` and
  `zeros_may_share_a_time_with_a_one` are worked by hand.
- `a_histogram_that_needs_a_65th_bucket_panics_and_drops_nothing`,
  `a_bit_other_than_zero_or_one_panics`,
  `a_second_one_at_the_same_time_panics` and
  `a_one_earlier_than_the_one_before_it_panics` cover the three panics.
- `an_empty_file_gives_a_count_of_zero` runs a header-only file.
- `analyzer_reports_linear_time_and_one_count`,
  `scan_of_the_buckets_per_tick_is_counted_as_one_step_gap_issue_416` and
  `space_for_up_to_64_buckets_is_reported_as_constant_gap_issue_501` pin
  the analyzer's report.

## Bench

`exponential_histogram` in `cormode_yi_summaries_bench` pushes 10,000 ticks per
run. Local Criterion median on 2026-12-25: 2.18 ms per run, 218 ns per tick
(`cargo bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from
other jobs, so read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test exponential_histogram --no-fail-fast` and reverted. The
whole list was last run on 2026-12-25. The current tests kill all of them.

- `4096` changed to `2048`: killed by
  `a_one_leaves_the_count_when_its_time_leaves_the_window`,
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`.
- `bucket.newest + window() <= now` changed to `bucket.newest + window() <
  now`: killed by `a_one_leaves_the_count_when_its_time_leaves_the_window`,
  `buckets_keep_their_structure_on_random_streams_with_gaps`.
- `same >= 6` changed to `same >= 7`: killed by
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`.
- `same >= 6` changed to `same >= 5`: killed by
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`.
- `let older = first + same - 1;` changed to `let older = first + same - 2;`:
  killed by `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`.
- `next[older - 1].size = 2 * size;` changed to `next[older - 1].size = 3 *
  size;`: killed by
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`.
- `next[older - 1].size = 2 * size;` changed to `next[older - 1] = Bucket {
  size: 2 * size, newest: next[older].newest };`: killed by
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`.
- `Bucket { size: 1, newest: tick.time }` changed to `Bucket { size: 2,
  newest: tick.time }`: killed by
  `a_one_leaves_the_count_when_its_time_leaves_the_window`,
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`,
  `zeros_may_share_a_time_with_a_one`.
- `estimate: total - oldest / 2` changed to `estimate: total - oldest`: killed
  by `a_one_leaves_the_count_when_its_time_leaves_the_window`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`,
  `zeros_may_share_a_time_with_a_one`.
- `estimate: total - oldest / 2` changed to `estimate: total`: killed by
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`.
- `uncertainty: oldest / 2` changed to `uncertainty: oldest / 4`: killed by
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`.
- `length < 64` changed to `length < 65`: killed by
  `a_histogram_that_needs_a_65th_bucket_panics_and_drops_nothing`.
- `tick.bit <= 1` changed to `tick.bit <= 2`: killed by
  `a_bit_other_than_zero_or_one_panics`.
- `buckets[0].newest < tick.time` changed to `buckets[0].newest <= tick.time`:
  killed by `a_second_one_at_the_same_time_panics`.
- `buckets[0].newest < tick.time` changed to `buckets[0].newest > tick.time`:
  killed by `a_histogram_that_needs_a_65th_bucket_panics_and_drops_nothing`,
  `a_one_earlier_than_the_one_before_it_panics`,
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`,
  `zeros_may_share_a_time_with_a_one`.
- `size *= 2;` changed to `size *= 4;`: killed by
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`.
- `.max().unwrap_or(0)` changed to `.min().unwrap_or(0)`: killed by
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`.
- `if tick.bit == 0 {` changed to `if tick.bit == 1 {`: killed by
  `a_histogram_that_needs_a_65th_bucket_panics_and_drops_nothing`,
  `a_one_earlier_than_the_one_before_it_panics`,
  `a_one_leaves_the_count_when_its_time_leaves_the_window`,
  `a_second_one_at_the_same_time_panics`,
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`,
  `zeros_may_share_a_time_with_a_one`.
- `next[older - 1].size = 2 * size;` changed to `next[older - 1].size = 2 *
  size; next[older - 1].newest = next[older].newest;`: killed by
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `buckets_of_the_instance_keep_their_structure_as_the_window_slides`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`,
  `count_of_the_instance_is_within_its_uncertainty_and_one_part_in_six`,
  `six_ones_merge_the_two_oldest_buckets_and_keep_the_newer_time`.
- `let mut next = expire(buckets, tick.time); if tick.bit == 0 { return next;`
  changed to `let mut next = expire(buckets, tick.time); if tick.bit == 0 {
  return buckets;`: killed by
  `a_one_leaves_the_count_when_its_time_leaves_the_window`,
  `buckets_keep_their_structure_on_random_streams_with_gaps`,
  `count_is_within_its_uncertainty_on_random_files_with_gaps`.

## Missing abstractions

- A fold that emits its state after every item ([#502][i502] S1).
- A stage that numbers the items ([#499][i499] E7).
- Space set by literals is not reported ([#501][i501]); here it depends
  on two of them, the window and the buckets per size.
- Work inside a function is counted as one step ([#416][i416]).

[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i503]: https://github.com/DominicBurkart/marigold/issues/503
