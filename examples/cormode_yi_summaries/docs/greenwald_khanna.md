# greenwald_khanna

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. The summary lives in 128 slots. Its true size grows
  with the stream, so 128 is a cap, not a bound: the program panics if a
  stream needs a 129th tuple. Nothing proposed removes it; values without
  a fixed size are under "Not proposed" in [#502][i502].
- Source: Greenwald and Khanna (2001),
  <https://doi.org/10.1145/375663.375670>, sections 2.1 to 2.3 and 3 and
  Figures 2 and 3, read in the authors' copy; section 4.2 of Cormode and
  Yi (2020), which was not read.
- Computes: the lower quartile, median and upper quartile of the values in
  `programs/greenwald_khanna/readings.csv`, each within
  floor(floor(n / 16) / 2) ranks of the rank asked for (312 for this
  file), answered from a summary much smaller than the input.
- Output: one `Quartiles`: the number of readings, the number of tuples
  the summary ended with, and the three values. For a file with at least
  one row, every value returned is a value of the input; for an empty file
  all fields are 0.
- Canonical: n items in, one answer out. Space at most
  (11 / (2 epsilon)) log2(2 epsilon n) tuples (section 2.3 of the paper).
  That is the paper's bound for its own insert; it is not proved for this
  program, see "Where the rules come from".
  Time O(n log s) with a search tree over s tuples, O(n s) with the array
  used here.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the
  `fold`, 1 out, time `O(n)`, exact `O(2n)`. The scan and shift of up to
  128 tuples inside `insert` are not counted ([#416][i416]). Space is
  reported as `O(1)`, exact `O(3)` ([#501][i501]). Here `O(1)` is the
  wrong class, not only the wrong constant: the canonical space grows with
  log n, and the reported constant only reflects that the program caps
  it.

## Program

```text
read_file("readings.csv", csv, struct=Reading)
    .ok_or_panic()
    .fold(empty, insert)
    .map(quartiles)
    .return
```

The summary is a list of tuples in ascending order of value. A tuple holds
a value that occurred in the input, a `gap` g and a `delta`. The sum of
the gaps up to and including a tuple is the lowest rank its value can
have; that sum plus `delta` is the highest. Epsilon is 1/32. Write p for
floor(2 epsilon n) = floor(n / 16). Once n reaches 16 the summary keeps
g + delta of every tuple at or below p, which lets any rank be answered
within p / 2 (Proposition 1 and Corollary 1 of the paper). Below 16
readings every tuple has gap 1 and delta 0 and every answer is exact.

`insert` handles one reading, with n readings seen before it. n is the sum
of the gaps, so the state needs no counter beside the array. It does what
the paper's Figure 3 does, in the same order:

1. If n is a multiple of 16, it compresses the summary.
2. It finds the first tuple with a larger value and places a new tuple
   before it, with gap 1. A new smallest or largest value gets delta 0,
   because its rank is known exactly. Any other gets delta p - 1, or 0
   while n is below 16.

### Bands

`band(delta, p)` groups tuples by how much room they have left. A tuple
inserted long ago has a small delta and can absorb many readings before
g + delta reaches p; a recent one has a delta near p and can absorb few.
The paper groups deltas so that the groups widen by powers of two as
delta falls:

- band 0 holds the delta equal to p;
- band alpha, from 1 up, holds the deltas above
  p - 2^alpha - (p mod 2^alpha) and at or below
  p - 2^(alpha-1) - (p mod 2^(alpha-1));
- delta 0 is alone in the highest band.

At p = 20 the bands are {20}, {19}, {17, 18}, {9..16}, {1..8} and {0}.
The `mod` terms keep two deltas that once shared a band together as p
grows. The program computes the band with signed arithmetic, in which
delta 0 lands above every other delta without a special case.

### Compress

`compress` walks the tuples from the second largest value down to the
second smallest. For tuple i it:

1. collects the descendants of tuple i: the unbroken run of tuples just
   below it whose bands are lower than its own. The paper arranges the
   tuples as a tree, and these are tuple i's subtree (Proposition 4 says
   a subtree is an unbroken run);
2. merges tuple i and its descendants into tuple i + 1 when both hold: the
   band of tuple i is not above the band of tuple i + 1, and the gaps of tuple
   i, its descendants and tuple i + 1, plus the delta of tuple i + 1, come to
   less than p. The comparison is strict, so a merged tuple always has g +
   delta below p. Tuple i + 1 takes the sum of the gaps and keeps its value
   and delta.

The band condition is what the paper's space bound rests on: a tuple is
never merged into one of a lower band, that is, one with less room.

`quartiles` asks for the ranks n/4, n/2 and 3n/4, rounded up. `quantile`
returns the value of the tuple whose rank interval is nearest the rank
asked for.

## The workaround

A fold's state has a fixed size, so the list is an array of 128 tuples in
which gap 0 marks a free slot. The paper's bound for this epsilon is
176 log2(n / 16) tuples, which is 1,635 at n = 10,000 and grows with n. No
literal covers a stream of unknown length. The program therefore declares
a capacity and panics when an insertion would pass it; it never drops a
tuple. On the instance the list peaks at 49 tuples and ends at 40, and a
test pins both.

## Where the rules come from

The tuple, its two rank bounds and the query are section 2.1 of the
paper. The insertion rule and the order of compress and insert are
section 2.2.1 and Figure 3. The bands are the paragraph on bands in
section 2.1. The descendants, the merge condition and the strict comparison are
section 2.2.2 and Figure 2. The implementer read these in the authors'
copy; nothing is quoted. The program differs from the paper in three
places:

- Inserted delta. The paper's analysis inserts delta = p. A tuple then
  starts with g + delta = p + 1, above the invariant the paper states and
  this program's tests check. The program inserts p - 1, which is the
  largest value that keeps the invariant and still covers the successor's
  rank interval. Section 3 of the paper says its own implementation
  inserted the successor's g + delta - 1, which is never larger. The
  proof of the space bound in section 2.3 is written for delta = p and is
  not redone here for p - 1, so the bound in the header is the paper's for
  its own insert, not a proved bound for this program.
- Smallest tuple. The loop in the paper's Figure 2 runs down to tuple 0.
  Section 2.1 says the smallest and largest values stay in the summary.
  The program stops at tuple 1, so the smallest tuple is never merged
  away.
- Query. The paper returns any tuple whose two rank bounds are within
  epsilon n of the rank asked for. The program returns the tuple that
  minimises the larger of the two distances, which is such a tuple
  whenever one exists.

The program does not follow the book's presentation; the book was not
read.

## Differences

- Epsilon is fixed at 1/32 by the constant in `allowed`.
- The three queries are fixed in `quartiles`. A stream of rank queries
  checked against the summary needs [#499][i499] E4.
- `band`, `compress` and `insert` are loops over the summary inside one
  step function, about 50 lines of Rust. That is the algorithm's shape:
  every step reads and rewrites the summary. It is not a pattern for work
  that stream stages could do.

## Instance

`readings.csv` has one column, `value`, and 10,000 rows: the values 3i + 1
for i from 0 to 9,999, shuffled by `generated_values` in
`tests/greenwald_khanna.rs` with `shuffled` in `tests/common/mod.rs` and
seed 2001. The values are distinct, so every rank has one value; random
files with repeats are covered by proptest. The program answers 7,126,
15,244 and 21,982, whose ranks are 2,376, 5,082 and 7,328. The ranks asked
for are 2,500, 5,000 and 7,500, so the answers are 124, 82 and 172 ranks
off, within the 312 allowed.

## Tests

`tests/greenwald_khanna.rs`, built with the `io` feature.

- The oracle for answers is the sorted input: the rank, or range of ranks,
  of a value is found by binary search. The tolerance is
  floor(floor(n / 16) / 2), the bound in the header.
- `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks` and
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n` compare
  answers with exact ranks.
- `summary_of_the_instance_brackets_every_stored_rank_as_it_grows` folds
  the program's `insert` over the file and, every 997 readings, checks
  each tuple against exact ranks: lowest rank, highest rank, g + delta
  within n/16, the gaps summing to n, the ends exact.
- The compress rule is pinned by cases worked by hand from section 2.2.2
  and Figure 2, each a summary of n = 320, where p = 20:
  `compress_merges_a_pair_whose_sum_is_one_below_two_epsilon_n` and
  `compress_leaves_a_pair_whose_sum_equals_two_epsilon_n` for the strict
  comparison;
  `compress_leaves_a_tuple_whose_band_is_above_its_successors` for the
  band condition;
  `compress_merges_a_tuple_together_with_its_descendants` and
  `compress_counts_the_gaps_of_the_descendants_against_two_epsilon_n` for
  the descendants;
  `compress_never_removes_the_smallest_or_the_largest_tuple` for the ends.
- `bands_of_every_delta_at_sixteen_and_at_twenty_are_the_hand_worked_ones`
  lists every band at p = 16 and p = 20, worked from the definition.
  `a_band_holds_a_power_of_two_of_deltas_or_half_of_it` and
  `deltas_that_share_a_band_share_it_ever_after` check two properties the
  paper states (Proposition 2, and the reason it gives for the `mod`
  terms) for every p up to 700 and 300.
- `forty_nine_ascending_readings_are_compressed_once_before_the_49th` is
  worked by hand and pins when compress runs: nothing can merge at n = 16
  or 32, and at n = 48 the readings merge in pairs.
- `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40` pins the
  size of the summary on the file. The two numbers are this program's
  output, not a published value; the test exists so that a change to the
  compress rule cannot pass unnoticed.
- `summary_of_the_instance_stays_under_the_cap_of_128_tuples` and
  `a_summary_that_needs_a_129th_tuple_panics_and_drops_nothing` cover the
  cap. The first says only that this file fits.
- `fewer_than_sixteen_readings_are_kept_exactly` is worked by hand;
  `an_empty_file_gives_zero_quartiles` runs a header-only file.
- `quartiles_are_within_epsilon_n_on_random_files_with_repeats` uses
  `run_in`; `summary_brackets_every_stored_rank_on_random_streams` checks
  the invariants and every rank on random streams.
- `analyzer_reports_linear_time_and_one_answer` and
  `scan_and_shift_of_the_tuples_per_reading_is_counted_as_one_step_gap_issue_416`
  pin the counts and the time.
-
  `space_is_reported_as_constant_and_the_capacity_of_128_is_a_cap_not_the_true_bound_gap_issue_501`
  pins the space class and the exact space. The constant is what the analyzer
  prints for any fold. It is not evidence that 128 tuples are enough for
  another stream.

No test checks the paper's space bound itself: 1,635 tuples is far above
what any stream here reaches.

## Bench

`greenwald_khanna` in `cormode_yi_summaries_bench` pushes 10,000 readings per
run. Local Criterion median on 2026-12-25: 3.25 ms per run, 325 ns per reading
(`cargo bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from
other jobs, so read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test greenwald_khanna --no-fail-fast` and reverted. The whole
list was last run on 2026-12-25. The current tests kill all of them.

- `count / 16` changed to `count / 8`: killed by
  `compress_counts_the_gaps_of_the_descendants_against_two_epsilon_n`,
  `compress_leaves_a_pair_whose_sum_equals_two_epsilon_n`,
  `compress_leaves_a_tuple_whose_band_is_above_its_successors`,
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `reading.value < tuple.value` changed to `reading.value > tuple.value`:
  killed by `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `fewer_than_sixteen_readings_are_kept_exactly`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `at == 0 || at == length` changed to `at == 0`: killed by
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `at == 0 || at == length` changed to `at == length`: killed by
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`,
  `summary_of_the_instance_stays_under_the_cap_of_128_tuples`.
- `saturating_sub(1) }` changed to `saturating_sub(0) }`: killed by
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `gap: 1, delta }` changed to `gap: 2, delta }`: killed by
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `fewer_than_sixteen_readings_are_kept_exactly`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `is_multiple_of(16)` changed to `is_multiple_of(1600000)`: killed by
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`,
  `summary_of_the_instance_stays_under_the_cap_of_128_tuples`.
- `rank.saturating_sub(lowest).max(` changed to
  `rank.saturating_sub(lowest).min(`: killed by
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `fewer_than_sixteen_readings_are_kept_exactly`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`.
- `median: quantile(&summary, count.div_ceil(2))` changed to `median:
  quantile(&summary, count.div_ceil(3))`: killed by
  `fewer_than_sixteen_readings_are_kept_exactly`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`.
- `(3 * count).div_ceil(4)` changed to `(2 * count).div_ceil(4)`: killed by
  `fewer_than_sixteen_readings_are_kept_exactly`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`.
- `lower: quantile(&summary, count.div_ceil(4))` changed to `lower:
  quantile(&summary, count.div_ceil(5))`: killed by
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`.
- `length < 128` changed to `length < 129`: killed by
  `a_summary_that_needs_a_129th_tuple_panics_and_drops_nothing`.
- `(lowest + tuple.delta)` changed to `(lowest + 2 * tuple.delta)`: killed by
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `summary_brackets_every_stored_rank_on_random_streams`.
- `let mut at = length.saturating_sub(2);` changed to `let mut at =
  length.saturating_sub(1);`: killed by
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `next[at + 1].gap += gap;` changed to `next[at + 1].gap += 0;`: killed by
  `compress_merges_a_pair_whose_sum_is_one_below_two_epsilon_n`,
  `compress_merges_a_tuple_together_with_its_descendants`,
  `compress_never_removes_the_smallest_or_the_largest_tuple`,
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `< limit {` changed to `<= limit {`: killed by
  `compress_counts_the_gaps_of_the_descendants_against_two_epsilon_n`,
  `compress_leaves_a_pair_whose_sum_equals_two_epsilon_n`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `< limit {` changed to `< 2 * limit {`: killed by
  `compress_counts_the_gaps_of_the_descendants_against_two_epsilon_n`,
  `compress_leaves_a_pair_whose_sum_equals_two_epsilon_n`,
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `next.copy_within(at + 1..length, first);` changed to `next.copy_within(at +
  2..length, first + 1);`: killed by
  `compress_merges_a_pair_whose_sum_is_one_below_two_epsilon_n`,
  `compress_merges_a_tuple_together_with_its_descendants`,
  `compress_never_removes_the_smallest_or_the_largest_tuple`,
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`,
  `summary_of_the_instance_stays_under_the_cap_of_128_tuples`.
- `seen.is_multiple_of(16)` changed to `seen.is_multiple_of(32)`: killed by
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `seen.is_multiple_of(16)` changed to `seen.is_multiple_of(64)`: killed by
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `(lowest + tuple.delta).saturating_sub(rank)` changed to
  `lowest.saturating_sub(rank)`: killed by
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `summary_brackets_every_stored_rank_on_random_streams`.
- `own <= band(next[at + 1].delta, limit) &&` removed: killed by
  `compress_leaves_a_tuple_whose_band_is_above_its_successors`.
- `own <= band(next[at + 1].delta, limit) &&` changed to
  `own >= band(next[at + 1].delta, limit) &&`: killed by
  `compress_leaves_a_tuple_whose_band_is_above_its_successors`,
  `compress_merges_a_pair_whose_sum_is_one_below_two_epsilon_n`,
  `compress_merges_a_tuple_together_with_its_descendants`,
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`,
  `summary_of_the_instance_stays_under_the_cap_of_128_tuples`.
- `own <= band(next[at + 1].delta, limit) &&` changed to `own < band(next[at +
  1].delta, limit) &&`: killed by
  `compress_never_removes_the_smallest_or_the_largest_tuple`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `while first > 0 && band(next[first - 1].delta, limit) < own {` changed to
  `while first > at && band(next[first - 1].delta, limit) < own {`: killed by
  `compress_counts_the_gaps_of_the_descendants_against_two_epsilon_n`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `band(next[first - 1].delta, limit) < own {` changed to `band(next[first -
  1].delta, limit) <= own {`: killed by
  `compress_never_removes_the_smallest_or_the_largest_tuple`,
  `every_97th_rank_of_the_instance_is_answered_within_epsilon_n`,
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`,
  `summary_of_the_instance_stays_under_the_cap_of_128_tuples`.
- `gap += next[first].gap;` removed: killed by
  `compress_counts_the_gaps_of_the_descendants_against_two_epsilon_n`,
  `compress_merges_a_tuple_together_with_its_descendants`,
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `if delta == limit { return 0; }` removed: killed by
  `a_band_holds_a_power_of_two_of_deltas_or_half_of_it`,
  `bands_of_every_delta_at_sixteen_and_at_twenty_are_the_hand_worked_ones`,
  `deltas_that_share_a_band_share_it_ever_after`.
- `>= delta as i64 {` changed to `> delta as i64 {`: killed by
  `a_band_holds_a_power_of_two_of_deltas_or_half_of_it`,
  `bands_of_every_delta_at_sixteen_and_at_twenty_are_the_hand_worked_ones`,
  `compress_leaves_a_tuple_whose_band_is_above_its_successors`,
  `deltas_that_share_a_band_share_it_ever_after`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `- limit as i64 % (1i64 << alpha) >=` changed to `>=`: killed by
  `a_band_holds_a_power_of_two_of_deltas_or_half_of_it`,
  `bands_of_every_delta_at_sixteen_and_at_twenty_are_the_hand_worked_ones`,
  `compress_leaves_a_tuple_whose_band_is_above_its_successors`,
  `deltas_that_share_a_band_share_it_ever_after`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `at = first;` removed: killed by
  `quartiles_are_within_epsilon_n_on_random_files_with_repeats`,
  `quartiles_of_the_instance_are_within_epsilon_n_of_their_ranks`,
  `summary_brackets_every_stored_rank_on_random_streams`,
  `summary_of_the_instance_brackets_every_stored_rank_as_it_grows`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.
- `let mut next = if seen.is_multiple_of(16) { compress(summary) } else {
  summary };` changed to `let mut next = if (seen + 1).is_multiple_of(16) {
  compress(summary) } else { summary };`: killed by
  `forty_nine_ascending_readings_are_compressed_once_before_the_49th`,
  `summary_of_the_instance_peaks_at_49_tuples_and_ends_with_40`.

## Missing abstractions

- A state whose true size grows with the input can only be written with a
  cap and a panic. [#501][i501] lists this program as the case neither of
  its options reports correctly.
- Work inside a function is counted as one step ([#416][i416]).

[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
