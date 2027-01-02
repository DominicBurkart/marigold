# k_minimum_values

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: program.
- Source: the two papers [#503][i503] lists for this member: Bar-Yossef,
  Jayram, Kumar, Sivakumar and Trevisan (2002),
  <https://doi.org/10.1007/3-540-45726-7_1>, and Beyer, Haas, Reinwald,
  Sismanis and Gemulla (2007), <https://doi.org/10.1145/1247480.1247504>;
  section 2.5 of Cormode and Yi (2020). None of the three was read; see
  "Where the rules come from". Background: [count-distinct
  problem][wiki-kmv] on Wikipedia.
- Computes: an estimate of the number of distinct keys in
  `programs/k_minimum_values/events.csv`, from the 64 smallest distinct
  hash values.
- Accuracy: unbiased, with a relative standard error of 12.7 percent;
  derived on this page and measured by the tests.
- Output: one `f64`.
- Canonical: n items in, one estimate out. Time O(n log k) with a heap,
  O(n k) with the sorted array used here. Space O(k), k = 64.
- Analyzer, with the input bound to `n`: `$n` items in, `$n` after the
  `map`, 1 after the `fold`, 1 out, time `O(n)`, exact `O(3n)`. The factor
  64 inside `keep_smallest` is not counted ([#416][i416]). Space is
  reported as `O(1)`, exact `O(4)` ([#501][i501]).

## Program

```text
read_file("events.csv", csv, struct=Event)
    .ok_or_panic()
    .map(hashed)
    .fold(empty, keep_smallest)
    .map(estimate)
    .return
```

`hashed` turns a key into a 63-bit hash. `keep_smallest` holds the 64
smallest distinct hashes in ascending order: a hash that is already held,
or that is not below the largest held, changes nothing; any other is
inserted in place and the largest falls off. `estimate` reads the summary:
with fewer than 64 hashes held, their number is the exact count; with 64,
the estimate is 63 * 2^63 / h, where h is the 64th smallest hash.

Equal keys have equal hashes, so repeats and order do not change the
summary.

The hash is `splitmix64(seed, key) >> 1`: output number `key` of
SplitMix64 started at the seed 2002, shifted to 63 bits so that no hash
equals the empty-slot marker `u64::MAX`. `finalise` and `splitmix64` are
the `next` function of [Vigna's `splitmix.c`][splitmix], written to take
the output's number in place of a stored state.

## Where the rules come from

Keeping the k smallest hash values and estimating from the k-th is the
method as generally known. Neither paper was read (see the README, "Which
sources were read"), so two things are UNVERIFIED: that either paper
states the rule in this form, and which paper first gave the estimator
with k - 1 in place of k. This page credits that form to no one.

The estimator and its error are derived here, not taken from a paper.
Scale the hashes to the unit interval and assume they are uniformly
random; SplitMix64 stands in for such a hash and is not proved to be one.
With n distinct keys the k-th smallest value U has the Beta(k, n - k + 1)
distribution. Then (k - 1) / U has mean n, so the estimate is unbiased,
and variance n (n - k + 1) / (k - 2). For n much larger than k the
relative standard error is 1 / sqrt(k - 2), which is 12.7 percent at
k = 64. The tests check both: the mean over 256 seeds, and the standard
deviation over 8,192 seeds, which comes to 0.99 of the formula.

## Differences

- k is fixed at 64 by the array length.
- `keep_first_n(64, smaller)` looks like this summary and is not: it keeps
  repeats, so one frequent key with a small hash would fill it. It also
  does not build directly after `read_file` ([#504][i504]).

## Instance

`events.csv` has one column, `key`, and 10,000 rows, written by
`generated_keys` in `tests/k_minimum_values.rs`: `skewed_keys` in
`tests/common/mod.rs` with seed 2002. It has 1,206 distinct keys. The
program's estimate is 1,173.9, which is 2.7 percent low.

## Tests

`tests/k_minimum_values.rs`, built with the `io` feature.

- The oracle for the answer is the exact distinct count, from a set.
  `estimate_of_the_instance_is_within_three_standard_errors` compares the
  program with it.
- `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`
  folds the program's `keep_smallest` over the file's keys under 256 other
  seeds and checks the mean estimate, which tests that the estimator is
  unbiased.
- `standard_deviation_over_8192_seeds_is_within_a_twentieth_of_the_standard_error`
  does the same over the file's distinct keys under 8,192 seeds and
  requires the standard deviation of the estimates within 5 percent of
  sqrt(n (n - k + 1) / (k - 2)). This measures the figure; it is not
  only a tolerance.
- A second check computes the summary another way: it hashes every
  distinct key, sorts all the hashes and takes the 64th. The test's own
  constants (63, 2^63) turn it into an estimate.
  `estimate_of_the_instance_comes_from_its_64th_smallest_distinct_hash`
  and `matches_the_sorted_distinct_hashes_on_random_files` compare the
  program with it exactly. It shares the definition with the program, so
  it shows the incremental summary is right, not that the definition is.
- `hash_is_the_splitmix64_output_numbered_by_the_key_shifted_to_63_bits`
  compares `hashed` with a sequential SplitMix64 in the test helpers that
  holds its own constants and seed.
- `fewer_than_64_distinct_keys_are_counted_exactly` and
  `up_to_63_distinct_keys_are_counted_exactly_on_random_files` cover the
  exact range; the first also runs a header-only file.
- `analyzer_reports_linear_time_and_one_estimate`,
  `scan_of_64_kept_hashes_per_event_is_counted_as_one_step_gap_issue_416`
  and `space_for_64_kept_hashes_is_reported_as_constant_gap_issue_501` pin
  the analyzer's report.

## Bench

`k_minimum_values` in `cormode_yi_summaries_bench` pushes 10,000 events per run.
Local Criterion median on 2026-12-25: 1.38 ms per run, 138 ns per event (`cargo
bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from other jobs, so
read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test k_minimum_values --no-fail-fast` and reverted. The whole
list was last run on 2026-12-25. The current tests kill all of them.

- `splitmix64(seed(), event.key) >> 1` changed to `splitmix64(seed(),
  event.key) >> 2`: killed by
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `hash_is_the_splitmix64_output_numbered_by_the_key_shifted_to_63_bits`.
- `kept >= hash` changed to `kept > hash`: killed by
  `estimate_of_the_instance_comes_from_its_64th_smallest_distinct_hash`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `fewer_than_64_distinct_keys_are_counted_exactly`,
  `matches_the_sorted_distinct_hashes_on_random_files`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `up_to_63_distinct_keys_are_counted_exactly_on_random_files`.
- `63.0 *` changed to `64.0 *`: killed by
  `estimate_of_the_instance_comes_from_its_64th_smallest_distinct_hash`,
  `matches_the_sorted_distinct_hashes_on_random_files`.
- `kept < 64` changed to `kept < 63`: killed by
  `fewer_than_64_distinct_keys_are_counted_exactly`,
  `up_to_63_distinct_keys_are_counted_exactly_on_random_files`.
- `0xbf58476d1ce4e5b9` changed to `0xbf58476d1ce4e5b7`: killed by
  `hash_is_the_splitmix64_output_numbered_by_the_key_shifted_to_63_bits`.
- `smallest[rank] != hash` changed to `smallest[rank] == hash`: killed by
  `estimate_of_the_instance_comes_from_its_64th_smallest_distinct_hash`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `fewer_than_64_distinct_keys_are_counted_exactly`,
  `matches_the_sorted_distinct_hashes_on_random_files`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_8192_seeds_is_within_a_twentieth_of_the_standard_error`,
  `up_to_63_distinct_keys_are_counted_exactly_on_random_files`.
- `2002` changed to `2003`: killed by
  `hash_is_the_splitmix64_output_numbered_by_the_key_shifted_to_63_bits`.
- `next[rank] = hash;` changed to `next[rank + 1] = hash;`: killed by
  `estimate_of_the_instance_comes_from_its_64th_smallest_distinct_hash`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `matches_the_sorted_distinct_hashes_on_random_files`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_8192_seeds_is_within_a_twentieth_of_the_standard_error`,
  `up_to_63_distinct_keys_are_counted_exactly_on_random_files`.
- `9223372036854775808.0` changed to `18446744073709551616.0`: killed by
  `estimate_of_the_instance_comes_from_its_64th_smallest_distinct_hash`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `matches_the_sorted_distinct_hashes_on_random_files`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_8192_seeds_is_within_a_twentieth_of_the_standard_error`.
- `smallest[63] as f64` changed to `smallest[62] as f64`: killed by
  `estimate_of_the_instance_comes_from_its_64th_smallest_distinct_hash`,
  `matches_the_sorted_distinct_hashes_on_random_files`.

## Missing abstractions

- Space set by a literal or a type is not reported ([#501][i501]).
- Work inside a function is counted as one step ([#416][i416]).
- A `keep_first_n` that drops items equal to one already kept would make
  the summary a stage and not a fold. No issue proposes this. `distinct_by`,
  under "Not proposed" in [#502][i502], would drop the repeats before
  `keep_first_n`, at a state per distinct key, which this summary exists to
  avoid.
- The hash function is repeated in five programs, because a program cannot
  import a function ([#502][i502], "Not proposed").

[splitmix]: https://prng.di.unimi.it/splitmix.c
[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i503]: https://github.com/DominicBurkart/marigold/issues/503
[i504]: https://github.com/DominicBurkart/marigold/issues/504
[wiki-kmv]: https://en.wikipedia.org/wiki/Count-distinct_problem
