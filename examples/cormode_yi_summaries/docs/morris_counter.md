# morris_counter

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. One counter with its own generator shows the rule
  and not the memory saving, which needs many counters that share a
  generator: an array beside a scalar in the state, [#499][i499] E8, or
  `fold_by`, [#502][i502] S2.
- Source: Morris (1978), <https://doi.org/10.1145/359619.359627>; section
  2.1 of Cormode and Yi (2020). Neither the paper nor the book was read;
  see "Where the rules come from".
- Computes: an estimate of the number of rows of
  `programs/morris_counter/events.csv`, keeping an 8-bit exponent in place
  of the count. The state also holds a 64-bit generator; see "The
  workaround".
- Accuracy: unbiased, with a standard deviation of 17.7 percent of n at
  this base; derived on this page and measured by the tests.
- Output: one `f64`.
- Canonical: n items in, one estimate out, time O(n), space O(log log n)
  bits for the exponent.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the
  `fold`, 1 out, time `O(n)`, exact `O(2n)`. Space is reported as `O(1)`,
  exact `O(3)` ([#501][i501]). The canonical space, log log n, depends on
  n, and the analyzer has no logarithmic class to report ([#500][i500]).

## Program

```text
read_file("events.csv", csv, struct=Event)
    .ok_or_panic()
    .fold(empty, count)
    .map(estimate)
    .return
```

The counter holds an exponent c. For each event, `count` raises c by one
with probability b^-c, where the base b is 1.0625. `estimate` returns
(b^c - 1) / (b - 1). The first event always counts, since b^0 is 1.

The estimate is unbiased, and its variance after n events is
(b - 1) n (n - 1) / 2, so its standard deviation is about 17.7 percent of
n for this base. Both follow from the rule: writing X for b^c, one event
adds b - 1 to the expectation of X and (b^2 - 1) X to the expectation of
X^2, and summing over n events gives the two figures. A base closer to 1
is more accurate and needs a larger exponent. At this base an exponent of
255 stands for about 8 * 10^7 events; `count` panics before it would wrap.

The random draw comes from a SplitMix64 generator kept in the state beside
the exponent: `count` advances it once per event and reads the top 53 bits
of its output as a fraction. The state update and `finalise` are the
`next` function of [Vigna's `splitmix.c`][splitmix]; the seed is 1978.
The key of an event is not read. The two figures above assume draws that
are independent and uniform; SplitMix64 stands in for them and is not
proved to be.

## The workaround

The state is an 8-bit exponent and a 64-bit generator, so this program
saves no memory over a 64-bit count. The algorithm's saving is real when
many counters share one generator. A fold has one state, so a program
with one counter cannot show it. A counter per key with a shared
generator needs an array beside a scalar in the state ([#499][i499] E8),
or `fold_by` ([#502][i502] S2). The program is therefore the rule at a
narrower scope than the algorithm's purpose, which is what [#503][i503]
calls a workaround.

## Where the rules come from

The increment probability and the estimate are the algorithm as generally
known, written here with a base b; the derivation of the mean and the
variance is the implementer's, and the tests measure both. That the paper
states the rule in this form is UNVERIFIED: the paper was not read (see
the README, "Which sources were read").

## Differences

- The base is a constant in `base`.

## Instance

`events.csv` has one column, `key`, and 10,000 rows, written by
`generated_keys` in `tests/morris_counter.rs`: `skewed_keys` in
`tests/common/mod.rs` with seed 1978. Only the number of rows matters;
`events_are_counted_whatever_their_keys` checks that. The program's
estimate is 11,841.0, which is 18.4 percent high, a little over one
standard deviation.

## Tests

`tests/morris_counter.rs`, built with the `io` feature.

- The oracle is the number of rows.
  `estimate_of_the_instance_is_within_three_standard_deviations` compares
  the program with it. Three standard deviations is 53 percent of n: one
  run of one counter is that loose, and this test only guards against a
  gross error.
- `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`
  folds the program's `count` over 10,000 events from 256 generator states
  and checks the mean, within 4.4 percent of n. It tests that the estimate
  is unbiased.
- `standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula`
  measures the spread: the standard deviation of 4,096 estimates of 2,000
  events must be within 5 percent of sqrt((b - 1) n (n - 1) / 2). It
  comes to 1.01 of it. This measures the figure; it is not only a
  tolerance.
- `an_exponent_of_twenty_rises_with_probability_base_to_the_minus_twenty`
  applies `count` once to 20,000 generator states and requires the number
  of rises within four binomial standard deviations of 20,000 * b^-20.
- `estimate_inverts_the_exponent` checks `estimate` against the sum
  1 + b + ... + b^(c-1), a different form of the same quantity.
- `generator_in_the_state_is_splitmix64_from_the_committed_seed` follows
  the state for 2,000 events against a sequential SplitMix64 that holds
  its own constants and seed.
- `a_full_exponent_panics_and_does_not_wrap` finds a generator state whose
  draw would raise an exponent of 255.
- `an_empty_file_is_estimated_at_zero_and_one_event_at_one` runs a
  header-only file and a one-row file.
- `exponent_rises_by_at_most_one_and_the_first_event_always_counts` and
  `estimate_of_a_random_file_is_between_one_and_the_largest_reachable` are
  proptests; the second uses `run_in`.
- `analyzer_reports_linear_time_and_one_estimate` and
  `space_of_log_log_n_bits_is_reported_as_constant_gap_issue_501` pin the
  analyzer's report.

## Bench

`morris_counter` in `cormode_yi_summaries_bench` pushes 10,000 events per run.
Local Criterion median on 2026-12-25: 1.00 ms per run, 100 ns per event (`cargo
bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from other jobs, so
read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test morris_counter --no-fail-fast` and reverted. The whole
list was last run on 2026-12-25. The current tests kill all of them.

- `1.0625` changed to `1.125`: killed by
  `a_full_exponent_panics_and_does_not_wrap`,
  `an_exponent_of_twenty_rises_with_probability_base_to_the_minus_twenty`,
  `estimate_inverts_the_exponent`,
  `estimate_of_a_random_file_is_between_one_and_the_largest_reachable`,
  `standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula`.
- `Morris { exponent: 0, generator: seed() }` changed to `Morris { exponent:
  1, generator: seed() }`: killed by
  `an_empty_file_is_estimated_at_zero_and_one_event_at_one`,
  `estimate_of_a_random_file_is_between_one_and_the_largest_reachable`.
- `0x9e3779b97f4a7c15` changed to `0x9e3779b97f4a7c17`: killed by
  `a_full_exponent_panics_and_does_not_wrap`,
  `generator_in_the_state_is_splitmix64_from_the_committed_seed`.
- `>> 11)` changed to `>> 12)`: killed by
  `an_exponent_of_twenty_rises_with_probability_base_to_the_minus_twenty`,
  `estimate_of_the_instance_is_within_three_standard_deviations`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula`.
- `draw < base()` changed to `draw > base()`: killed by
  `a_full_exponent_panics_and_does_not_wrap`,
  `an_empty_file_is_estimated_at_zero_and_one_event_at_one`,
  `an_exponent_of_twenty_rises_with_probability_base_to_the_minus_twenty`,
  `estimate_of_a_random_file_is_between_one_and_the_largest_reachable`,
  `estimate_of_the_instance_is_within_three_standard_deviations`,
  `exponent_rises_by_at_most_one_and_the_first_event_always_counts`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula`.
- `checked_add(1)` changed to `checked_add(2)`: killed by
  `an_empty_file_is_estimated_at_zero_and_one_event_at_one`,
  `an_exponent_of_twenty_rises_with_probability_base_to_the_minus_twenty`,
  `estimate_of_a_random_file_is_between_one_and_the_largest_reachable`,
  `estimate_of_the_instance_is_within_three_standard_deviations`,
  `exponent_rises_by_at_most_one_and_the_first_event_always_counts`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula`.
- `- 1.0) / (base() - 1.0)` changed to `- 0.0) / (base() - 1.0)`: killed by
  `an_empty_file_is_estimated_at_zero_and_one_event_at_one`,
  `estimate_inverts_the_exponent`,
  `estimate_of_a_random_file_is_between_one_and_the_largest_reachable`.
- `powi(-(counter.exponent as i32))` changed to `powi(-(counter.exponent as
  i32) - 1)`: killed by
  `an_exponent_of_twenty_rises_with_probability_base_to_the_minus_twenty`,
  `exponent_rises_by_at_most_one_and_the_first_event_always_counts`.
- `1978` changed to `1979`: killed by
  `generator_in_the_state_is_splitmix64_from_the_committed_seed`.
- `Morris { exponent: counter.exponent, generator }` changed to `Morris {
  exponent: counter.exponent, generator: counter.generator }`: killed by
  `estimate_of_the_instance_is_within_three_standard_deviations`,
  `generator_in_the_state_is_splitmix64_from_the_committed_seed`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula`.
- `(a ^ (a >> 27))` changed to `(a ^ (a >> 26))`: killed by
  `generator_in_the_state_is_splitmix64_from_the_committed_seed`.
- `(base().powi(counter.exponent as i32) - 1.0) / (base() - 1.0)` changed to
  `base().powi(counter.exponent as i32) - 1.0`: killed by
  `an_empty_file_is_estimated_at_zero_and_one_event_at_one`,
  `estimate_inverts_the_exponent`,
  `estimate_of_a_random_file_is_between_one_and_the_largest_reachable`,
  `estimate_of_the_instance_is_within_three_standard_deviations`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula`.
- `(base().powi(counter.exponent as i32) - 1.0) / (base() - 1.0)` changed to
  `(1.07f64.powi(counter.exponent as i32) - 1.0) / (1.07 - 1.0)`: killed by
  `estimate_inverts_the_exponent`,
  `estimate_of_a_random_file_is_between_one_and_the_largest_reachable`,
  `estimate_of_the_instance_is_within_three_standard_deviations`,
  `mean_estimate_over_256_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_over_4096_seeds_of_2000_events_is_within_a_twentieth_of_the_formula`.

## Missing abstractions

- Space is reported as constant; the canonical class, log log n, is one
  the analyzer never produces ([#501][i501], [#500][i500]).
- The output function of the generator is repeated in five programs
  ([#502][i502], "Not proposed").

[splitmix]: https://prng.di.unimi.it/splitmix.c
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i500]: https://github.com/DominicBurkart/marigold/issues/500
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i503]: https://github.com/DominicBurkart/marigold/issues/503
