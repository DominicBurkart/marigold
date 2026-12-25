# retransmission_timeout

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The timer has a state after every sample, and the
  program returns only the state after the last one. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502) S1)
  would return every state.
- Source: [RFC 6298](https://doi.org/10.17487/RFC6298), "Computing TCP's
  retransmission timer", section 2, rules 2.1 to 2.4, section 3 and section
  4. See also
  [Karn's algorithm](https://en.wikipedia.org/wiki/Karn%27s_algorithm).
- Computes: the smoothed round-trip time (SRTT), the round-trip time variation
  (RTTVAR) and the retransmission timeout (RTO) of a TCP sender after the
  samples in `programs/retransmission_timeout/samples.csv`.
- Output: one item, a `Timer`, the state after the last sample.
- Canonical: n samples in, one state out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` items in, 0 to `$n` after the
  filter, 1 after the fold, time class `O(n)`, space class `O(1)`. It
  matches.

## Program

```text
read_file("samples.csv", csv, struct=Sample)
    .ok_or_panic()
    .filter(unambiguous)
    .fold(unmeasured, measure)
    .return
```

One item is one round-trip time sample. `unambiguous` is section 3 of the
RFC: a sample taken from a retransmitted segment is dropped, because it
cannot be told which transmission the acknowledgement answers. `unmeasured`
is rule 2.1, a timeout of one second before any measurement. `measure` is
rule 2.2 for the first sample and rule 2.3 for the others, with the gains
the RFC recommends, alpha = 1/8 for the smoothed time and beta = 1/4 for
the variation; the variation is updated from the smoothed
time as it was before the sample. `with_timeout` computes the timeout as the
smoothed time plus the larger of the clock granularity and K = 4 times the
variation, and raises it to one second if it is lower (rule 2.4).

The program does not model what sections 5 and later describe: starting and
stopping the timer, and doubling it when it expires. The optional upper
bound of rule 2.5 is not applied.

## Arithmetic

The RFC states its rules over real numbers. The program takes samples in
microseconds and keeps the smoothed time and the variation in whole
nanoseconds; the divisions by 8 and by 4 in rule 2.3 round down. The clock granularity
(section 4) is 1 ms. The timeout is reported in whole microseconds, rounded
up.

The timeout is rounded up because section 1 of the RFC lets a sender be
more conservative than its rules, and never more aggressive: a timeout cut
down to a whole microsecond would fire up to 1 µs early.

One difference from the real-valued rules remains, and it is the one place
where the program can fire earlier than the RFC's rules, by less than 56
ns.
Rounding the state down loses less than 1 ns per step. The smoothed time
keeps 7/8 of its earlier error, so it is less than 8 ns below the real
value and never above it. The variation keeps 3/4 of its error and takes a
quarter of the smoothed time's, which can push it either way: it is less
than 12 ns below the real value (3 ns per step, a quarter of 8 plus the
rounding) and less than 8 ns above it (2 ns per step). Before it is rounded
to microseconds, the timeout is therefore less than 8 + 4 * 12 = 56 ns
below the real value and less than 4 * 8 = 32 ns above it. After rounding
up, the reported timeout is:

- never more than 56 ns below the real-valued timeout, and below it at all
  only when that value lies less than 56 ns above a whole microsecond;
- less than 1 µs + 32 ns above it.

Removing the 56 ns would take adding 56 ns to every timeout before it is
rounded, which would make the exact cases one microsecond too long. We kept the bound instead:
it is under 0.006 % of the 1 ms clock granularity that the rule itself adds. The
tests use these bounds, one for each direction.

## Instance

`samples.csv` has the columns `rtt_micros` and `retransmitted` and 10,000
rows, written by `generated_samples` from a fixed seed. The first half has
round-trip times of 20 to 80 ms, where the timeout rests on the one-second
floor; the second half has 250 ms to 1 s, where it does not. One sample in
ten is marked retransmitted and is four times as long, so a program without
the filter gives another answer.

## Tests

`tests/retransmission_timeout.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- The oracle applies the rules in `f64` microseconds, with no rounding. It
  uses the test file's own granularity and minimum, and
  `granularity_and_minimum_are_the_documented_ones` asserts that the
  program's two functions return the same.
- `timer_of_the_instance_matches_the_rules_over_the_reals` compares the
  program with the oracle on the instance, within the bounds above. The
  bound on the timeout is not symmetric, so a timeout rounded the wrong way
  fails.
  `timer_of_the_first_half_of_the_instance_rests_on_the_one_second_floor`
  does the same after 5,000 samples, where the timeout is the one-second
  floor.
- `timeout_is_one_second_until_a_measurement_is_made`,
  `first_measurement_sets_the_timeout_to_three_round_trips`,
  `second_measurement_updates_the_variation_from_the_old_smoothed_time`,
  `a_timeout_below_one_second_is_raised_to_one_second`,
  `a_part_of_a_microsecond_rounds_the_timeout_up` and
  `a_steady_round_trip_leaves_one_clock_tick_of_margin` are cases worked by
  hand with exact expected states.
- `the_clock_tick_takes_over_once_four_variations_are_smaller` follows a
  steady round trip while the variation decays past a quarter of the clock
  granularity.
- `samples_from_retransmitted_segments_are_not_used` checks that removing
  the retransmitted samples from the input changes nothing.
- `matches_the_rules_over_the_reals_on_random_samples` runs the program on
  random inputs of 0 to 60 samples with `run_in`, from a fixed seed.
- `filters_n_samples_and_returns_one_timer_in_linear_time` asserts the
  analyzer's counts and classes.

The RFC has no test vectors, and none is pinned.

## Bench

`retransmission_timeout` in `rfc_series_bench` pushes 10,000 samples per run. Local
Criterion median on 2026-12-25: 1.08 ms per run, 108 ns per sample (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test retransmission_timeout
```

- alpha 1/4: `a_part_of_a_microsecond_rounds_the_timeout_up`,
  `matches_the_rules_over_the_reals_on_random_samples`,
  `second_measurement_updates_the_variation_from_the_old_smoothed_time`,
  `timer_of_the_first_half_of_the_instance_rests_on_the_one_second_floor`,
  `timer_of_the_instance_matches_the_rules_over_the_reals`
- beta 1/8: `a_part_of_a_microsecond_rounds_the_timeout_up`,
  `matches_the_rules_over_the_reals_on_random_samples`,
  `second_measurement_updates_the_variation_from_the_old_smoothed_time`,
  `the_clock_tick_takes_over_once_four_variations_are_smaller`,
  `timer_of_the_first_half_of_the_instance_rests_on_the_one_second_floor`,
  `timer_of_the_instance_matches_the_rules_over_the_reals`
- K = 2: `a_part_of_a_microsecond_rounds_the_timeout_up`,
  `a_timeout_below_one_second_is_raised_to_one_second`,
  `first_measurement_sets_the_timeout_to_three_round_trips`,
  `matches_the_rules_over_the_reals_on_random_samples`,
  `second_measurement_updates_the_variation_from_the_old_smoothed_time`,
  `the_clock_tick_takes_over_once_four_variations_are_smaller`,
  `timer_of_the_instance_matches_the_rules_over_the_reals`
- first RTTVAR R/4: `a_part_of_a_microsecond_rounds_the_timeout_up`,
  `a_timeout_below_one_second_is_raised_to_one_second`,
  `first_measurement_sets_the_timeout_to_three_round_trips`,
  `matches_the_rules_over_the_reals_on_random_samples`,
  `second_measurement_updates_the_variation_from_the_old_smoothed_time`,
  `the_clock_tick_takes_over_once_four_variations_are_smaller`
- Karn's filter (`unambiguous`) removed:
  `filters_n_samples_and_returns_one_timer_in_linear_time`,
  `matches_the_rules_over_the_reals_on_random_samples`,
  `samples_from_retransmitted_segments_are_not_used`,
  `timeout_is_one_second_until_a_measurement_is_made`,
  `timer_of_the_first_half_of_the_instance_rests_on_the_one_second_floor`,
  `timer_of_the_instance_matches_the_rules_over_the_reals`
- RTTVAR from the new SRTT: `a_part_of_a_microsecond_rounds_the_timeout_up`,
  `matches_the_rules_over_the_reals_on_random_samples`,
  `second_measurement_updates_the_variation_from_the_old_smoothed_time`,
  `timer_of_the_first_half_of_the_instance_rests_on_the_one_second_floor`,
  `timer_of_the_instance_matches_the_rules_over_the_reals`
- no one-second floor: `a_timeout_below_one_second_is_raised_to_one_second`,
  `timer_of_the_first_half_of_the_instance_rests_on_the_one_second_floor`
- no clock granularity: `a_steady_round_trip_leaves_one_clock_tick_of_margin`,
  `the_clock_tick_takes_over_once_four_variations_are_smaller`
- timeout rounded down: `a_part_of_a_microsecond_rounds_the_timeout_up`,
  `matches_the_rules_over_the_reals_on_random_samples`,
  `the_clock_tick_takes_over_once_four_variations_are_smaller`,
  `timer_of_the_instance_matches_the_rules_over_the_reals`
- timeout always one microsecond more:
  `a_part_of_a_microsecond_rounds_the_timeout_up`,
  `a_steady_round_trip_leaves_one_clock_tick_of_margin`,
  `a_timeout_below_one_second_is_raised_to_one_second`,
  `first_measurement_sets_the_timeout_to_three_round_trips`,
  `second_measurement_updates_the_variation_from_the_old_smoothed_time`,
  `the_clock_tick_takes_over_once_four_variations_are_smaller`

## Missing abstractions

- A sender needs the timeout after every sample. `fold` returns only the
  last state. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S1) would
  return all of them with the same two functions.
- One timer per connection needs a fold per key (#502, S2).
