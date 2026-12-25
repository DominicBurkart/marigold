# interarrival_jitter

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The estimate changes with every packet, and the
  program returns only the value after the last one. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502) S1)
  would return every state.
- Source: [RFC 3550](https://doi.org/10.17487/RFC3550), "RTP: A transport
  protocol for real-time applications", section 6.4.1, the interarrival
  jitter field.
- Computes: the interarrival jitter an RTP receiver would report after the
  packets in `programs/interarrival_jitter/arrivals.csv`, all from one
  source.
- Output: one item, the estimate in timestamp units as a `u32`.
- Canonical: n packets in, one value out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the fold,
  time class `O(n)`, space class `O(1)`. It matches.

## Program

```text
read_file("arrivals.csv", csv, struct=Arrival)
    .ok_or_panic()
    .fold(no_packets, observe)
    .map(report)
    .return
```

One item is one packet in order of arrival: its RTP timestamp and its
arrival time in the same units. The transit time of a packet is the second
minus the first. For each packet after the first, `observe` takes the
absolute difference between its transit time and the previous packet's, and
moves the estimate one sixteenth of the way towards it. `report` returns
the whole part of the estimate.

Both columns are 32-bit and wrap around. The subtractions wrap too, and the
difference of two transit times is read as a signed 32-bit number, so a
wrap in either column changes nothing. The transit time itself wraps when
the receiver's clock reads less than the timestamp: a transit of -100 is
stored as 2^32 - 100, and the signed reading of the difference still gives
the right deviation.

## Arithmetic

The RFC gives the estimate as a formula over real numbers. This program
derives its own integer form from that formula. It does not follow the
sample code in appendix A.8 of the RFC, which uses another scale and
another rounding.

- The estimate is kept as `jitter_q16`, the estimate times 65,536.
- One step adds a sixteenth of the difference between the new deviation,
  also times 65,536, and the estimate. The division rounds down, towards
  minus infinity.
- The report is `jitter_q16` divided by 65,536, rounded down.

Rounding down loses less than one unit of 1/65,536 per step, and a step
keeps 15/16 of the earlier error, so the kept estimate is never above the
real one and less than 16/65,536 below it. The report is therefore the
whole part of the real estimate, or one less when the real estimate is
within 16/65,536 above a whole number.

The first packet has no predecessor, so it sets the transit time and leaves
the estimate at 0. The RFC's formula starts from the second packet.

## Instance

`arrivals.csv` has the columns `rtp_timestamp` and `arrival` and 10,000
rows, written by `generated_packets` from a fixed seed. Packets are sent
every 160 units. The network delay is under 400 units, and for one packet in
twenty between 400 and 2,400. Both columns start close to 2^32 and wrap
during the run. The receiver's clock starts 200 units behind the
timestamps, so the transit time runs from -200 to 2,199 and crosses 0, the
wrap of the stored value, in both directions thousands of times.

## Tests

`tests/interarrival_jitter.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- The oracle applies the formula in `f64` to times that have not wrapped,
  using the form that compares the spacing of two packets at the receiver
  with their spacing at the sender.
- `jitter_of_the_instance_is_the_whole_part_of_the_formula_over_the_reals`
  compares the program with the oracle on the instance, within the bound
  above, and
  `every_prefix_of_the_first_packets_matches_the_formula_over_the_reals` on
  each of its first 201 prefixes.
- `fewer_than_two_packets_have_no_jitter`,
  `constant_transit_time_has_no_jitter`,
  `one_change_in_transit_time_moves_the_estimate_a_sixteenth_of_the_way`,
  `timestamps_may_wrap_around` and `a_transit_time_may_wrap_around` are
  cases worked by hand. The last has transit times on both sides of 0, for
  example -100 then 220, a deviation of 320.
- `rounding_is_downward_so_the_report_never_exceeds_the_formula` uses a
  trace whose real estimate is just under 1,869: one deviation of 50,114
  and eight of 0. `a_longer_decay_also_rounds_downward` does the same with
  one deviation of 9,962 and twelve of 0, just under 287.
- `matches_the_formula_over_the_reals_on_random_packets` runs the program
  on random inputs of 0 to 60 packets with `run_in`, from a fixed seed. In
  half of the cases the transit time starts within 50,000 units below 2^32,
  so that the delays carry it across the wrap.
- `folds_n_packets_into_one_estimate_in_linear_time` asserts the analyzer's
  counts and classes.

The RFC has no test vectors for this field, and none is pinned.

## Bench

`interarrival_jitter` in `rfc_series_bench` pushes 10,000 packets per run. Local
Criterion median on 2026-12-25: 1.19 ms per run, 119 ns per packet (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test interarrival_jitter
```

- gain 1/8: `a_longer_decay_also_rounds_downward`,
  `a_transit_time_may_wrap_around`,
  `every_prefix_of_the_first_packets_matches_the_formula_over_the_reals`,
  `jitter_of_the_instance_is_the_whole_part_of_the_formula_over_the_reals`,
  `matches_the_formula_over_the_reals_on_random_packets`,
  `one_change_in_transit_time_moves_the_estimate_a_sixteenth_of_the_way`,
  `rounding_is_downward_so_the_report_never_exceeds_the_formula`,
  `timestamps_may_wrap_around`
- no absolute value: `a_transit_time_may_wrap_around`,
  `every_prefix_of_the_first_packets_matches_the_formula_over_the_reals`,
  `jitter_of_the_instance_is_the_whole_part_of_the_formula_over_the_reals`,
  `matches_the_formula_over_the_reals_on_random_packets`,
  `one_change_in_transit_time_moves_the_estimate_a_sixteenth_of_the_way`
- saturating transit: `a_transit_time_may_wrap_around`,
  `every_prefix_of_the_first_packets_matches_the_formula_over_the_reals`,
  `jitter_of_the_instance_is_the_whole_part_of_the_formula_over_the_reals`,
  `matches_the_formula_over_the_reals_on_random_packets`,
  `timestamps_may_wrap_around`
- first packet counted: `a_transit_time_may_wrap_around`,
  `constant_transit_time_has_no_jitter`,
  `every_prefix_of_the_first_packets_matches_the_formula_over_the_reals`,
  `fewer_than_two_packets_have_no_jitter`,
  `matches_the_formula_over_the_reals_on_random_packets`,
  `one_change_in_transit_time_moves_the_estimate_a_sixteenth_of_the_way`,
  `timestamps_may_wrap_around`
- report shifted by 15: `a_longer_decay_also_rounds_downward`,
  `a_transit_time_may_wrap_around`,
  `every_prefix_of_the_first_packets_matches_the_formula_over_the_reals`,
  `jitter_of_the_instance_is_the_whole_part_of_the_formula_over_the_reals`,
  `matches_the_formula_over_the_reals_on_random_packets`,
  `one_change_in_transit_time_moves_the_estimate_a_sixteenth_of_the_way`,
  `rounding_is_downward_so_the_report_never_exceeds_the_formula`,
  `timestamps_may_wrap_around`
- division truncates toward zero: `a_longer_decay_also_rounds_downward`,
  `rounding_is_downward_so_the_report_never_exceeds_the_formula`
- transit not remembered: `a_longer_decay_also_rounds_downward`,
  `a_transit_time_may_wrap_around`, `constant_transit_time_has_no_jitter`,
  `every_prefix_of_the_first_packets_matches_the_formula_over_the_reals`,
  `jitter_of_the_instance_is_the_whole_part_of_the_formula_over_the_reals`,
  `matches_the_formula_over_the_reals_on_random_packets`,
  `one_change_in_transit_time_moves_the_estimate_a_sixteenth_of_the_way`,
  `rounding_is_downward_so_the_report_never_exceeds_the_formula`,
  `timestamps_may_wrap_around`
- difference of transit times not wrapped: `a_transit_time_may_wrap_around`,
  `every_prefix_of_the_first_packets_matches_the_formula_over_the_reals`,
  `jitter_of_the_instance_is_the_whole_part_of_the_formula_over_the_reals`,
  `matches_the_formula_over_the_reals_on_random_packets`

## Missing abstractions

- A receiver samples the estimate whenever it sends a report. `fold`
  returns only the last value. `scan`
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S1) would
  return the estimate after every packet.
- The RFC keeps one estimate per source. That needs a fold per key (#502,
  S2), and its space would be one estimate per source, a bound in a
  parameter that the analyzer cannot state today
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)). This
  program has one source, so its O(1) is the canonical figure.
