# random_sample

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. Each arrival's position is a column of the data
  file. `enumerate`, [#499][i499] E7, removes it; so does an array beside
  a counter in the state, [#499][i499] E8.
- Source: Vitter (1985), <https://doi.org/10.1145/3147.3165>, section 2,
  read in an institution-hosted scan; section 2.2 of Cormode and Yi
  (2020), which was not read. The algorithm is Alan Waterman's Algorithm
  R, as Vitter states it.
- Computes: a uniform random sample of 16 rows of
  `programs/random_sample/arrivals.csv`, without replacement, in one pass
  and without knowing the number of rows in advance.
- Output: one `[Sampled; 16]`. Each slot holds the position and the key of
  a sampled row, and `filled`, which is false only when the file has fewer
  than 16 rows.
- Canonical: n items in, one sample out, time O(n), space O(s), s = 16.
- Analyzer, with the input bound to `n`: `$n` items in, 1 out, time `O(n)`,
  exact `O(2n)`. Space is reported as `O(1)`, exact `O(2)`: the 16 slots
  do not appear ([#501][i501]).

## Program

```text
read_file("arrivals.csv", csv, struct=Arrival)
    .ok_or_panic()
    .fold(empty, offer)
    .return
```

The first 16 arrivals fill the slots in order. For arrival number t after
that, counting from 1, `offer` draws a slot number uniformly from 0 to
t - 1; if it is below 16, the arrival replaces that slot, and otherwise it
is dropped. After any number of arrivals every subset of 16 of them is
equally likely to be the sample, given independent uniform draws;
SplitMix64 stands in for them and is not proved to be.

The draw for the arrival at position p is `splitmix64(seed, p) % (p + 1)`:
output number p of SplitMix64 started at the seed 1985. `finalise` and
`splitmix64` are the `next` function of [Vigna's `splitmix.c`][splitmix],
written to take the output's number in place of a stored state. Taking a
64-bit value modulo t favours small slot numbers by at most t / 2^64,
which is about 10^-15 for this file.

`offer_with` takes the seed as an argument so that the tests can run the
same rule under many seeds. No stage calls it; the stream calls `offer`,
which passes the committed seed.

## The workaround

The rule needs t, the number of arrivals so far. The natural state is the
16 slots and a counter, and a struct cannot hold an array
([#499][i499] E8). The fold's state is therefore the slots alone, and t
comes from a `position` column that the generator writes, numbered from 0.
The program never checks the column: on a file whose positions are wrong,
the sample is not uniform, and nothing reports it. With `enumerate`
([#499][i499] E7) the file would hold keys only.

## Where the rules come from

The fill-then-replace rule is Algorithm R in section 2 of Vitter's paper,
which the implementer read. Vitter credits the algorithm to Alan
Waterman. The paper's own contribution is faster algorithms that skip
records, of which Algorithm Z is the main result; this program does not
implement them. As in the paper, the draw for record t is an integer from
0 to t - 1, and the record replaces that slot when the draw is below the
sample size. Nothing is quoted. The paper draws from a random number
generator; the hash of the position is this program's choice.

## Differences

- s is fixed at 16 by the array length.
- The sample is one item; `flatten` ([#502][i502] S5) would emit its rows.
  The algorithm's result is the reservoir as a whole, so this is not
  counted as part of the workaround.

## Instance

`arrivals.csv` has the columns `position` and `key`, and 10,000 rows. The
keys are written by `generated_keys` in `tests/random_sample.rs`:
`skewed_keys` in `tests/common/mod.rs` with seed 1985. The position is
the row number from 0, and the helper that reads the file asserts it.

## Tests

`tests/random_sample.rs`, built with the `io` feature.

- The oracle is the file itself and the uniform distribution.
- `sample_of_the_instance_is_sixteen_arrivals_at_distinct_positions`
  checks that the sample is 16 rows of the file at 16 positions, each with
  the key the file has there.
- `each_of_64_positions_is_sampled_a_quarter_of_the_time_over_2000_seeds`
  and
  `each_pair_of_64_positions_is_sampled_together_at_the_uniform_rate_over_2000_seeds`
  fold the program's `offer_with` over 64 arrivals under 2,000 seeds. Each
  position must be sampled 16/64 of the time and each of the 2,016 pairs
  (16 \* 15) / (64 \* 63) of the time, within five binomial standard
  deviations. Single positions alone would not show that the sample is
  uniform over subsets. Both tests vary the seed. Neither tests that the
  draws of different positions are independent under one seed: a draw
  shared by two neighbouring positions passes both.
- `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`
  closes that gap by pinning the rule instead of measuring it. For three
  seeds and every position from 16 to 2,999, the slot `offer_with`
  replaces must be the test's own sequential SplitMix64 output of that
  number, modulo the position plus one. Independence between positions
  then rests on the generator, not on this program.
- `the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike`
  offers a seventeenth arrival under 340,000 seeds: each slot must be
  replaced one time in 17, within four standard deviations. It separates a
  draw over t from a draw over t + 1.
- `sampled_positions_do_not_depend_on_the_keys` runs the file with every
  key replaced by one value.
- `program_offers_with_its_committed_seed` ties `run` to `offer_with` and
  the seed the test holds.
- `mixer_is_the_splitmix64_output_numbered_by_its_index` compares
  `splitmix64` with a sequential SplitMix64 that holds its own constants.
- `an_empty_file_gives_an_unfilled_sample` runs a header-only file.
- `a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order` and
  `sample_holds_sixteen_arrivals_of_a_random_file_at_distinct_positions`
  run random files with `run_in`.
- `analyzer_reports_linear_time_and_one_sample` and
  `space_for_a_sample_of_sixteen_is_reported_as_constant_gap_issue_501`
  pin the analyzer's report.

## Bench

`random_sample` in `cormode_yi_summaries_bench` pushes 10,000 arrivals per run.
Local Criterion median on 2026-12-25: 1.25 ms per run, 125 ns per arrival
(`cargo bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from
other jobs, so read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test random_sample --no-fail-fast` and reverted. The whole list
was last run on 2026-12-25. The current tests kill all of them.

- `seen <= 16` changed to `seen <= 15`: killed by
  `a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order`,
  `each_of_64_positions_is_sampled_a_quarter_of_the_time_over_2000_seeds`,
  `each_pair_of_64_positions_is_sampled_together_at_the_uniform_rate_over_2000_seeds`,
  `sample_holds_sixteen_arrivals_of_a_random_file_at_distinct_positions`.
- `{ seen - 1 }` changed to `{ 0 }`: killed by
  `a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order`,
  `each_of_64_positions_is_sampled_a_quarter_of_the_time_over_2000_seeds`,
  `each_pair_of_64_positions_is_sampled_together_at_the_uniform_rate_over_2000_seeds`,
  `sample_holds_sixteen_arrivals_of_a_random_file_at_distinct_positions`.
- `% seen }` changed to `% (seen + 1) }`: killed by
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`,
  `the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike`.
- `if slot < 16 {` changed to `if slot < 15 {`: killed by
  `a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order`,
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`,
  `each_of_64_positions_is_sampled_a_quarter_of_the_time_over_2000_seeds`,
  `each_pair_of_64_positions_is_sampled_together_at_the_uniform_rate_over_2000_seeds`,
  `sample_holds_sixteen_arrivals_of_a_random_file_at_distinct_positions`,
  `sample_of_the_instance_is_sixteen_arrivals_at_distinct_positions`,
  `the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike`.
- `position: arrival.position, key: arrival.key }` changed to `position:
  arrival.position, key: 0 }`: killed by
  `a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order`,
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`,
  `sample_holds_sixteen_arrivals_of_a_random_file_at_distinct_positions`,
  `sample_of_the_instance_is_sixteen_arrivals_at_distinct_positions`,
  `the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike`.
- `arrival.position as u64 + 1` changed to `arrival.position as u64 + 2`:
  killed by `a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order`,
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`,
  `each_of_64_positions_is_sampled_a_quarter_of_the_time_over_2000_seeds`,
  `each_pair_of_64_positions_is_sampled_together_at_the_uniform_rate_over_2000_seeds`,
  `sample_holds_sixteen_arrivals_of_a_random_file_at_distinct_positions`,
  `the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike`.
- `1985` changed to `1986`: killed by
  `program_offers_with_its_committed_seed`.
- `splitmix64(seed, arrival.position)` changed to `splitmix64(seed,
  arrival.key)`: killed by
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`,
  `sampled_positions_do_not_depend_on_the_keys`.
- `filled: true, position: arrival.position` changed to `filled: true,
  position: 0`: killed by
  `a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order`,
  `each_of_64_positions_is_sampled_a_quarter_of_the_time_over_2000_seeds`,
  `each_pair_of_64_positions_is_sampled_together_at_the_uniform_rate_over_2000_seeds`,
  `sample_holds_sixteen_arrivals_of_a_random_file_at_distinct_positions`,
  `sample_of_the_instance_is_sixteen_arrivals_at_distinct_positions`,
  `the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike`.
- `b ^ (b >> 31)` changed to `b ^ (b >> 30)`: killed by
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`,
  `mixer_is_the_splitmix64_output_numbered_by_its_index`.
- `filled: false` changed to `filled: true`: killed by
  `a_file_of_up_to_sixteen_rows_is_sampled_whole_and_in_order`,
  `an_empty_file_gives_an_unfilled_sample`.
- `splitmix64(seed, arrival.position) % seen` changed to `splitmix64(seed,
  arrival.position / 2) % seen`: killed by
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`.
- `splitmix64(seed, arrival.position) % seen` changed to `splitmix64(0,
  arrival.position) % seen`: killed by
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`,
  `each_of_64_positions_is_sampled_a_quarter_of_the_time_over_2000_seeds`,
  `each_pair_of_64_positions_is_sampled_together_at_the_uniform_rate_over_2000_seeds`,
  `the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike`.
- `splitmix64(seed, arrival.position) % seen` changed to `splitmix64(seed,
  arrival.position) % (seen - 1)`: killed by
  `each_arrival_is_placed_by_the_generator_output_numbered_by_its_own_position`,
  `the_seventeenth_arrival_enters_sixteen_times_in_seventeen_and_into_each_slot_alike`.

## Missing abstractions

- No stage numbers items ([#499][i499] E7), and a struct cannot hold an
  array ([#499][i499] E8). Either removes the workaround.
- Space set by a literal or a type is not reported ([#501][i501]).
- The hash function is repeated in five programs ([#502][i502], "Not
  proposed").

[splitmix]: https://prng.di.unimi.it/splitmix.c
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
