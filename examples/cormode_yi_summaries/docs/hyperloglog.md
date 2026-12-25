# hyperloglog

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: program.
- Source: Flajolet, Fusy, Gandouet and Meunier (2007),
  <https://doi.org/10.46298/dmtcs.3545>, Figure 3 and section 4; section
  2.6 of Cormode and Yi (2020). The implementer read the authors' copy of
  the paper and not the book.
- Computes: an estimate of the number of distinct keys in
  `programs/hyperloglog/events.csv`, from 256 one-byte registers.
- Accuracy: a standard error of 1.04 / sqrt(m), 6.5 percent here, in the
  limit of many keys (the paper's figure, measured by the tests).
- Output: one `f64`.
- Canonical: n items in, one estimate out, time O(n), space m registers,
  m = 256, each of O(log log n) bits.
- Analyzer, with the input bound to `n`: `$n` items in, `$n` after the
  `map`, 1 after the `fold`, 1 out, time `O(n)`, exact `O(3n)`. Space is
  reported as `O(1)`, exact `O(4)`: the 256 registers do not appear
  ([#501][i501]).

## Program

```text
read_file("events.csv", csv, struct=Event)
    .ok_or_panic()
    .map(hashed)
    .fold(empty, observe)
    .map(estimate)
    .return
```

This is the algorithm of the paper's Figure 3 with b = 8, so m = 256,
written from the figure's definition and not copied from its text.

- `hashed` gives a 64-bit hash of the key.
- `observe` takes the first 8 bits of the hash as a register address. The
  rank of the hash is the position of the first 1-bit among the other 56
  bits, counting from 1, or 57 if there is none. The register keeps the
  largest rank it has seen.
- `estimate` computes the raw estimate, alpha * m^2 divided by the sum of
  2^-register over the registers, with alpha = 0.7213 / (1 + 1.079 / m),
  the paper's constant for m >= 128. If the raw estimate is at most 5m/2
  and V > 0 registers are still zero, the result is m ln(m / V), the
  paper's small-range correction. Otherwise it is the raw estimate.

The hash is `splitmix64(seed, key)`: output number `key` of SplitMix64
started at the seed 2007. `finalise` and `splitmix64` are the `next`
function of [Vigna's `splitmix.c`][splitmix], written to take the
output's number in place of a stored state. For a fixed seed it maps
distinct keys to distinct hashes. The paper's analysis assumes hash values
that are uniformly random; SplitMix64 stands in for them and is not
proved to be.

## Where the rules come from

Every rule above is from Figure 3 of the paper, which the implementer
read: the address and rank, the raw estimate, alpha, the threshold 5m/2
and the small-range correction. The standard error, 1.04 / sqrt(m), is
from the same figure and section 4, where it is the limit for large n.
The tests measure it: over 2,048 seeds the standard deviation of the
estimate of 10,000 keys is 0.98 of that figure. On the instance's 1,182
keys, which is 4.6 m, it is 0.92 over 1,024 seeds, so the estimate is
somewhat tighter there than the limit says. Two things
differ from the figure:

- The hash has 64 bits where the figure assumes 32, so ranks reach 57 and
  a register needs 6 bits; the program uses a byte.
- The figure's large-range correction, which compensates for collisions of
  32-bit hashes near 2^32 keys, is left out. With 64-bit hashes it would
  matter near 2^64 keys.

## Differences

- m is fixed at 256 by the array length.
- Merging two register arrays, by taking the larger of each pair of
  registers, is the usual way to count a union. It did not build when
  tried once with Marigold 0.3.0: `select_all(a.fold(empty, observe),
  b.fold(empty, observe)).fold(empty, merge)` passes `marigold check`, and
  the generated `marifold` call rejects the stream `select_all` returns.
  The attempt was removed and is not under test. [#504][i504] tracks
  `fold` after `select_all`, with `keep_first_n` after `read_file`.
- `estimate` sums the 256 registers once per run, on the one item the
  fold emits, so that sum is not per-event work.
- `observe` copies the 256-byte register array on every event
  (`let mut next = registers`), as every step function in this collection
  copies its state. The analyzer counts the step as one unit whatever the
  state's size. The copy was not measured and no test pins it;
  [#524][i524] records what a fold's state costs per item.

## Instance

`events.csv` has one column, `key`, and 10,000 rows, written by
`generated_keys` in `tests/hyperloglog.rs`: `skewed_keys` in
`tests/common/mod.rs` with seed 2007. It has 1,182 distinct keys, about
4.6 m, so the result is the raw estimate, although two registers are
still untouched. The program's estimate is 1,261.3, which is 6.7 percent
high; the paper's standard error at m = 256 is 1.04 / 16 = 6.5 percent.

## Tests

`tests/hyperloglog.rs`, built with the `io` feature.

- The oracle for the answer is the exact distinct count, from a set.
  `estimate_of_the_instance_is_within_three_standard_errors` compares the
  program with it, using the paper's 1.04 / sqrt(m).
- `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`
  folds the program's `observe` over the file's distinct keys under 1,024
  other seeds. It catches a bias of about 1 percent, such as a wrong
  alpha.
- `standard_deviation_of_10000_keys_over_2048_seeds_is_within_a_twentieth_of_the_standard_error`
  measures the spread where the paper's figure applies, on the keys 0 to
  9,999, and requires it within 5 percent of 1.04 / sqrt(m).
  `standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error`
  requires the spread on the instance's keys between 0.85 and 1 times that
  figure. These measure the figure; it is not only a tolerance.
- The registers are checked by a second reading of the definition: the
  test prints each hash as 64 binary digits, parses the first 8 as the
  address and finds the first `1` in the rest.
  `estimate_of_the_instance_comes_from_registers_read_off_bit_strings`
  and `matches_registers_read_off_bit_strings_on_random_files` use it.
  The first also asserts that the file leaves a register untouched and
  has more than 5m/2 distinct keys, so the file exercises the raw
  estimate with the correction's second condition true.
- `rank_is_the_position_of_the_first_one_bit_after_the_eight_address_bits`
  gives `observe` hashes written by hand.
- `estimate` is checked on register arrays whose answer has a closed form,
  with the test's own copies of the constants:
  `equal_registers_give_alpha_times_m_times_two_to_the_rank`,
  `a_low_estimate_with_untouched_registers_becomes_m_log_m_over_untouched`
  and
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`,
  which brackets the threshold between raw estimates of 638.3 and 640.5.
- `hash_is_the_splitmix64_output_numbered_by_the_key` compares `hashed`
  with a sequential SplitMix64 that holds its own constants and seed.
- `small_range_correction_counts_a_few_keys_nearly_exactly` runs a
  header-only file, one key and 40 keys.
- `repeats_and_order_do_not_change_the_estimate` runs random files.
- `analyzer_reports_linear_time_and_one_estimate` and
  `space_for_256_registers_is_reported_as_constant_gap_issue_501` pin the
  analyzer's report.

## Bench

`hyperloglog` in `cormode_yi_summaries_bench` pushes 10,000 events per run.
Local Criterion median on 2026-12-25: 1.20 ms per run, 120 ns per event (`cargo
bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from other jobs, so
read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test hyperloglog --no-fail-fast` and reverted. The whole list
was last run on 2026-12-25. The current tests kill all of them.

- `(hash >> 56)` changed to `(hash >> 57)`: killed by
  `estimate_of_the_instance_comes_from_registers_read_off_bit_strings`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `matches_registers_read_off_bit_strings_on_random_files`,
  `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`,
  `rank_is_the_position_of_the_first_one_bit_after_the_eight_address_bits`,
  `standard_deviation_of_10000_keys_over_2048_seeds_is_within_a_twentieth_of_the_standard_error`,
  `standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error`.
- `| 0x80)` changed to `| 0x40)`: killed by
  `rank_is_the_position_of_the_first_one_bit_after_the_eight_address_bits`.
- `as u8 + 1;` changed to `as u8 + 2;`: killed by
  `estimate_of_the_instance_comes_from_registers_read_off_bit_strings`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `matches_registers_read_off_bit_strings_on_random_files`,
  `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`,
  `rank_is_the_position_of_the_first_one_bit_after_the_eight_address_bits`,
  `standard_deviation_of_10000_keys_over_2048_seeds_is_within_a_twentieth_of_the_standard_error`,
  `standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error`.
- `.max(rank)` changed to `.min(rank)`: killed by
  `estimate_of_the_instance_comes_from_registers_read_off_bit_strings`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `matches_registers_read_off_bit_strings_on_random_files`,
  `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`,
  `rank_is_the_position_of_the_first_one_bit_after_the_eight_address_bits`,
  `small_range_correction_counts_a_few_keys_nearly_exactly`,
  `standard_deviation_of_10000_keys_over_2048_seeds_is_within_a_twentieth_of_the_standard_error`,
  `standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error`.
- `0.7213` changed to `0.7313`: killed by
  `equal_registers_give_alpha_times_m_times_two_to_the_rank`,
  `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`,
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `1.079` changed to `1.179`: killed by
  `equal_registers_give_alpha_times_m_times_two_to_the_rank`,
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `raw <= 2.5 * m` changed to `raw <= 3.5 * m`: killed by
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `untouched > 0` changed to `untouched > 1`: killed by
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `0.5f64.powi` changed to `0.6f64.powi`: killed by
  `equal_registers_give_alpha_times_m_times_two_to_the_rank`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_of_10000_keys_over_2048_seeds_is_within_a_twentieth_of_the_standard_error`,
  `standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error`,
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `2007` changed to `2008`: killed by
  `hash_is_the_splitmix64_output_numbered_by_the_key`.
- `0x94d049bb133111eb` changed to `0x94d049bb133111ed`: killed by
  `hash_is_the_splitmix64_output_numbered_by_the_key`.
- `(m / untouched as f64).ln()` changed to `(m / untouched as f64).log2()`:
  killed by
  `a_low_estimate_with_untouched_registers_becomes_m_log_m_over_untouched`,
  `small_range_correction_counts_a_few_keys_nearly_exactly`,
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `(hash << 8)` changed to `(hash << 7)`: killed by
  `estimate_of_the_instance_comes_from_registers_read_off_bit_strings`,
  `estimate_of_the_instance_is_within_three_standard_errors`,
  `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`,
  `rank_is_the_position_of_the_first_one_bit_after_the_eight_address_bits`,
  `standard_deviation_of_10000_keys_over_2048_seeds_is_within_a_twentieth_of_the_standard_error`,
  `standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error`.
- `[0; 256]` changed to `[1; 256]`: killed by
  `estimate_of_the_instance_comes_from_registers_read_off_bit_strings`,
  `matches_registers_read_off_bit_strings_on_random_files`,
  `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`,
  `rank_is_the_position_of_the_first_one_bit_after_the_eight_address_bits`,
  `small_range_correction_counts_a_few_keys_nearly_exactly`,
  `standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error`.
- `raw <= 2.5 * m` changed to `raw <= 2.0 * m`: killed by
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `1.079 / m` changed to `1.0 / m`: killed by
  `equal_registers_give_alpha_times_m_times_two_to_the_rank`,
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `m * (m / untouched as f64).ln()` changed to `m * ((m + 1.0) / (untouched as
  f64 + 1.0)).ln()`: killed by
  `a_low_estimate_with_untouched_registers_becomes_m_log_m_over_untouched`,
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.
- `raw <= 2.5 * m && untouched > 0` changed to `untouched > 0`: killed by
  `mean_estimate_over_1024_seeds_is_within_four_standard_errors_of_the_mean`,
  `standard_deviation_of_the_instance_keys_over_1024_seeds_is_below_the_standard_error`,
  `the_correction_applies_up_to_five_halves_of_m_and_only_with_an_untouched_register`.

## Missing abstractions

- Space set by a literal or a type is not reported ([#501][i501]).
- A `fold` after `select_all` did not build when tried, so the merge of
  two summaries is not written ([#504][i504]).
- The hash function is repeated in five programs ([#502][i502], "Not
  proposed").

[splitmix]: https://prng.di.unimi.it/splitmix.c
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i504]: https://github.com/DominicBurkart/marigold/issues/504
[i524]: https://github.com/DominicBurkart/marigold/issues/524
