# bloom_filter

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. The stream builds the filter; the membership query
  runs in the test. A second stream checked against a one-row relation,
  [#499][i499] E4, removes it if a stream that ends in `fold` may serve as
  the relation.
- Source: Bloom (1970), <https://doi.org/10.1145/362686.362692>; section
  2.7 of Cormode and Yi (2020). Neither the paper nor the book was read;
  see "Where the rules come from".
- Computes: a filter of 4,096 bits over the keys of
  `programs/bloom_filter/members.csv`. A key that was inserted always
  passes `maybe_contains`; a key that was not passes with a probability
  that depends on how full the filter is, about 1.7 percent for this file.
- Output: one `[u64; 64]`, the bits.
- Canonical: n items in, one filter out, time O(n k) for k probes, space
  m bits; here k = 7 and m = 4,096.
- Analyzer, with the input bound to `n`: `$n` items in, 1 out, time `O(n)`,
  exact `O(2n)`. The seven probes inside `insert` are not counted
  ([#416][i416]). Space is reported as `O(1)`, exact `O(2)`: the 4,096
  bits do not appear ([#501][i501]).

## Program

```text
read_file("members.csv", csv, struct=Member)
    .ok_or_panic()
    .fold(empty, insert)
    .return
```

`insert` sets seven bits for a key, one per probe. `maybe_contains`
answers true only if all seven bits of a key are set. Probe j of a key is
bit `splitmix64(seed + j, key) % 4096`: seven SplitMix64 sequences started
at the seeds 1970 to 1976. `finalise` and `splitmix64` are the `next`
function of [Vigna's `splitmix.c`][splitmix], written to take the
output's number in place of a stored state.

With d distinct keys inserted, the chance that a key never inserted
passes is about (1 - e^(-k d / m))^k. That estimate assumes k independent
hash functions with uniformly random values. Here the seven are one mixer
on inputs offset by the probe number, which stands in for them and is not
proved to be such a family. No two (probe, key) pairs with 32-bit keys
share a mixer input, so no two probes are the same hash by construction;
their bits may still coincide.

The bit number is a hash modulo 4,096, never a value read from the file,
so indexing cannot go out of range. [#517][i517], on programs that index
by an input field, does not apply.

## The workaround

A filter is built to be asked. The question needs two inputs, the filter
and a probe key, and a function in a stream sees one item. So the program
ends at the filter, `maybe_contains` is a function of the program that no
stage calls, and the test calls it. The bench times insertion only.

With the relation stages of [#499][i499] E4 the whole algorithm would be
a program, if a named stream that ends in `fold` may serve as the
relation:

```text
filter = read_file("members.csv", csv, struct=Member)
    .ok_or_panic()
    .fold(empty, insert)
read_file("probes.csv", csv, struct=Probe)
    .ok_or_panic()
    .all_of(filter, passes)
    .return
```

[#499][i499] does not say whether such a one-row relation is allowed.

## Where the rules come from

Setting k hashed bits per key and testing all k is the method as
generally known, and so is the false-positive estimate. That Bloom's paper
states them in this form is UNVERIFIED: the paper was not read (see the
README, "Which sources were read").

## Differences

- m and k are literals. The seven probes are a loop in `insert`; emitting
  them as items needs `flatten` ([#502][i502] S5).

## Instance

`members.csv` has one column, `key`, and 10,000 rows, written by
`generated_keys` in `tests/bloom_filter.rs`: `skewed_keys` in
`tests/common/mod.rs` with seed 1970 and widths up to 9 bits. It has 479
distinct keys, about 8.6 bits of filter per key, and sets 2,302 bits. The
expected false-positive rate is 1.7 percent; of 20,000 keys from 1,000,000
up, none of them members, 350 pass, which is 1.75 percent.

## Tests

`tests/bloom_filter.rs`, built with the `io` feature.

- The oracle is the set of distinct keys.
  `every_member_of_the_instance_passes` checks there is no false negative.
  `false_positive_rate_of_the_instance_is_within_twice_the_expected_rate`
  measures the rate over 20,000 non-members and requires it between half
  and twice the estimate above, with the test's own k and m. The factor
  of two is a margin chosen by the implementer: the estimate is an
  approximation, and the measured rate is one draw.
- The bits are checked by a second route: the test runs seven sequential
  SplitMix64 generators, with its own constants and seeds, to the largest
  key, and collects the bit numbers of the members in a set.
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`
  and `sets_the_bits_the_sequential_generators_give_on_random_files`
  compare the filter with it. It pins the hash scheme; it shares the
  definition of a probe with the program.
- `a_key_with_any_one_of_its_seven_bits_clear_is_rejected` builds a filter
  by hand with one bit missing, once for each of the seven.
- `a_key_passes_exactly_when_its_seven_bits_are_set` is a proptest.
- `an_empty_filter_rejects_every_key` runs a header-only file.
- `stream_builds_the_filter_and_the_test_queries_it_workaround_issue_499_e4`
  pins the stage counts: the stream ends at the fold.
- `seven_probes_per_member_are_counted_as_one_step_gap_issue_416` and
  `space_for_4096_bits_is_reported_as_constant_gap_issue_501` pin the
  exact time and the space.

## Bench

`bloom_filter` in `cormode_yi_summaries_bench` pushes 10,000 members per run.
Local Criterion median on 2026-12-25: 1.42 ms per run, 142 ns per member (`cargo
bench -p cormode_yi_summaries --bench cormode_yi_summaries_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average between 5 and 10 from other jobs, so
read it as an upper bound).

## Mutants

These mutants were chosen by hand; they are not a mutation-coverage figure. Each
was applied to the program, run with `cargo test -p cormode_yi_summaries
--all-features --test bloom_filter --no-fail-fast` and reverted. The whole list
was last run on 2026-12-25. The current tests kill all of them.

- `% 4096` changed to `% 2048`: killed by
  `a_key_passes_exactly_when_its_seven_bits_are_set`,
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`,
  `false_positive_rate_of_the_instance_is_within_twice_the_expected_rate`,
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.
- `for probe in 0..7` changed to `for probe in 0..6`: killed by
  `every_member_of_the_instance_passes`,
  `false_positive_rate_of_the_instance_is_within_twice_the_expected_rate`,
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.
- `(0..7).all` changed to `(0..6).all`: killed by
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`.
- `|= 1 <<` changed to `^= 1 <<`: killed by
  `every_member_of_the_instance_passes`,
  `false_positive_rate_of_the_instance_is_within_twice_the_expected_rate`,
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.
- `& 1 == 1` changed to `& 1 == 0`: killed by
  `a_key_passes_exactly_when_its_seven_bits_are_set`,
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`,
  `an_empty_filter_rejects_every_key`, `every_member_of_the_instance_passes`,
  `false_positive_rate_of_the_instance_is_within_twice_the_expected_rate`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.
- `seed() + probe` changed to `seed()`: killed by
  `a_key_passes_exactly_when_its_seven_bits_are_set`,
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`,
  `false_positive_rate_of_the_instance_is_within_twice_the_expected_rate`,
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.
- `1970` changed to `1971`: killed by
  `a_key_passes_exactly_when_its_seven_bits_are_set`,
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`,
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.
- `(0..7).all` changed to `(0..7).any`: killed by
  `a_key_passes_exactly_when_its_seven_bits_are_set`,
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`,
  `false_positive_rate_of_the_instance_is_within_twice_the_expected_rate`.
- `(z ^ (z >> 30))` changed to `(z ^ (z >> 29))`: killed by
  `a_key_passes_exactly_when_its_seven_bits_are_set`,
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`,
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.
- `|= 1 << (at % 64)` changed to `|= 3 << (at % 64)`: killed by
  `false_positive_rate_of_the_instance_is_within_twice_the_expected_rate`,
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.
- `(0..7).all` changed to `(1..7).all`: killed by
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`.
- `splitmix64(seed() + probe, key)` changed to `splitmix64(seed() + probe % 6,
  key)`: killed by `a_key_passes_exactly_when_its_seven_bits_are_set`,
  `a_key_with_any_one_of_its_seven_bits_clear_is_rejected`,
  `filter_of_the_instance_sets_the_bits_the_sequential_generators_give`,
  `sets_the_bits_the_sequential_generators_give_on_random_files`.

## Missing abstractions

- A stream checked against the one-item result of another stream's fold
  ([#499][i499] E4, with the clarification above).
- Space set by a literal or a type is not reported ([#501][i501]).
- Work inside a function is counted as one step ([#416][i416]).
- The hash function is repeated in five programs ([#502][i502], "Not
  proposed").

[splitmix]: https://prng.di.unimi.it/splitmix.c
[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i517]: https://github.com/DominicBurkart/marigold/issues/517
