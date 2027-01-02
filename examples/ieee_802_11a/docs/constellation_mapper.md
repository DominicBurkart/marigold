# constellation_mapper

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. `chunks`, [#502][i502] S3, removes it.
- Reference: [ETSI TS 101 475][etsi], clause 5.5, with its tables 4 and 5
  and figure 7.
- Computes: the two integer levels of the 16QAM constellation point of each
  group of four bits in `programs/constellation_mapper/groups.csv`.
- Output: one `Point` per group. `in_phase` and `quadrature` are integer
  levels from -3, -1, 1 and 3.
- Left out: the scale. Clause 5.5 also divides both levels by sqrt(10), from
  the 16QAM factor of its table 4. The program does not divide, because a
  struct with an `f64` field does not compile ([#519][i519]).
- Canonical, for the stage: n bits in, n / 4 points out, time O(n), space
  O(1).
- Analyzer, with the input bound to `n`: `$n` rows in, `$n` points out, time
  `O(n)`, exact `O(2n)`, space `O(1)`, exact `O(2)`. Here `$n` counts rows of
  four bits, not bits, so one point per row agrees with the stage's n / 4
  points for n bits.

## Program

```text
read_file("groups.csv", csv, struct=BitGroup)
    .ok_or_panic()
    .map(map_16qam)
    .return
```

`level` turns two bits into one of four levels with a Gray code: from the
lowest level to the highest the pairs are 00, 01, 11, 10, so two levels
next to each other differ in one bit. `map_16qam` gives the first two bits
of a group to the in-phase axis and the last two to the quadrature axis.
The first bit of a group comes first in the stream.

The levels are integers, and the scale they still need is stated apart from
them. `mean_power()` returns 10, the mean of `in_phase^2 + quadrature^2` over
the sixteen points. Dividing both levels by sqrt(10) gives the points a mean
power of 1, which is the purpose clause 5.5 gives for the factor of table 4.
No stage calls `mean_power()`. It is in the program so that the divisor sits
beside the levels, and
`the_mean_power_of_the_sixteen_points_is_the_stated_divisor` checks it against
them. A `Point` with two `f64` fields would not compile ([#519][i519]), and
integer levels compare exactly.

The program covers 16QAM. BPSK, QPSK and 64QAM, the other three mappings
of clause 5.5, are left out.

## The workaround

The stage reads a stream of bits and takes them four at a time. No stage
groups items today, so the data file does it: each row holds four bits.
With `chunks` ([#502][i502] S3) the file would hold one bit per row and
the program would be
`read_file("bits.csv", ..).ok_or_panic().chunks(4).map(map_16qam)`, with
`map_16qam` taking `[Bit; 4]`. The analyzer would then report n / 4 points
for n bits.

## Instance

`groups.csv` has the columns `first`, `second`, `third` and `fourth`, and
12,096 rows of random bits drawn with seed 55 by `generated_bits` in
`tests/constellation_mapper.rs`. One frame of 84 symbols has 4,032 points,
so the file holds the groups of three such frames to pass the 10,000
items per run the bench needs.

Each column is an `enum Bit` with the variants `0` and `1`, so a row that
holds anything else fails in `ok_or_panic()`.

## Tests

`tests/constellation_mapper.rs`, built with the `io` feature.

- The oracle has no table. It decodes the Gray code arithmetically: the
  rank of a pair is twice its first bit plus the XOR of its two bits, and
  the level is twice the rank minus 3.
- `maps_every_group_of_the_instance` and
  `matches_gray_decoding_on_random_files` compare the program with the
  oracle, the second on random files with `run_in`.
- Five tests run the program on the sixteen possible groups and check
  properties that do not depend on the oracle:
  `the_sixteen_groups_fill_the_four_by_four_grid`,
  `nearest_neighbours_differ_in_exactly_one_bit` (all 48 ordered pairs of
  nearest neighbours), `the_first_pair_sets_only_the_in_phase_level`,
  `a_first_bit_of_one_is_on_the_positive_side` and
  `the_mean_power_of_the_sixteen_points_is_the_stated_divisor`.
- `emits_nothing_for_an_empty_file`,
  `a_value_that_is_not_a_bit_is_rejected`.
- `emits_one_point_per_row_grouped_in_the_file_gap_issue_502` pins what
  the analyzer reports.

## Bench

`constellation_mapper` in `ieee_802_11a_bench` pushes 12,096 groups per
run. Local Criterion median on 2026-12-25: 2.79 ms per run, 231 ns per
group (`cargo bench -p ieee_802_11a --bench ieee_802_11a_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average about 16 from other jobs, so
read it as an upper bound).

## Mutants

Each mutant below was applied to the program, the tests were run with `cargo
test -p ieee_802_11a --all-features --test constellation_mapper
--no-fail-fast`, and the program was restored. All were killed.

- all four levels of `level` negated: killed by
  `a_first_bit_of_one_is_on_the_positive_side`,
  `maps_every_group_of_the_instance`,
  `matches_gray_decoding_on_random_files`.
- the levels of the pairs 01 and 11 swapped: killed by
  `a_first_bit_of_one_is_on_the_positive_side`,
  `maps_every_group_of_the_instance`,
  `matches_gray_decoding_on_random_files`,
  `nearest_neighbours_differ_in_exactly_one_bit`.
- the levels of the pairs 11 and 10 swapped, which is plain binary order and
  not a Gray code: killed by
  `maps_every_group_of_the_instance`,
  `matches_gray_decoding_on_random_files`,
  `nearest_neighbours_differ_in_exactly_one_bit`.
- `level(group.first, group.second)` changed to `level(group.second,
  group.first)`: killed by
  `a_first_bit_of_one_is_on_the_positive_side`,
  `maps_every_group_of_the_instance`,
  `matches_gray_decoding_on_random_files`.
- the two axes swapped: `in_phase` from the last two bits, `quadrature` from
  the first two: killed by
  `a_first_bit_of_one_is_on_the_positive_side`,
  `maps_every_group_of_the_instance`,
  `matches_gray_decoding_on_random_files`,
  `the_first_pair_sets_only_the_in_phase_level`.
- `mean_power` changed from `10` to `9`: killed by
  `the_mean_power_of_the_sixteen_points_is_the_stated_divisor`.
- `level(group.third, group.fourth)` changed to `level(group.third,
  group.second)`: killed by
  `maps_every_group_of_the_instance`,
  `matches_gray_decoding_on_random_files`,
  `nearest_neighbours_differ_in_exactly_one_bit`,
  `the_first_pair_sets_only_the_in_phase_level`,
  `the_sixteen_groups_fill_the_four_by_four_grid`.

[etsi]: https://www.etsi.org/deliver/etsi_ts/101400_101499/101475/01.03.01_60/ts_101475v010301p.pdf
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i519]: https://github.com/DominicBurkart/marigold/issues/519
