# puncture

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. `enumerate`, [#499][i499] E7, removes it.
- Reference: [ETSI TS 101 475][etsi], clause 5.3.2 and the code rate 3/4
  row of table 3.
- Computes: the coded bits of `programs/puncture/coded.csv` that are sent
  at code rate 3/4. Four of every six coded bits are sent.
- Output: one `Bit` per sent bit, in file order.
- Canonical: n coded bits in, exactly 4n/6 out when n is a multiple of 6,
  time O(n), space O(1).
- Analyzer, with the input bound to `n`: `$n` in, `0 to $n` out, time `O(n)`,
  exact `O(3n)`, space `O(1)`, exact `O(3)`. The time and space classes match
  the canonical ones. The bound `0 to $n` is the analyzer's answer for any
  `filter`, by design; the true count is 4 of every 6.

## Program

```text
read_file("coded.csv", csv, struct=CodedBit)
    .ok_or_panic()
    .filter(is_transmitted)
    .map(value)
    .return
```

Clause 5.3.2 deals the coded bits alternately into two sub-streams: the bits
at even positions, which are the encoder's X output, and the bits at odd
positions, its Y output. Each sub-stream has a pattern of three places
that repeats. `pattern` returns it: the first sub-stream sends its first
and second bit of every three, the second sends its first and third.
`is_transmitted` finds a bit's sub-stream and its place in that sub-stream
from `index` and looks the place up in the pattern. The sent bits keep
their order.

The program covers the code rate 3/4. Table 3 also has a rate 9/16, which
is left out, and a rate 1/2 that sends everything. The first puncturing
scheme of clause 5.3.1, P1, is left out as well; it belongs to the framing
of HIPERLAN/2 PDU trains.

## The workaround

A stage cannot ask where an item is in the stream. The `index` column of
the data file does that job. With `enumerate` ([#499][i499] E7) the file
would hold only `value` and the program would be
`read_file(..).ok_or_panic().enumerate().filter(is_transmitted).map(value)`.

The program trusts the column. A row is kept or dropped by its `index`
value, not by where it arrives in the file, which
`selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499` pins.

E7 would not change the analyzer's count: it reports `0 to $n` items out today
and would with `enumerate`. That is by design: the predicate of a `filter` is
user code, so the analyzer bounds the count and does not guess how many items
the predicate keeps. The true count is 4 of every 6, which
`raises_the_code_rate_from_one_half_to_three_quarters` checks on the program's
output.

## Instance

`coded.csv` has the columns `index` and `value`, and 24,192 rows of random
bits drawn with seed 34 by `generated_bits` in `tests/puncture.rs`. That
is the coded output for 12,096 data bits at rate 1/2. The program sends
16,128 of them, which is 84 symbols of 192 coded bits, the 16QAM mode of
code rate 3/4 in clause 5.1, table 1. The test helper that reads the file
asserts that `index` is the row number from 0.

`value` is an `enum Bit` with the variants `0` and `1`, so a row that holds
anything else fails in `ok_or_panic()`.

## Tests

`tests/puncture.rs`, built with the `io` feature.

- The program is written from the two patterns of table 3. The first
  oracle is written from the table's other column, the sent sequence: it
  splits the input into two vectors and, for every three places, pushes
  the first sub-stream's first bit, the second's first, the first's
  second and the second's third.
- The second oracle maps the place of a sent bit back to its place before
  puncturing, places 0, 1, 2 and 5 of every six, and reads the input
  there. It is what a depuncturer does before it inserts erasures.
- `sends_the_transmitted_sequence_of_the_instance` and
  `every_sent_bit_is_found_again_at_its_place_before_puncturing` use the
  two oracles on the instance.
- `matches_the_transmitted_sequence_on_random_files` runs the program on
  random files of 0 to 60 bits with `run_in`, including lengths that are
  not a multiple of 6.
- `raises_the_code_rate_from_one_half_to_three_quarters` checks the counts:
  4 of 6 sent, 3 data bits for 4 sent bits, a whole number of symbols.
- `drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other`
  marks the two dropped places of every six and sees none of the marks.
- `sends_nothing_for_an_empty_file`,
  `a_value_that_is_not_a_bit_is_rejected`.
- `selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499`
  pins that the program trusts the `index` column.
- `reports_at_most_n_because_a_filter_is_opaque` asserts the analyzer's
  report.

## Bench

`puncture` in `ieee_802_11a_bench` pushes 24,192 coded bits per run. Local
Criterion median on 2026-12-25: 5.15 ms per run, 213 ns per bit (`cargo
bench -p ieee_802_11a --bench ieee_802_11a_bench --features tokio,io`, AMD
Ryzen AI 7 350, load average about 16 from other jobs, so read it as an
upper bound).

## Mutants

Each mutant below was applied to the program, the tests were run with `cargo
test -p ieee_802_11a --all-features --test puncture --no-fail-fast`, and the
program was restored. All were killed.

- the first sub-stream's pattern `[true, true, false]` changed to `[true,
  false, true]`: killed by
  `drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other`,
  `every_sent_bit_is_found_again_at_its_place_before_puncturing`,
  `matches_the_transmitted_sequence_on_random_files`,
  `selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499`,
  `sends_the_transmitted_sequence_of_the_instance`.
- the second sub-stream's pattern `[true, false, true]` changed to `[true,
  true, false]`: killed by
  `drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other`,
  `every_sent_bit_is_found_again_at_its_place_before_puncturing`,
  `matches_the_transmitted_sequence_on_random_files`,
  `selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499`,
  `sends_the_transmitted_sequence_of_the_instance`.
- `bit.index % 2` changed to `bit.index % 3`: killed by
  `drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other`,
  `every_sent_bit_is_found_again_at_its_place_before_puncturing`,
  `matches_the_transmitted_sequence_on_random_files`,
  `raises_the_code_rate_from_one_half_to_three_quarters`,
  `selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499`,
  `sends_the_transmitted_sequence_of_the_instance`.
- `place % 3` changed to `place % 2`: killed by
  `drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other`,
  `every_sent_bit_is_found_again_at_its_place_before_puncturing`,
  `matches_the_transmitted_sequence_on_random_files`,
  `raises_the_code_rate_from_one_half_to_three_quarters`,
  `selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499`,
  `sends_the_transmitted_sequence_of_the_instance`.
- `bit.index / 2` changed to `bit.index / 3`: killed by
  `drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other`,
  `every_sent_bit_is_found_again_at_its_place_before_puncturing`,
  `matches_the_transmitted_sequence_on_random_files`,
  `selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499`,
  `sends_the_transmitted_sequence_of_the_instance`.
- `.filter(is_transmitted)` removed: killed by
  `drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other`,
  `every_sent_bit_is_found_again_at_its_place_before_puncturing`,
  `matches_the_transmitted_sequence_on_random_files`,
  `raises_the_code_rate_from_one_half_to_three_quarters`,
  `reports_at_most_n_because_a_filter_is_opaque`,
  `selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499`,
  `sends_the_transmitted_sequence_of_the_instance`.
- `sub_stream == 0` changed to `sub_stream == 1`: killed by
  `drops_the_third_bit_of_the_first_sub_stream_and_the_second_of_the_other`,
  `every_sent_bit_is_found_again_at_its_place_before_puncturing`,
  `matches_the_transmitted_sequence_on_random_files`,
  `selects_by_the_index_column_and_not_by_arrival_order_gap_issue_499`,
  `sends_the_transmitted_sequence_of_the_instance`.

[etsi]: https://www.etsi.org/deliver/etsi_ts/101400_101499/101475/01.03.01_60/ts_101475v010301p.pdf
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
