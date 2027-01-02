# interleaver

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. `chunks`, [#502][i502] S3, with `flatten`,
  [#502][i502] S5, removes it.
- Reference: [ETSI TS 101 475][etsi], clause 5.4.
- The stage emits every coded bit: n bits in, n bits out, each block of
  one OFDM symbol in a new order.
- The program emits one item: the 192 interleaved bits of the last symbol
  of `programs/interleaver/coded.csv`. The 83 symbols before it in the
  instance pass through the same buffer and are overwritten, not emitted.
  What the program does to a symbol is the whole of the stage's rule for a
  16QAM symbol of 192 bits; what it leaves out is emitting each symbol
  when it is full.
- Output: one `[Bit; 192]`, the last symbol in the order it is sent.
- Canonical, for the stage: n bits in, n out, time O(n), space O(w) for a
  symbol of w coded bits, here 192.
- Analyzer, with the input bound to `n`: `$n` bits in, 1 out, time `O(n)`,
  exact `O(2n)`, space `O(1)`, exact `O(2)`. The count out is 1 where the
  stage's is n ([#502][i502] S3, S5), the buffer of 192 bits does not appear
  in the space ([#501][i501]), and the copy of that buffer for every bit does
  not appear in the time ([#416][i416], [#524][i524]).

## The gap

The stage holds one symbol and emits it when it is full. Today only a
`fold` can hold a symbol, and a `fold` emits once, at the end of the input.

With `chunks` ([#502][i502] S3) and `flatten` ([#502][i502] S5) the stage
is `read_file(..).ok_or_panic().chunks(192).map(permute).flatten()`, where
`permute` takes and returns `[Bit; 192]`. The file then needs no `index`
column, and a short last symbol would be a panic, as [#502][i502] S3
proposes.

One form that should emit n bits today was tried and does not compile. A `map`
that tags each bit with its place after interleaving, followed by
`keep_first_n(16128, earlier_position)`, would sort the whole file into the
sent order, with the file's length as a literal. `marigold check` accepts it
and the generated Rust is rejected, because the stream that `read_file`
produces is not `Sync`. [#504][i504] reports this, with and without a `map`
between the two stages. That form would also hold all n bits where the stage
holds 192.

## Nearest program

```text
read_file("coded.csv", csv, struct=CodedBit)
    .ok_or_panic()
    .fold(empty_symbol, store)
    .return
```

The fold's state is a buffer of one symbol. `store` writes one bit into
the buffer at the place the two permutations of clause 5.4 give it. Both
work on a bit's `place` in its symbol, counted from 0, for a symbol of
`width` coded bits. All divisions are integer divisions.

- `first_permutation` pictures the symbol written row by row into a table
  of 16 columns, so the bit sits in `column = place % 16` and
  `row = place / 16`, and the table has `rows = width / 16`. Reading the
  table out column by column puts the bit at `rows * column + row`.
  Neighbouring coded bits end up `rows` places apart.
- `second_permutation` cuts the result into runs, each `run` places long,
  where `run` is half the coded bits per subcarrier and at least 1. A bit at
  `offset` in its run moves to `(offset + run - column % run) % run` in the
  same run, where `column = after_first / rows` is the table column the bit
  was read from. Every run in a column is rotated by the column's number, so
  neighbouring coded bits land on bits of different significance in their
  constellation points.

The program's arithmetic is arranged around the table and is not the clause's
own presentation of the two rules. That the two agree is a derivation by the
author of the program, not a test: the oracle is built from the same
table, so the tests show that the program matches the table for the four
symbol sizes and would not notice a table that misreads the clause. The two
tests on neighbouring bits check the purposes clause 5.4 states.

`place` is `index % 192`, read from the file's `index` column. The `chunks`
form needs no position. If `enumerate` ([#499][i499] E7) lands before
`chunks`, the `fold` form would take the position from it and the file would
lose the column.

Each step can cost a copy of the whole buffer. `store` takes the 192-cell
state by value, writes one cell and returns it, and the generated `fold` moves
the state for every item. [#524][i524] is about that move; whether the
compiler removes it was not measured. The analyzer charges a user function one
unit whatever it does ([#416][i416]), so it reports exact time `O(2n)` for
work that may be 192 cells per bit.
`charges_one_unit_for_a_step_that_copies_the_whole_symbol_gap_issue_416` pins
the report and the size of the state.

Every symbol overwrites all 192 places, so the buffer is not cleared
between symbols. If the file ends inside a symbol, the places that symbol
did not reach still hold the symbol before it, and nothing reports that:
`does_not_notice_a_short_last_symbol_gap_issue_502` pins it.

The buffer is 192 bits, the symbol size of 16QAM, and
`coded_bits_per_subcarrier()` is 4. The two permutation functions take the
sizes as arguments and the tests run them for the four modulations of
clause 5.1, table 1: 48, 96, 192 and 288 coded bits per symbol.

## Instance

`coded.csv` has the columns `index` and `value`, and 16,128 rows of random
bits drawn with seed 54 by `generated_bits` in `tests/interleaver.rs`:
84 symbols of 192. The test helper that reads the file asserts that
`index` is the row number from 0.

`value` is an `enum Bit` with the variants `0` and `1`, so a row that holds
anything else fails in `ok_or_panic()`.

## Tests

`tests/interleaver.rs`, built with the `io` feature.

- The oracle has neither formula. It builds the table of 16 columns as
  nested vectors, reads each column from top to bottom, cuts the column
  into runs of `run` places and rotates each run by the column number with the
  standard library's `rotate_left`. That gives, for each place after
  interleaving, the place the bit came from.
- A test recovers every interleaved symbol from the program by running it
  on the first symbol, the first two, and so on.
- `ends_the_instance_with_its_last_symbol_interleaved` and
  `interleaves_every_symbol_of_the_instance_one_prefix_at_a_time` compare
  the program with the oracle on the instance.
- `matches_the_matrix_on_random_files_of_whole_symbols` runs it on random
  files of 1 to 3 symbols.
- `both_permutations_agree_with_the_matrix_for_every_mode` and
  `each_permutation_is_one_to_one_for_every_mode` call the program's two
  functions for the four symbol sizes.
- `neighbouring_coded_bits_go_to_subcarriers_that_are_not_neighbours` and
  `neighbouring_coded_bits_take_turns_at_each_significance` check the two
  purposes clause 5.4 gives for the permutations, for the four sizes.
- `deinterleaving_the_output_restores_the_bits` puts each output bit back
  at the place the oracle says it came from.
- `an_empty_file_leaves_the_empty_symbol`,
  `a_value_that_is_not_a_bit_is_rejected`.
- `does_not_notice_a_short_last_symbol_gap_issue_502` pins what a file
  that ends inside a symbol returns.
- `returns_one_symbol_where_n_interleaved_bits_are_wanted_gap_issue_502`,
  `reports_constant_space_for_a_buffer_of_one_symbol_gap_issue_501` and
  `charges_one_unit_for_a_step_that_copies_the_whole_symbol_gap_issue_416`
  pin what the analyzer reports.

## Bench

`interleaver` in `ieee_802_11a_bench` pushes 16,128 coded bits per run.
Local Criterion median on 2026-12-25: 2.00 ms per run, 124 ns per bit
(`cargo bench -p ieee_802_11a --bench ieee_802_11a_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average about 16 from other jobs, so
read it as an upper bound).

## Mutants

Each mutant below was applied to the program, the tests were run with `cargo
test -p ieee_802_11a --all-features --test interleaver --no-fail-fast`, and
the program was restored. All were killed.

- the result of `first_permutation` changed to `place`: killed by
  `both_permutations_agree_with_the_matrix_for_every_mode`,
  `deinterleaving_the_output_restores_the_bits`,
  `does_not_notice_a_short_last_symbol_gap_issue_502`,
  `ends_the_instance_with_its_last_symbol_interleaved`,
  `interleaves_every_symbol_of_the_instance_one_prefix_at_a_time`,
  `matches_the_matrix_on_random_files_of_whole_symbols`,
  `neighbouring_coded_bits_go_to_subcarriers_that_are_not_neighbours`,
  `neighbouring_coded_bits_take_turns_at_each_significance`.
- the result of `second_permutation` changed to `after_first`: killed by
  `both_permutations_agree_with_the_matrix_for_every_mode`,
  `deinterleaving_the_output_restores_the_bits`,
  `does_not_notice_a_short_last_symbol_gap_issue_502`,
  `ends_the_instance_with_its_last_symbol_interleaved`,
  `interleaves_every_symbol_of_the_instance_one_prefix_at_a_time`,
  `matches_the_matrix_on_random_files_of_whole_symbols`,
  `neighbouring_coded_bits_take_turns_at_each_significance`.
- `offset + run - column % run` changed to `offset + run + column % run`:
  killed by
  `both_permutations_agree_with_the_matrix_for_every_mode`,
  `neighbouring_coded_bits_take_turns_at_each_significance`.
- `(per_subcarrier / 2).max(1)` changed to `per_subcarrier.max(1)`: killed by
  `both_permutations_agree_with_the_matrix_for_every_mode`,
  `deinterleaving_the_output_restores_the_bits`,
  `does_not_notice_a_short_last_symbol_gap_issue_502`,
  `ends_the_instance_with_its_last_symbol_interleaved`,
  `interleaves_every_symbol_of_the_instance_one_prefix_at_a_time`,
  `matches_the_matrix_on_random_files_of_whole_symbols`.
- `coded_bits_per_subcarrier` changed from `4` to `2`: killed by
  `deinterleaving_the_output_restores_the_bits`,
  `does_not_notice_a_short_last_symbol_gap_issue_502`,
  `ends_the_instance_with_its_last_symbol_interleaved`,
  `interleaves_every_symbol_of_the_instance_one_prefix_at_a_time`,
  `matches_the_matrix_on_random_files_of_whole_symbols`.
- `stored[after_second as usize]` changed to `stored[after_first as usize]`:
  killed by
  `deinterleaving_the_output_restores_the_bits`,
  `does_not_notice_a_short_last_symbol_gap_issue_502`,
  `ends_the_instance_with_its_last_symbol_interleaved`,
  `interleaves_every_symbol_of_the_instance_one_prefix_at_a_time`,
  `matches_the_matrix_on_random_files_of_whole_symbols`.
- `bit.index % width` changed to `bit.index % 96`: killed by
  `deinterleaving_the_output_restores_the_bits`,
  `does_not_notice_a_short_last_symbol_gap_issue_502`,
  `ends_the_instance_with_its_last_symbol_interleaved`,
  `interleaves_every_symbol_of_the_instance_one_prefix_at_a_time`,
  `matches_the_matrix_on_random_files_of_whole_symbols`.
- `rows * column + row` changed to `rows * column + (rows - 1 - row)`: killed
  by
  `both_permutations_agree_with_the_matrix_for_every_mode`,
  `deinterleaving_the_output_restores_the_bits`,
  `does_not_notice_a_short_last_symbol_gap_issue_502`,
  `ends_the_instance_with_its_last_symbol_interleaved`,
  `interleaves_every_symbol_of_the_instance_one_prefix_at_a_time`,
  `matches_the_matrix_on_random_files_of_whole_symbols`.
- `let rows = width / 16;` changed to `let rows = 12;`: killed by
  `both_permutations_agree_with_the_matrix_for_every_mode`,
  `each_permutation_is_one_to_one_for_every_mode`,
  `neighbouring_coded_bits_take_turns_at_each_significance`.

[etsi]: https://www.etsi.org/deliver/etsi_ts/101400_101499/101475/01.03.01_60/ts_101475v010301p.pdf
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i504]: https://github.com/DominicBurkart/marigold/issues/504
[i524]: https://github.com/DominicBurkart/marigold/issues/524
