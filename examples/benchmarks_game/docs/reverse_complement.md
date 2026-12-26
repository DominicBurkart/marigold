# reverse_complement

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#504](https://github.com/DominicBurkart/marigold/issues/504) would
  remove the `combinations(1)` stage and
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E7
  (`enumerate`) the `position` column, and
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S12
  (`sort_by`) the limits on the input. The sort that stands in for a
  reversal stays: see "Workaround".
- Source: the Benchmarks Game task
  [reverse-complement](https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/revcomp.html),
  section "How to implement", which has the table of complements. See also
  [Complementarity](https://en.wikipedia.org/wiki/Complementarity_(molecular_biology)).
- Computes: for each DNA sequence in
  `programs/reverse_complement/bases.csv`, the sequence read backwards with
  every base replaced by its complement.
- Output: one `Base` per base, in the order of the answer: the first
  sequence from its last base to its first, then the second, then the
  third. Each item has the number of its sequence, the position the base
  had in the input and the complement, in upper case.
- Limits: at most 3 sequences of at most 10,000 bases each. A row outside
  them stops the program. Two faults in a file are not caught: a repeated
  row can push bases out, and a wrong `position` gives a wrong order.
- Canonical: n bases, O(n) time, and O(L) space for the length L of the
  longest sequence, which must be held to be reversed.
- This program: O(n log n) time, because it sorts, and O(n) space, because
  it holds every row twice.
- Analyzer, with the input bound to `n`: time class `O(C(n,1))`, which is
  O(n), where the sort costs n log n
  ([#500](https://github.com/DominicBurkart/marigold/issues/500), problem
  3: `O(n log n)` is never produced). Space class `O(n)`, charged to
  `combinations(1)`; the 30,000 slots of `keep_first_n` are not counted
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)).

## Program

```text
read_file("bases.csv", csv, struct=Base)
    .ok_or_panic()
    .combinations(1)
    .map(complemented)
    .keep_first_n(30000, last_base_first)
    .return
```

One item is one base, which `combinations(1)` hands on as an array of
one `Base`. `complemented` checks the row against the limits and
replaces its letter through `complement`, which holds the table on the
description page: A with T, C with G, and each of the eleven codes that
stand for more than one base with the code for the complementary set. U is
read as T. Lower case is accepted and the result is upper case. A letter
that is not in the table makes `complement` panic.

`keep_first_n` keeps the 30,000 largest items under `last_base_first` and
emits them largest first. `last_base_first` ranks a base of an earlier
sequence above any base of a later one and, within a sequence, a later
position above an earlier one. With no more than 30,000 rows nothing is
dropped, so the stage is a sort, and its output is the reversed sequences
one after another.

## Workaround

No stage reverses a stream or a run of it. #502 lists `reverse_each` under
"Not proposed", because this is the only program that asked for it. Four
things stand in.

- The sort. `keep_first_n` with a count at least as large as the input
  returns everything in descending order. It costs n log n comparisons
  where a reversal costs n, and it holds all n bases where a reversal holds
  one sequence. Nothing proposed removes it: `sort_by` (#502, S12) is
  also a sort, with the same cost.
- The count 30,000 is a literal. `keep_first_n` drops what does not fit,
  without an error, so the program must make sure the input fits:
  `complemented` panics on a sequence number outside 1 to 3 and on a
  position of 10,000 or more, and 3 times 10,000 is 30,000. The check
  assumes that no two rows have the same sequence and position. A file
  that repeats a row can exceed the count and then loses bases silently.
  `sort_by` (#502, S12) emits every item it is given, so with it the count,
  the two limits and the silent loss go.
- `combinations(1)`. `keep_first_n` does not compile on a stream that
  comes from `read_file`
  ([#504](https://github.com/DominicBurkart/marigold/issues/504)).
  `combinations(1)` collects the rows and emits each as an array of one,
  and `keep_first_n` compiles after it. It changes nothing else. With #504
  fixed the stage goes, and `complemented` takes a `Base`.
- The `position` column. The comparison needs to know where a base stood,
  and a stream item does not know its own index. The generator writes it.
  With `enumerate()` (#499, E7) the stream would number the rows and the
  file would hold only the sequence number and the letter. Until then the
  column is trusted: the program sorts by it, so rows may come in any
  order, but a wrong number gives a wrong answer without an error.

## Departures from the task

- The limits on the input, above. The task has none.
- The task reads and writes FASTA text. The program reads CSV, one base per
  row, and returns items. `read_file` reads CSV only (a line reader is
  listed in #502 under "Not proposed"), and `chunks(60)` (#502, S3) would
  cut the output lines.

## Instance

`bases.csv` has three columns, `sequence`, `position` and `code`, and
15,000 rows: the three sequences that the fasta task generates for
N = 1500, of 3,000, 4,500 and 7,500 bases. The generator in
`tests/common/mod.rs` writes them, stepping the random number generator
once per base; it does not use the `fasta` program of this directory. The
first sequence is the fixed sequence of 287 bases, repeated: see
`docs/fasta.md`, section "Constants", and `LICENSE-BSD-3-Clause`.

## Tests

`tests/reverse_complement.rs`, built with the `io` feature.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle reverses each sequence in place as bytes and then maps every
  byte through a 256-entry table built from the test file's own copy of
  the complement pairs. `run_emits_each_sequence_reversed_and_complemented`
  compares on the instance. The tests read the answer off the stream in
  the order the items arrive; they do not use `position` to place a base,
  only to check that positions count down to 0 within each sequence.
- `output_for_the_published_input_has_the_digest_of_the_published_output`
  runs the program on the three sequences for N = 1000, which is the input
  the site publishes, formats the result as FASTA text, and compares the
  length, 10,245 bytes, and the SHA-256 digest with those of the output the
  site publishes
  (<https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/revcomp-output.txt>).
  The digest was computed from that file on 2026-12-25. Neither file is in
  the repository.
- `matches_reversal_in_place_and_undoes_itself_on_random_sequences` runs
  the program on random sequences over all 15 codes in both cases, through
  `run_in`, from a fixed seed. It also runs the program on its own output
  and expects the input back, in upper case.
- `rows_in_any_order_leave_in_the_same_order` shuffles the rows of a file
  by hand and expects the same output, so the order comes from the sort
  and not from the file.
- `comparison_ranks_an_earlier_sequence_and_then_a_later_position_higher`,
  `one_item_keeps_its_place_and_takes_the_complement`,
  `each_code_maps_to_its_documented_complement_in_either_case` and
  `a_short_sequence_worked_by_hand` are worked by hand.
- `the_largest_input_the_limits_allow_loses_no_base` runs 3 sequences of
  10,000 bases. `a_position_beyond_the_limit_panics`,
  `a_fourth_sequence_panics`, `sequence_zero_panics`,
  `a_row_of_a_fourth_sequence_panics`, `a_letter_outside_the_table_panics`
  and `a_row_with_a_letter_outside_the_table_panics` cover input outside
  the limits. `limits_are_the_documented_ones` holds the limits to the
  test file's own copies.
- `a_repeated_row_pushes_out_the_first_base_of_the_last_sequence` and
  `a_wrong_position_gives_a_wrong_order_without_an_error` pin the two
  faults the program does not catch: with one row repeated in the largest
  input, 30,000 items leave and the base at position 0 of sequence 3 is
  not among them; with wrong positions, the bases leave in the order the
  column gives. Both were added after the mutants below were run.
- `sort_that_reverses_is_reported_as_linear_time_gap_issue_500` pins the
  counts and the time class, and
  `held_rows_are_charged_to_the_stage_that_only_reshapes_them_gap_issue_504`
  the space.

## Bench

`reverse_complement` in `benchmarks_game_bench` pushes 15,000 bases per run.
Local Criterion median on 2026-12-25: 4.23 ms per run, 282 ns per base
(`cargo bench -p benchmarks_game --bench benchmarks_game_bench --features
tokio,io`, AMD Ryzen AI 7 350). The machine was running other jobs at a load
average of about 16, so read this as an upper bound. Most of the time is
probably CSV parsing and the sort; it was not profiled. This is not a
Benchmarks Game measurement: the site measures 250,000,000 bases on its own
machine.

## Mutants

Each of the 19 mutants was applied to the program, run with the command
below under `timeout 120` and restored by writing the file again. Every run
rebuilt the crate. Run on 2026-12-25. All were killed, on a suite whose
random tests have fixed seeds. After each killed mutant are the tests that
failed.

```sh
timeout 120 cargo test -p benchmarks_game --all-features --no-fail-fast \
    --test reverse_complement
```

- A maps to itself: `a_short_sequence_worked_by_hand`,
  `each_code_maps_to_its_documented_complement_in_either_case`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `one_item_keeps_its_place_and_takes_the_complement`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `rows_in_any_order_leave_in_the_same_order`,
  `run_emits_each_sequence_reversed_and_complemented`,
  `the_largest_input_the_limits_allow_loses_no_base`
- U not accepted: `a_short_sequence_worked_by_hand`,
  `each_code_maps_to_its_documented_complement_in_either_case`
- M maps to itself:
  `each_code_maps_to_its_documented_complement_in_either_case`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `run_emits_each_sequence_reversed_and_complemented`
- D maps to D:
  `each_code_maps_to_its_documented_complement_in_either_case`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `run_emits_each_sequence_reversed_and_complemented`
- W maps to S:
  `each_code_maps_to_its_documented_complement_in_either_case`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `run_emits_each_sequence_reversed_and_complemented`
- lower case not accepted: `a_short_sequence_worked_by_hand`,
  `each_code_maps_to_its_documented_complement_in_either_case`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `one_item_keeps_its_place_and_takes_the_complement`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `rows_in_any_order_leave_in_the_same_order`,
  `run_emits_each_sequence_reversed_and_complemented`
- complements of V and H swapped:
  `each_code_maps_to_its_documented_complement_in_either_case`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `run_emits_each_sequence_reversed_and_complemented`
- unknown letter becomes N: `a_letter_outside_the_table_panics`,
  `a_row_with_a_letter_outside_the_table_panics`
- every base placed in sequence 1: `a_short_sequence_worked_by_hand`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `one_item_keeps_its_place_and_takes_the_complement`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `rows_in_any_order_leave_in_the_same_order`,
  `run_emits_each_sequence_reversed_and_complemented`,
  `the_largest_input_the_limits_allow_loses_no_base`
- first base first within a sequence: `a_short_sequence_worked_by_hand`,
  `comparison_ranks_an_earlier_sequence_and_then_a_later_position_higher`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `rows_in_any_order_leave_in_the_same_order`,
  `run_emits_each_sequence_reversed_and_complemented`,
  `the_largest_input_the_limits_allow_loses_no_base`
- last sequence first: `a_short_sequence_worked_by_hand`,
  `comparison_ranks_an_earlier_sequence_and_then_a_later_position_higher`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `run_emits_each_sequence_reversed_and_complemented`,
  `the_largest_input_the_limits_allow_loses_no_base`
- sequences not compared: `a_short_sequence_worked_by_hand`,
  `comparison_ranks_an_earlier_sequence_and_then_a_later_position_higher`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `rows_in_any_order_leave_in_the_same_order`,
  `run_emits_each_sequence_reversed_and_complemented`,
  `the_largest_input_the_limits_allow_loses_no_base`
- `keep_first_n(29999, ...)`:
  `sort_that_reverses_is_reported_as_linear_time_gap_issue_500`,
  `the_largest_input_the_limits_allow_loses_no_base`
- `keep_first_n` removed: `a_short_sequence_worked_by_hand`,
  `matches_reversal_in_place_and_undoes_itself_on_random_sequences`,
  `output_for_the_published_input_has_the_digest_of_the_published_output`,
  `rows_in_any_order_leave_in_the_same_order`,
  `run_emits_each_sequence_reversed_and_complemented`,
  `sort_that_reverses_is_reported_as_linear_time_gap_issue_500`,
  `the_largest_input_the_limits_allow_loses_no_base`
- position limit not checked: `a_position_beyond_the_limit_panics`
- sequence 0 accepted: `sequence_zero_panics`
- a fourth sequence accepted: `a_fourth_sequence_panics`,
  `a_row_of_a_fourth_sequence_panics`
- longest sequence 9,999: `a_position_beyond_the_limit_panics`,
  `limits_are_the_documented_ones`,
  `one_item_keeps_its_place_and_takes_the_complement`,
  `the_largest_input_the_limits_allow_loses_no_base`
- `ok()` in place of `ok_or_panic()`:
  `sort_that_reverses_is_reported_as_linear_time_gap_issue_500`

## Missing abstractions

- Reversal of a run of items (#502, "Not proposed").
- `keep_first_n` after `read_file`
  ([#504](https://github.com/DominicBurkart/marigold/issues/504)).
- `enumerate()` (#499, E7).
- A stage that sorts everything it is given, where `keep_first_n` drops
  what exceeds its count without an error: `sort_by` (#502, S12).
- A line reader (#502, "Not proposed") and `chunks` (#502, S3), as above.
