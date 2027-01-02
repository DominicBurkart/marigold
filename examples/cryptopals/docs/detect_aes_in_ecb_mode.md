# detect_aes_in_ecb_mode

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S2
  (`fold_by`) would give the linear form. S3 (`chunks`) is part of what
  cutting the blocks needs; see "Workaround".
- Source: [Cryptopals challenge 8](https://cryptopals.com/sets/1/challenges/8).
  The property it relies on is in section 6.1 of
  [NIST SP 800-38A](https://doi.org/10.6028/NIST.SP.800-38A) (2001): in ECB
  mode, equal plaintext blocks give equal ciphertext blocks under one key.
  See also
  [Block cipher mode of operation](https://en.wikipedia.org/wiki/Block_cipher_mode_of_operation).
- Computes: the lowest-numbered line of
  `programs/detect_aes_in_ecb_mode/blocks.csv` in which the same 16-byte
  block occurs twice.
- Output: one `u32`, the line number, or nothing when no line repeats a
  block.
- Canonical: with a hash set, n blocks, O(n) expected time and O(n)
  space. This program compares pairs instead: C(n, 2) pairs, O(n^2) time,
  O(n) space.
- Analyzer, with the input bound to `n`: `C($n, 2)` pairs after
  `combinations(2)`, between 0 and `C($n, 2)` after the filter, at most one
  item at the end; time class `O(C(n,2))`, which is the quadratic class;
  space class `O(n)`; the input is collected. All match the program as
  written, which is quadratic where the canonical form is linear.

The generator does one job for the program: it cuts every ciphertext
into 16-byte blocks and writes each block on its own row beside the
number of its line.

## Program

```text
read_file("blocks.csv", csv, struct=HexBlock)
    .ok_or_panic()
    .map(parse)
    .combinations(2)
    .filter(repeats_within_line)
    .map(line_of)
    .keep_first_n(1, lowest)
    .return
```

One row is one ciphertext block with the number of the line it belongs to.
`parse` turns its 32 hexadecimal digits into a `u128`, so each block is
decoded once and two spellings of one block compare equal. The search
space is the stream of pairs of blocks. `repeats_within_line` judges one
pair: same line, same block. `keep_first_n` keeps the lowest line number,
so the answer does not depend on the order of the pairs.

A block that two different lines share is not a repeat: the question is
whether one ciphertext repeats itself.

## Workaround

Two things stand in for stages that do not exist.

- The comparison of all pairs stands in for a fold per key. The linear
  form counts occurrences of each pair of line and block, with `fold_by`
  (#502, S2), and filters the counts above one. Here `combinations(2)`
  makes every pair of rows, C(n, 2) of them, and collects the input to
  do it.
- The rows are blocks already. A ciphertext per row would need `chunks`
  (#502, S3) and items of varying length or one stream per line, neither
  of which is proposed.

## Instance

`blocks.csv` has two columns, `line` and `hex`, and 600 rows: 60 lines of
10 blocks. Every line encrypts 160 bytes of generated prose in which the
eighth block is a copy of the third. Line 37 is encrypted in ECB mode and
the other 59 in CBC mode, each with its own initialization vector, all
under one key with the test's own AES. So every plaintext repeats a block
and only the ECB line shows it.

## Tests

`tests/detect_aes_in_ecb_mode.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle is a hash set: it scans the rows once and reports the lowest
  line that holds a pair of line and block it has seen before.
- `finds_the_one_line_encrypted_in_ecb_mode` checks the program and the
  oracle against the line the generator encrypted in ECB mode.
- `every_line_encrypts_a_plaintext_that_repeats_a_block` checks the
  instance's premise.
- `a_block_shared_by_two_lines_is_not_a_repeat`,
  `the_lowest_of_several_repeating_lines_is_returned`,
  `blocks_that_differ_in_one_bit_are_not_a_repeat` and
  `the_same_block_in_either_case_is_a_repeat` are worked by hand.
- `a_block_is_read_as_a_big_endian_number`, `a_short_block_is_refused`,
  `a_block_with_a_letter_past_f_is_refused` and
  `an_empty_file_and_a_single_block_have_no_pairs` cover the input.
- `matches_a_hash_set_scan_on_random_files` runs the program on random
  files of up to 14 rows with `run_in`. Blocks come from six values and
  lines from five, so repeats within and across lines are common.
- `pushes_at_least_ten_thousand_pairs` and
  `all_pairs_are_n_choose_2_where_a_fold_per_key_is_linear_gap_issue_502`
  assert the counts. The second pins the quadratic stand-in.

## Bench

`detect_aes_in_ecb_mode` in `cryptopals_bench` pushes 179,700 pairs per
run, from 600 rows. Local Criterion median on 2026-12-25: 2.22 ms per run,
12 ns per pair (`cargo bench -p cryptopals --bench cryptopals_bench
--features tokio,io`, AMD Ryzen AI 7 350). The machine was running other
jobs at a load average of about 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test detect_aes_in_ecb_mode
```

- line not compared:
  `a_block_shared_by_two_lines_is_not_a_repeat`,
  `matches_a_hash_set_scan_on_random_files`
- block not compared:
  `a_block_shared_by_two_lines_is_not_a_repeat`,
  `blocks_that_differ_in_one_bit_are_not_a_repeat`,
  `finds_the_one_line_encrypted_in_ecb_mode`,
  `matches_a_hash_set_scan_on_random_files`
- only the low 64 bits compared:
  `blocks_that_differ_in_one_bit_are_not_a_repeat`
- only the high 64 bits compared:
  `blocks_that_differ_in_one_bit_are_not_a_repeat`
- highest line kept:
  `matches_a_hash_set_scan_on_random_files`,
  `the_lowest_of_several_repeating_lines_is_returned`
- digits read in base 10:
  `a_block_is_read_as_a_big_endian_number`
- upper-case digits ten too low:
  `the_same_block_in_either_case_is_a_repeat`
- length check removed:
  `a_short_block_is_refused`

## Missing abstractions

- `fold_by`, as above (#502, S2). Its number of keys is at most the row
  count,
  so it needs `keys=$n` and a named size
  ([#499](https://github.com/DominicBurkart/marigold/issues/499), E10).
- `chunks`, as above (#502, S3).
- Array fields read from CSV as hexadecimal (#499, E8) would replace
  `parse`.
- `keep_first_n(1, lowest)` reads every pair. `take(1)` (#499, E5) would
  stop at the first repeat.
