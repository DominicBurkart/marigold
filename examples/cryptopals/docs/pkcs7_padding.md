# pkcs7_padding

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The program returns the last block of the padded
  message and nothing before it.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S3
  (`chunks(16, tail=filler)`) would let it return every block.
- Source: [Cryptopals challenge 9](https://cryptopals.com/sets/2/challenges/9).
  The rule is in section 6.3 of
  [RFC 5652](https://doi.org/10.17487/RFC5652). See also
  [Padding](https://en.wikipedia.org/wiki/Padding_(cryptography)).
- Computes: the last 16-byte block of the message in
  `programs/pkcs7_padding/message.csv` after padding. A message that
  leaves r bytes in its last block gets 16 - r bytes, each of value
  16 - r, so the block is those r bytes and the padding. A message that
  fills its last block, or is empty, gets a further block of sixteen
  bytes of value 16, and that block is the result.
- Output: one `[u8; 16]`.
- Canonical: n bytes in, floor(n / 16) + 1 blocks out, O(n) time, O(1)
  space.
- Analyzer, with the input bound to `n`: `$n` bytes into the `fold`, one
  item after it; time class `O(n)`, space class `O(1)`. The classes
  match. The output count does not: the canonical floor(n / 16) + 1
  blocks are one here.

The generator does nothing for the program beyond writing the message one
byte per row. It does not cut blocks, mark the end or write an empty row.

## Program

```text
read_file("message.csv", csv, struct=MessageByte)
    .ok_or_panic()
    .fold(empty, take)
    .map(last_block)
    .return
```

One item is one byte of the message. The fold state, `Tail`, is the
unfinished block: up to 15 bytes held in a `u128`, and how many. `take`
adds a byte, and when that byte is the sixteenth it starts again from
nothing, because a finished block needs no padding. At the end of the
file the state is the r bytes that did not fill a block, with r from 0 to
15, and `last_block` writes them followed by 16 - r bytes of value
16 - r. With r = 0 that is the block of sixteens.

## What is missing

The padded message is the input's whole blocks, unchanged, and then the
block this program returns. The program does not return the whole blocks.
A stream returns a fold's state once, at the end, so a `fold` cannot emit
a block every sixteen bytes and one more after the last byte. A `map`
emits one item for each it reads and cannot emit the extra block. So the
bytes of every finished block are dropped by `take`, and a reader who
wants the padded message joins the input's whole blocks to the returned
block, as the test's `padded` does.

`chunks(16, tail=filler)` (#502, S3) emits `([T; 16], len)` items, exactly
floor(n / 16) + 1 of them, the last with `len` below 16 and possibly 0.
With it the stream would be `chunks(16, tail=filler).map(pad)`: every block
would come out, and the analyzer would report the canonical count.

## Instance

`message.csv` has one column, `byte`, in decimal, and 16,011 rows: 1,000
whole blocks and 11 further bytes of generated prose, written by
`generated_message` from a fixed seed.

## Tests

`tests/pkcs7_padding.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle pads the message in one piece: it extends the whole byte
  vector by the count. A second function removes the padding again.
- `returns_the_last_block_of_the_padded_instance` compares the program
  with the last 16 bytes of the oracle's output on the instance: 11 bytes
  of the message and five of value 5.
- `nine_octets_get_seven_octets_of_value_seven`,
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value` and
  `octets_of_any_value_are_kept_in_order` are worked by hand from the
  rule. The second covers every tail length after zero, one and two whole
  blocks.
- `the_program_adds_a_block_of_sixteens_to_a_whole_number_of_blocks`
  gives the program files of exactly 16 and 32 rows, with no empty row,
  and `the_program_pads_an_empty_file_to_one_block_of_sixteens` a file
  with no rows. In both the block of sixteens comes from the program.
- `the_unpadding_check_refuses_malformed_padding` tests the second oracle
  function on a pad byte of 0, one above 16, pad bytes that differ, a
  length that is not a whole number of blocks and an empty input.
- `matches_padding_the_message_in_one_piece` is a proptest on random
  messages of 0 to 70 bytes with `run_in`. It joins the whole blocks of
  the input to the returned block, compares that with the oracle and
  removes the padding again.
- `a_row_that_is_not_a_number_is_refused` and
  `a_value_past_255_is_refused` cover the input.
- `one_block_comes_out_of_n_octets_where_padding_emits_them_all_gap_issue_502`
  pins the analyzer's report, with the output count that is the gap.

## Bench

`pkcs7_padding` in `cryptopals_bench` pushes 16,011 bytes per run.
Local Criterion median on 2026-12-25: 1.54 ms per run, 96 ns per byte
(`cargo bench -p cryptopals --bench cryptopals_bench --features tokio,io`,
AMD Ryzen AI 7 350). The machine was running other jobs at a load average of
about 14, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test pkcs7_padding
```

- a full block is kept, not started again:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `the_program_adds_a_block_of_sixteens_to_a_whole_number_of_blocks`
- block size 8 in the fold:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `nine_octets_get_seven_octets_of_value_seven`,
  `returns_the_last_block_of_the_padded_instance`
- padding value is the tail length:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `nine_octets_get_seven_octets_of_value_seven`,
  `octets_of_any_value_are_kept_in_order`,
  `returns_the_last_block_of_the_padded_instance`,
  `the_program_adds_a_block_of_sixteens_to_a_whole_number_of_blocks`,
  `the_program_pads_an_empty_file_to_one_block_of_sixteens`
- padding value one too low:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `nine_octets_get_seven_octets_of_value_seven`,
  `octets_of_any_value_are_kept_in_order`,
  `returns_the_last_block_of_the_padded_instance`,
  `the_program_adds_a_block_of_sixteens_to_a_whole_number_of_blocks`,
  `the_program_pads_an_empty_file_to_one_block_of_sixteens`
- padding with zeros:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `nine_octets_get_seven_octets_of_value_seven`,
  `octets_of_any_value_are_kept_in_order`,
  `returns_the_last_block_of_the_padded_instance`,
  `the_program_adds_a_block_of_sixteens_to_a_whole_number_of_blocks`,
  `the_program_pads_an_empty_file_to_one_block_of_sixteens`
- tail bytes in reverse order:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `nine_octets_get_seven_octets_of_value_seven`,
  `octets_of_any_value_are_kept_in_order`,
  `returns_the_last_block_of_the_padded_instance`
- tail bytes taken from the wrong end:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `nine_octets_get_seven_octets_of_value_seven`,
  `octets_of_any_value_are_kept_in_order`,
  `returns_the_last_block_of_the_padded_instance`
- new byte overwrites the last:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `nine_octets_get_seven_octets_of_value_seven`,
  `octets_of_any_value_are_kept_in_order`,
  `returns_the_last_block_of_the_padded_instance`
- length not counted:
  `every_tail_length_gets_sixteen_minus_length_octets_of_that_value`,
  `matches_padding_the_message_in_one_piece`,
  `nine_octets_get_seven_octets_of_value_seven`,
  `octets_of_any_value_are_kept_in_order`,
  `returns_the_last_block_of_the_padded_instance`

## Missing abstractions

- `chunks(16, tail=filler)`, as above (#502, S3).
- `chain` (#502, S6) could append the padding as a second stream, but the
  padding depends on the length of the first, which no stage carries from
  one stream to another.
- `read_file` reads CSV only, so each byte is a number in text. A raw
  byte input is listed in #502 under "Not proposed".
