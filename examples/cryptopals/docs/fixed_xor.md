# fixed_xor

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S7 (`zip`)
  would remove it.
- Source: [Cryptopals challenge 2](https://cryptopals.com/sets/1/challenges/2).
  No standard defines this; see
  [XOR cipher](https://en.wikipedia.org/wiki/XOR_cipher).
- Computes: the bytewise exclusive or of the two buffers in
  `programs/fixed_xor/pairs.csv`.
- Output: one `u8` per pair of bytes, in order.
- Canonical: two buffers of n bytes in, n bytes out, O(n) time, O(1)
  space.
- Analyzer, with the input bound to `n`: `$n` items at every stage, time
  class `O(n)`, space class `O(1)`. All match.

The generator does one job for the program: it lines the two buffers up,
writing the byte of each at one position on one row. The program combines
the two bytes of a row.

## Program

```text
read_file("pairs.csv", csv, struct=BytePair)
    .ok_or_panic()
    .map(xor)
    .return
```

One item is one position of the two buffers. `xor` combines its two bytes.

## Workaround

The challenge gives two buffers. No stage pairs the items of two streams
by position, so the data file is the pairing: one row holds the byte of
each buffer at one position, in columns `left` and `right`. That also
makes "equal length" a property of the file's shape, where the challenge
makes it a condition on the input. With `zip` (#502, S7) the program would
read two files and be `left.zip(right).map(xor)`.

`select_all` reads two files, but it interleaves them and gives no pairs,
and the analyzer treats it as one opaque input
([#521](https://github.com/DominicBurkart/marigold/issues/521)).

## Instance

`pairs.csv` has two columns and 16,384 rows, written by
`generated_buffers` from fixed seeds. The left buffer is generated prose
and the right is random bytes.

## Tests

`tests/fixed_xor.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle works sixteen bytes at a time: it reads each run of sixteen
  bytes as one 128-bit number and combines the two numbers.
- `combines_the_two_buffers_of_the_instance` compares the program with
  the oracle, and checks that combining the result with the right buffer
  again gives the left one back.
- `each_output_bit_is_set_when_exactly_one_input_bit_is` is worked by
  hand.
- `matches_the_word_wise_reference_on_random_buffers` runs the program on
  random buffers of 0 to 80 bytes with `run_in`.
- `a_row_with_a_byte_of_one_buffer_only_is_refused` pins what the
  workaround makes of buffers of unequal length: such a file cannot be
  read.
- `an_empty_file_gives_no_bytes` and `a_value_past_255_is_refused` cover
  the input.
- `byte_count_is_n_and_time_is_linear` asserts the analyzer's report.

## Bench

`fixed_xor` in `cryptopals_bench` pushes 16,384 pairs per run. Local
Criterion median on 2026-12-25: 2.79 ms per run, 170 ns per pair (`cargo
bench -p cryptopals --bench cryptopals_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
about 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test fixed_xor
```

- inclusive or:
  `combines_the_two_buffers_of_the_instance`,
  `each_output_bit_is_set_when_exactly_one_input_bit_is`,
  `matches_the_word_wise_reference_on_random_buffers`
- and:
  `combines_the_two_buffers_of_the_instance`,
  `each_output_bit_is_set_when_exactly_one_input_bit_is`,
  `matches_the_word_wise_reference_on_random_buffers`
- left only:
  `combines_the_two_buffers_of_the_instance`,
  `each_output_bit_is_set_when_exactly_one_input_bit_is`,
  `matches_the_word_wise_reference_on_random_buffers`
- sum:
  `combines_the_two_buffers_of_the_instance`,
  `each_output_bit_is_set_when_exactly_one_input_bit_is`,
  `matches_the_word_wise_reference_on_random_buffers`

## Missing abstractions

- `zip`, as above (#502, S7).
- `read_file` reads CSV only, so each byte is a number in text. A raw
  byte input is listed in #502 under "Not proposed".
