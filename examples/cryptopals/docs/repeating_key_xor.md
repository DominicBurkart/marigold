# repeating_key_xor

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E4, E7
  and E8 (`fold_each`, `enumerate`, array fields) would remove it.
- Source: [Cryptopals challenge 5](https://cryptopals.com/sets/1/challenges/5).
  No standard defines this; see
  [Vigenère cipher](https://en.wikipedia.org/wiki/Vigen%C3%A8re_cipher).
- Computes: the bytes of `programs/repeating_key_xor/plaintext.csv`, each
  combined by exclusive or with one byte of the key that `key()` returns.
  The byte at position p uses key byte p modulo the key length.
- Output: one `u8` per plaintext byte, in order.
- Canonical: n bytes in, n bytes out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` items at every stage, time
  class `O(n)`, space class `O(1)`. All match.

The generator does one job for the program: it numbers the bytes,
writing each byte's position beside it.

This is a classroom exercise. A short key repeated along a message is
broken by counting letters, which is what `break_repeating_key_xor` is
for. See the README.

## Program

```text
read_file("plaintext.csv", csv, struct=PlainByte)
    .ok_or_panic()
    .map(encrypt)
    .return
```

One item is one byte of the message with its position. `key_byte` picks
the key byte for a position and `encrypt` combines the two. The same
program decrypts.

## Workaround

Which key byte a message byte meets depends on where the byte is in the
message. A function sees one item and no stage numbers items, so each row
carries its own position in a column. The program trusts that column: rows
whose positions are wrong or out of order are encrypted by the positions
they claim. With `enumerate` (#499, E7) the file would hold bytes only and
the stream would number them.

The key is a constant in the program. The form that #502 gives for this,
where it lists a repeating source under "Not proposed", keeps the key in
a file: fold the key's bytes into a fixed array (#499, E8), which gives a
stream of one row, then number the message with `enumerate` (E7) and use
`fold_each` (E4) over that row to pick `key[i % len]` for each byte. See [#502](https://github.com/DominicBurkart/marigold/issues/502).

## Instance

`plaintext.csv` has two columns, `position` and `byte`, and 16,384 rows
of generated prose, written by `generated_plaintext` from a fixed seed.
The key is the five bytes of the word "heron".

## Tests

`tests/repeating_key_xor.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle has no positions and no remainder: it walks an endlessly
  repeated key beside the message.
- `encrypts_the_instance_with_the_key_repeated_along_it` compares the
  program with the oracle, and checks that running the program on its own
  output gives the message back.
- `seven_equal_bytes_show_the_key_start_again_after_five` and
  `key_byte_wraps_at_the_key_length` are worked by hand.
- `the_position_column_and_not_the_row_order_picks_the_key_byte` pins
  what the workaround costs, with positions of 300 and above four
  thousand million.
- `key_is_the_documented_one` holds the program's key to the test's copy.
- `matches_the_cycled_key_on_random_messages` runs the program on random
  messages of 0 to 80 bytes with `run_in`, and
  `key_byte_matches_a_cycled_key_of_any_length` checks `key_byte` with
  keys of 1 to 12 bytes.
- `an_empty_file_gives_no_bytes` covers the empty input.
- `byte_count_is_n_and_time_is_linear` asserts the analyzer's report.

## Bench

`repeating_key_xor` in `cryptopals_bench` pushes 16,384 bytes per run.
Local Criterion median on 2026-12-25: 2.81 ms per run, 172 ns per byte
(`cargo
bench -p cryptopals --bench cryptopals_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
about 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test repeating_key_xor
```

- key repeats one byte early:
  `encrypts_the_instance_with_the_key_repeated_along_it`,
  `key_byte_matches_a_cycled_key_of_any_length`,
  `key_byte_wraps_at_the_key_length`,
  `matches_the_cycled_key_on_random_messages`,
  `seven_equal_bytes_show_the_key_start_again_after_five`,
  `the_position_column_and_not_the_row_order_picks_the_key_byte`
- only the first key byte used:
  `encrypts_the_instance_with_the_key_repeated_along_it`,
  `key_byte_matches_a_cycled_key_of_any_length`,
  `key_byte_wraps_at_the_key_length`,
  `matches_the_cycled_key_on_random_messages`,
  `seven_equal_bytes_show_the_key_start_again_after_five`,
  `the_position_column_and_not_the_row_order_picks_the_key_byte`
- key starts one byte late:
  `encrypts_the_instance_with_the_key_repeated_along_it`,
  `key_byte_matches_a_cycled_key_of_any_length`,
  `key_byte_wraps_at_the_key_length`,
  `matches_the_cycled_key_on_random_messages`,
  `seven_equal_bytes_show_the_key_start_again_after_five`,
  `the_position_column_and_not_the_row_order_picks_the_key_byte`
- last key byte changed:
  `encrypts_the_instance_with_the_key_repeated_along_it`,
  `key_is_the_documented_one`,
  `matches_the_cycled_key_on_random_messages`,
  `seven_equal_bytes_show_the_key_start_again_after_five`,
  `the_position_column_and_not_the_row_order_picks_the_key_byte`
- plaintext byte not combined:
  `encrypts_the_instance_with_the_key_repeated_along_it`,
  `matches_the_cycled_key_on_random_messages`,
  `seven_equal_bytes_show_the_key_start_again_after_five`,
  `the_position_column_and_not_the_row_order_picks_the_key_byte`
- inclusive or:
  `encrypts_the_instance_with_the_key_repeated_along_it`,
  `matches_the_cycled_key_on_random_messages`,
  `seven_equal_bytes_show_the_key_start_again_after_five`,
  `the_position_column_and_not_the_row_order_picks_the_key_byte`

## Missing abstractions

- `enumerate`, as above (#499, E7). It also needs the answer to open
  question 5 of #499: that one consumer of `read_file` sees rows in file
  order.
- `fold_each` over a key folded into an array, as above (#499, E4 and
  E8).
- A raw byte input, listed in #502 under "Not proposed".
