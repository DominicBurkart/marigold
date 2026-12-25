# hex_to_base64

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S3
  (`chunks`) and S5 (`flatten`) would remove it.
- Source: [Cryptopals challenge 1](https://cryptopals.com/sets/1/challenges/1).
  The encodings are those of
  [RFC 4648](https://doi.org/10.17487/RFC4648): section 4 for base 64 and
  section 8 for base 16. See also
  [Base64](https://en.wikipedia.org/wiki/Base64).
- Computes: the base 64 text of the bytes written in hexadecimal in
  `programs/hex_to_base64/groups.csv`.
- Output: one `string_4` per group of up to three bytes: four characters
  of the base 64 alphabet, or two or three followed by `=`.
- Canonical: n bytes in, 4 * ceil(n / 3) characters out, O(n) time, O(1)
  space.
- Analyzer, with the input bound to `n`: `$n` items at every stage, time
  class `O(n)`, space class `O(1)`. The classes match. The count is of
  groups, not of bytes or characters: see "Workaround".

The generator does one job for the program: it cuts the bytes into
groups of three, one per row, with the short group last.

## Program

```text
read_file("groups.csv", csv, struct=HexGroup)
    .ok_or_panic()
    .map(encode)
    .return
```

One item is a group of one, two or three bytes, written as two, four or
six hexadecimal digits in either case. `encode` reads the digits into 24
bits, with a short group moved to the top, and takes four values of six
bits from them. Each value picks a character from the 64 of section 4. A
group of one byte gives two characters and `==`; a group of two gives
three and `=`. A six-bit value cannot leave a table of 64.

## Workaround

Base 64 turns every three bytes into four characters, so the input has to
be cut into threes and the output is four times as many characters as
groups. No stage cuts a stream into blocks and none turns one item into
several.

- The data file is already cut: each row is one group, and only the last
  row may be short. The program cannot check that a short group is last.
- The output is one item of four characters per group, where the encoding
  is a run of characters. The test joins them.

With `chunks` and `flatten` (#502, S3 and S5) the file would hold one
byte per row and the stream would be
`chunks(3, tail).map(encode).flatten()`: `tail` gives the last group
with its length, which is what `encode` needs to write `=`. A message of
a whole number of groups ends in an empty tail, which `encode` would
turn into no characters.

## Instance

`groups.csv` has one column, `hex`, and 10,923 rows: 32,768 random bytes
from a fixed seed, written by `generated_bytes`. The last row holds two
bytes.

## Tests

`tests/hex_to_base64.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle is the other direction, a decoder: it looks each character up
  in the test's own copy of the alphabet, collects bits and emits bytes.
  It rejects text whose length is not a multiple of four, more than two
  `=`, and leftover bits that are not zero.
- `a_decoder_recovers_the_instance` checks that decoding the program's
  output gives the bytes back, and that the text ends in exactly one `=`.
- `encodes_the_test_vectors_of_rfc_4648_section_10` asserts the seven
  published pairs: the base 16 text of each is the input and its base 64
  text the expected output. They are from RFC 4648, section 10.
- `the_sixty_four_values_map_to_the_alphabet_of_rfc_4648_section_4`
  encodes 48 bytes that hold the values 0 to 63 in order.
- `a_decoder_recovers_random_messages` runs the program on random
  messages of 0 to 40 bytes with `run_in`, and checks the length of the
  text and the number of `=`.
- `a_short_group_in_the_middle_is_padded_where_it_stands` pins what the
  workaround costs: the program writes `=` in the middle of the text,
  which the decoder refuses.
- `half_an_octet_is_refused`, `an_empty_group_is_refused`,
  `a_group_longer_than_its_field_is_refused` and
  `a_letter_past_f_is_refused` cover the input. A group of seven digits
  does not fit the `string_6` field, and the run stops when the row is
  read.
- `group_count_is_n_and_time_is_linear` asserts the analyzer's report.

## Bench

`hex_to_base64` in `cryptopals_bench` pushes 10,923 groups per run, which
is 32,768 bytes. Local Criterion median on 2026-12-25: 1.99 ms per run,
182 ns per group (`cargo bench -p cryptopals --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
about 8, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test hex_to_base64
```

- alphabet has - for +:
  `a_decoder_recovers_random_messages`,
  `a_decoder_recovers_the_instance`,
  `the_sixty_four_values_map_to_the_alphabet_of_rfc_4648_section_4`
- alphabet has lower case first:
  `a_decoder_recovers_random_messages`,
  `a_decoder_recovers_the_instance`,
  `a_short_group_in_the_middle_is_padded_where_it_stands`,
  `encodes_the_test_vectors_of_rfc_4648_section_10`,
  `the_sixty_four_values_map_to_the_alphabet_of_rfc_4648_section_4`
- padding character is -:
  `a_decoder_recovers_random_messages`,
  `a_decoder_recovers_the_instance`,
  `a_short_group_in_the_middle_is_padded_where_it_stands`,
  `encodes_the_test_vectors_of_rfc_4648_section_10`
- one character too few before the padding:
  `a_decoder_recovers_random_messages`,
  `a_decoder_recovers_the_instance`,
  `a_short_group_in_the_middle_is_padded_where_it_stands`,
  `encodes_the_test_vectors_of_rfc_4648_section_10`,
  `the_sixty_four_values_map_to_the_alphabet_of_rfc_4648_section_4`
- short group not moved to the top bits:
  `a_decoder_recovers_random_messages`,
  `a_decoder_recovers_the_instance`,
  `a_short_group_in_the_middle_is_padded_where_it_stands`,
  `encodes_the_test_vectors_of_rfc_4648_section_10`
- six-bit values taken low first:
  `a_decoder_recovers_random_messages`,
  `a_decoder_recovers_the_instance`,
  `a_short_group_in_the_middle_is_padded_where_it_stands`,
  `encodes_the_test_vectors_of_rfc_4648_section_10`,
  `the_sixty_four_values_map_to_the_alphabet_of_rfc_4648_section_4`
- digits read in base 10:
  `a_decoder_recovers_random_messages`,
  `a_decoder_recovers_the_instance`,
  `a_short_group_in_the_middle_is_padded_where_it_stands`,
  `encodes_the_test_vectors_of_rfc_4648_section_10`,
  `the_sixty_four_values_map_to_the_alphabet_of_rfc_4648_section_4`
- lower-case digits ten too low:
  `a_decoder_recovers_random_messages`,
  `a_decoder_recovers_the_instance`,
  `encodes_the_test_vectors_of_rfc_4648_section_10`,
  `the_sixty_four_values_map_to_the_alphabet_of_rfc_4648_section_4`
- group length not checked:
  `an_empty_group_is_refused`,
  `half_an_octet_is_refused`

## Missing abstractions

- `chunks` and `flatten`, as above (#502, S3 and S5). The analyzer would
  then count bytes in and characters out.
- A raw byte input, listed in #502 under "Not proposed". The challenge's
  input is hexadecimal text, so here it would replace only the CSV rows.
