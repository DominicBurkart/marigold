# internet_checksum

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Source: [RFC 1071](https://doi.org/10.17487/RFC1071), "Computing the
  Internet checksum", section 1. See also
  [Internet checksum](https://en.wikipedia.org/wiki/Internet_checksum).
- Computes: the checksum of the octets in
  `programs/internet_checksum/octets.csv`. Octets are paired into 16-bit
  words, first octet high; the words are added in one's complement
  arithmetic; the checksum is the complement of that sum.
- Output: one item, the checksum as a `u16`.
- Canonical: n octets in, one value out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the fold,
  time class `O(n)`, space class `O(1)`. It matches.

## Program

```text
read_file("octets.csv", csv, struct=Octet)
    .ok_or_panic()
    .fold(empty, add_octet)
    .map(complement)
    .return
```

One item is one octet. The fold state is a `Sum`: the running total and
whether the next octet is the low half of a word. `add_octet` adds the octet
at its place in the word and brings the carry out of bit 15 back in at bit 0,
so the total is a `u16`. The addition is written with `overflowing_add`,
which returns the low 16 bits and whether a carry left them. `complement`
inverts the final total.

An odd number of octets needs no special case: the last octet was added as a
high half, which is the same as padding with a zero octet (section 1 of the
RFC, and the note on odd lengths in section 4.1).

The sum of no octets, or of zero octets only, is 0, so its checksum is
`0xffff`. A sum that reaches `0xffff` stays there.

## Instance

`octets.csv` has one column, `value`, and 15,000 rows: 15,000 random
octets. `generated_octets` in the test writes it from a fixed seed.

## Tests

`tests/internet_checksum.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- The oracle adds the words in a `u64` with no carry handling and reduces
  the total modulo 65,535 once at the end.
- `checksum_of_the_instance_is_the_complement_of_the_reduced_sum` compares
  the program with the oracle on the instance.
- `rfc_1071_section_3_example_sums_to_ddf2` runs the eight octets of the
  numerical example in RFC 1071 section 3, whose sum the RFC gives as
  `ddf2`. The octets and the sum are pinned from the RFC; the checksum is
  their complement.
- `an_odd_length_is_padded_with_a_zero_octet`,
  `no_octets_and_all_zero_octets_sum_to_zero` and
  `a_sum_of_all_ones_stays_all_ones` cover the boundaries.
- `matches_the_reduced_sum_on_random_octets` runs the program on random
  inputs of 0 to 65 octets with `run_in`, from a fixed seed.
- `data_followed_by_its_checksum_sums_to_all_ones` checks the property a
  receiver relies on: the checksum of data followed by its checksum is 0.
- `reads_n_octets_and_returns_one_checksum_in_linear_time` asserts the
  analyzer's counts and classes.

## Bench

`internet_checksum` in `rfc_series_bench` pushes 15,000 octets per run. Local
Criterion median on 2026-12-25: 1.27 ms per run, 85 ns per octet (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test internet_checksum
```

- swap octet positions: `a_sum_of_all_ones_stays_all_ones`,
  `an_odd_length_is_padded_with_a_zero_octet`,
  `checksum_of_the_instance_is_the_complement_of_the_reduced_sum`,
  `data_followed_by_its_checksum_sums_to_all_ones`,
  `matches_the_reduced_sum_on_random_octets`,
  `rfc_1071_section_3_example_sums_to_ddf2`
- carry dropped: `a_sum_of_all_ones_stays_all_ones`,
  `checksum_of_the_instance_is_the_complement_of_the_reduced_sum`,
  `matches_the_reduced_sum_on_random_octets`,
  `rfc_1071_section_3_example_sums_to_ddf2`
- no complement: `a_sum_of_all_ones_stays_all_ones`,
  `an_odd_length_is_padded_with_a_zero_octet`,
  `checksum_of_the_instance_is_the_complement_of_the_reduced_sum`,
  `data_followed_by_its_checksum_sums_to_all_ones`,
  `matches_the_reduced_sum_on_random_octets`,
  `no_octets_and_all_zero_octets_sum_to_zero`,
  `rfc_1071_section_3_example_sums_to_ddf2`
- parity never flips: `a_sum_of_all_ones_stays_all_ones`,
  `an_odd_length_is_padded_with_a_zero_octet`,
  `checksum_of_the_instance_is_the_complement_of_the_reduced_sum`,
  `data_followed_by_its_checksum_sums_to_all_ones`,
  `matches_the_reduced_sum_on_random_octets`,
  `rfc_1071_section_3_example_sums_to_ddf2`
- ok() for ok_or_panic():
  `reads_n_octets_and_returns_one_checksum_in_linear_time`

## Missing abstractions

- `chunks(2)` ([#502](https://github.com/DominicBurkart/marigold/issues/502),
  S3) would pair the octets in the stream, so the fold state would not carry
  the position.
- `read_file` reads CSV only, so each octet is a row of text. A raw byte
  input is listed in #502 under "Not proposed".
