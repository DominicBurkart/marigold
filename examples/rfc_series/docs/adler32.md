# adler32

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Source: [RFC 1950](https://doi.org/10.17487/RFC1950), "ZLIB compressed
  data format specification version 3.3", section 2.2 (the ADLER32 field)
  and section 8.2. See also
  [Adler-32](https://en.wikipedia.org/wiki/Adler-32).
- Computes: the Adler-32 checksum of the octets in
  `programs/adler32/octets.csv`.
- Output: one item, the checksum as a `u32`.
- Canonical: n octets in, one value out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the fold,
  time class `O(n)`, space class `O(1)`. It matches.

## Program

```text
read_file("octets.csv", csv, struct=Octet)
    .ok_or_panic()
    .fold(initial, add_octet)
    .map(pack)
    .return
```

One item is one octet. The fold state holds two sums. The first,
`octet_sum`, starts at 1 and adds every octet. The second, `sum_of_sums`,
starts at 0 and adds the first sum after each octet. Both are reduced modulo 65,521, the largest prime below
65,536. `pack` puts the second sum in the high 16 bits and the first in the low
16.

`add_octet` reduces after every octet. Implementations usually delay the
reduction over a block of octets; that is an optimisation of the loop, and
here the stream is the loop.

## Instance

`octets.csv` has one column, `value`, and 15,000 rows, written by
`generated_octets` from a fixed seed. One octet in four is 255, so that the
first sum passes the modulus many times.

## Tests

`tests/adler32.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- The first oracle is a closed form: the first sum is 1 plus the sum of the
  octets, and the second is n plus the sum of each octet times the number of
  octets from it to the end. Each is computed in a `u64` and reduced once.
- The second oracle is the `adler2` crate, a dev-dependency under
  `0BSD OR MIT OR Apache-2.0`. It is the one oracle of this collection that
  is not in the test file (rule 8 of the README): RFC 1950 prints no test
  value, so an implementation written by someone else is the only check on
  a misreading that the program and the closed form share.
- `checksum_of_the_instance_matches_the_closed_form_and_the_adler2_crate`
  compares the program with both on the instance.
- `instance_makes_both_sums_pass_the_modulus` checks that the instance is
  long enough for the modulus to matter to each sum.
- `modulus_is_the_documented_one` holds the program's modulus to the test
  file's own copy.
- `checksum_of_no_octets_is_one`, `second_sum_is_in_the_high_half` and
  `first_sum_is_reduced_before_it_enters_the_second` cover the start value,
  the packing and the modulus.
- `matches_the_closed_form_on_random_octets` runs the program on random
  inputs of 0 to 600 octets with `run_in`, from a fixed seed, against both
  oracles.
- `reads_n_octets_and_returns_one_checksum_in_linear_time` asserts the
  analyzer's counts and classes.

RFC 1950 prints no test value for the checksum, and none is pinned.

## Bench

`adler32` in `rfc_series_bench` pushes 15,000 octets per run. Local
Criterion median on 2026-12-25: 1.34 ms per run, 90 ns per octet (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test adler32
```

- first sum starts at 0: `checksum_of_no_octets_is_one`,
  `checksum_of_the_instance_matches_the_closed_form_and_the_adler2_crate`,
  `first_sum_is_reduced_before_it_enters_the_second`,
  `matches_the_closed_form_on_random_octets`, `second_sum_is_in_the_high_half`
- modulus 65536:
  `checksum_of_the_instance_matches_the_closed_form_and_the_adler2_crate`,
  `first_sum_is_reduced_before_it_enters_the_second`,
  `matches_the_closed_form_on_random_octets`, `modulus_is_the_documented_one`
- second sum adds the old first sum:
  `checksum_of_the_instance_matches_the_closed_form_and_the_adler2_crate`,
  `first_sum_is_reduced_before_it_enters_the_second`,
  `matches_the_closed_form_on_random_octets`, `second_sum_is_in_the_high_half`
- halves swapped: `checksum_of_no_octets_is_one`,
  `checksum_of_the_instance_matches_the_closed_form_and_the_adler2_crate`,
  `first_sum_is_reduced_before_it_enters_the_second`,
  `matches_the_closed_form_on_random_octets`, `second_sum_is_in_the_high_half`
- first sum not reduced:
  `checksum_of_the_instance_matches_the_closed_form_and_the_adler2_crate`,
  `first_sum_is_reduced_before_it_enters_the_second`,
  `matches_the_closed_form_on_random_octets`

## Missing abstractions

- `read_file` reads CSV only, so each octet is a row of text. A raw byte
  input is listed in
  [#502](https://github.com/DominicBurkart/marigold/issues/502) under "Not
  proposed".
