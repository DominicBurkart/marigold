# frame_check_sequence

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: program.
- Reference: [RFC 1662][rfc1662]. Section 3.1 gives the order in which the
  check octets are sent, sections 4.5.2 and 5.5 the order of the bits in an
  octet, appendix C the complement, and appendix C.3 the generator
  polynomial of the 32-bit check.
- Computes: the 32-bit frame check sequence of the bits in
  `programs/frame_check_sequence/bits.csv`, one bit per row, in the order
  they are sent.
- Output: one `u32`. Bit 0 is the check bit sent first, so the four check
  octets go out least significant first, each from its low bit.
- Canonical: n bits in, 1 value out, time O(n), space O(1).
- Analyzer, with the input bound to `n`: `$n` bits in, 1 out, time `O(n)`,
  exact `O(2n)`, space `O(1)`, exact `O(3)`. It matches the canonical line.

This member does not come from the ETSI document the rest of the collection
follows. A frame check sequence belongs to the medium access control layer.
That the 802.11 frame check sequence equals this one in polynomial, preset,
complement and bit order is believed, not verified: see the README.

## Program

```text
read_file("bits.csv", csv, struct=FrameBit)
    .ok_or_panic()
    .fold(preset, shift_in)
    .map(complement)
    .return
```

The fold's state is a 32-bit register that starts as all ones. `shift_in`
is one step of a division by the generator polynomial: it compares the
incoming bit with the register's low bit, shifts the register one place
towards the low end, and XORs the generator in when the two bits differed.
`complement` inverts the register after the last bit.

`generator()` is the polynomial of appendix C.3 with the coefficient of
x^31 in bit 0 and the coefficient of x^0 in bit 31; the x^32 term is the bit
that the shift drops. Storing it in that order is what lets the register
shift towards its low end and still divide with the first-sent bit as the
highest term, which is the order section 3.1 gives.

The register starts as all ones. That value was not found in RFC 1662's
prose; if it appears, it is in the appendix C code, which is not copied.
Agreement with the `crc32fast` crate is what the tests rely on for it.

RFC 1662 defines the check over the bits in the order they are sent, so a
file of bits is the stage's own input and the status stays "program".
Reading octets instead would need `map` then `flatten` ([#502][i502] S5).

## Instance

`bits.csv` has the column `value` and 11,968 rows: 1,496 octets drawn with
seed 1662 by `generated_octets` in `tests/frame_check_sequence.rs`, each
written from its low bit. 1,496 octets is a frame of 1,500 octets less the
four check octets; the size is this collection's choice.

`value` is an `enum Bit` with the variants `0` and `1`, so a row that holds
anything else fails in `ok_or_panic()`.

## Tests

`tests/frame_check_sequence.rs`, built with the `io` feature.

- The first oracle is polynomial long division on a vector of
  coefficients: complement the first 32, append 32 zeros, subtract the
  generator wherever a leading coefficient is 1, complement the remainder.
  The generator is the list of exponents, not a 32-bit constant, and the
  division runs from the high end where the program shifts towards the low
  end.
- The second oracle is the `crc32fast` crate on the same octets.
- `matches_long_division_and_crc32fast_on_the_instance` compares all three
  on the instance.
- `matches_crc32fast_on_random_octets` and
  `matches_long_division_on_random_bit_strings` run the program on random
  files with `run_in`; the second covers lengths that are not whole octets.
- `a_frame_followed_by_its_check_bits_leaves_the_same_value_whatever_the_frame`
  checks the property appendix C describes: passing the check over a frame
  and its own check bits gives one value for every frame. The test compares
  frames with each other and pins no published constant.
- `every_single_bit_error_changes_the_value` flips each bit of a 96-bit
  frame in turn.
- `an_empty_frame_has_the_complement_of_the_preset`,
  `a_value_that_is_not_a_bit_is_rejected`,
  `pushes_at_least_ten_thousand_bits`.
- `reads_n_bits_and_emits_one_value_in_linear_time` asserts the analyzer's
  report, which is the canonical one.

## Bench

`frame_check_sequence` in `ieee_802_11a_bench` pushes 11,968 bits per run.
Local Criterion median on 2026-12-25: 1.13 ms per run, 94 ns per bit
(`cargo bench -p ieee_802_11a --bench ieee_802_11a_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average about 16 from other jobs, so
read it as an upper bound).

## Mutants

Each mutant below was applied to the program, the tests were run with `cargo
test -p ieee_802_11a --all-features --test frame_check_sequence
--no-fail-fast`, and the program was restored. All were killed.

- `0xedb8_8320` changed to `0xedb8_8321`: killed by
  `matches_crc32fast_on_random_octets`,
  `matches_long_division_and_crc32fast_on_the_instance`,
  `matches_long_division_on_random_bit_strings`.
- `0xffff_ffff` changed to `0`: killed by
  `an_empty_frame_has_the_complement_of_the_preset`,
  `matches_crc32fast_on_random_octets`,
  `matches_long_division_and_crc32fast_on_the_instance`,
  `matches_long_division_on_random_bit_strings`.
- `register >> 1` changed to `register << 1`: killed by
  `a_frame_followed_by_its_check_bits_leaves_the_same_value_whatever_the_frame`,
  `every_single_bit_error_changes_the_value`,
  `matches_crc32fast_on_random_octets`,
  `matches_long_division_and_crc32fast_on_the_instance`,
  `matches_long_division_on_random_bit_strings`.
- `(register & 1) ^ incoming == 1` changed to `incoming == 1`: killed by
  `a_frame_followed_by_its_check_bits_leaves_the_same_value_whatever_the_frame`,
  `every_single_bit_error_changes_the_value`,
  `matches_crc32fast_on_random_octets`,
  `matches_long_division_and_crc32fast_on_the_instance`,
  `matches_long_division_on_random_bit_strings`.
- `!register` changed to `register`: killed by
  `an_empty_frame_has_the_complement_of_the_preset`,
  `matches_crc32fast_on_random_octets`,
  `matches_long_division_and_crc32fast_on_the_instance`,
  `matches_long_division_on_random_bit_strings`.
- `Bit::One => 1,` changed to `Bit::One => 0,`: killed by
  `a_frame_followed_by_its_check_bits_leaves_the_same_value_whatever_the_frame`,
  `every_single_bit_error_changes_the_value`,
  `matches_crc32fast_on_random_octets`,
  `matches_long_division_and_crc32fast_on_the_instance`,
  `matches_long_division_on_random_bit_strings`.
- `.map(complement)` removed: killed by
  `an_empty_frame_has_the_complement_of_the_preset`,
  `matches_crc32fast_on_random_octets`,
  `matches_long_division_and_crc32fast_on_the_instance`,
  `matches_long_division_on_random_bit_strings`,
  `reads_n_bits_and_emits_one_value_in_linear_time`.

[rfc1662]: https://doi.org/10.17487/RFC1662
[i502]: https://github.com/DominicBurkart/marigold/issues/502
