# convolutional_encoder

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. `scan`, [#502][i502] S1, with `flatten`,
  [#502][i502] S5, removes it.
- Reference: [ETSI TS 101 475][etsi], clause 5.3.1.1 and figure 4.
- The stage emits two coded bits, X then Y, for each data bit. Each is the
  parity of the data bit and some of the six bits before it. The code has
  rate 1/2 and 64 states, and its generators are 133 and 171 in octal.
- The nearest program that runs computes less: the six remembered bits and
  the coded pair after the last row of
  `programs/convolutional_encoder/bits.csv`. It does not emit the coded
  stream.
- Output: one `Encoder`. `register` holds the last six bits, the newest in
  bit 5. `x` and `y` are the last coded pair; for an empty file both are a
  placeholder `0`.
- Canonical, for the stage: n bits in, 2n bits out, time O(n), space O(1).
- Analyzer, with the input bound to `n`: `$n` bits in, 1 out, time `O(n)`,
  exact `O(2n)`, space `O(1)`, exact `O(2)`. The count out is 1 where the
  stage's is 2n.

## The gap

The encoder carries six bits of state from each data bit to the next and
emits for each data bit. A `fold` has the state and emits once, at the
end.

With `scan` ([#502][i502] S1) the two functions of the nearest program
below, `zero_state` and `shift_and_encode`, emit one state per data bit,
and with `flatten` ([#502][i502] S5) each pair becomes two
items, X first, which is the serial order clause 5.3.1.1 gives:

```text
read_file("bits.csv", csv, struct=ScrambledBit)
    .ok_or_panic()
    .scan(zero_state, shift_and_encode)
    .map(pair)
    .flatten()
    .return
```

`pair` would return `[Bit; 2]`.

The encoder has no feedback, so carried state is not the only way to write it.
Each coded pair depends on a window of seven bits, so `windows(7)`
([#502][i502] S4), a `map` from a window to its two parities, and `flatten`
(S5) give the same stage. The first six pairs need six zeros before the data:
six more rows in the file, or `chain` (S6).

One form that would emit n pairs today was rejected: a data file whose
rows each hold a bit together with the six bits before it, and a `map`
that takes two parities. The file's generator would then do the shifting,
and the program would hold none of the encoder's state.

Clause 5.3.1.1 also appends six zero bits to the data before encoding.
Here they are the last six rows of the file, so the tail is part of the
program's input and S6 is not needed to remove the gap. Appending the
tail in the stream would need `chain` ([#502][i502] S6).

## Nearest program

```text
read_file("bits.csv", csv, struct=ScrambledBit)
    .ok_or_panic()
    .fold(zero_state, shift_and_encode)
    .return
```

`shift_and_encode` is one clock of figure 4. It puts the incoming bit above
the six remembered bits to make a seven-bit window, newest bit highest.
`x` is the parity of the window under the mask `generator_x()` and `y` the
parity under `generator_y()`. The new register is the window without its
oldest bit.

With the newest bit highest, the octal digits of each generator read from
the left are the taps from the incoming bit to the oldest remembered bit.
So X taps the incoming bit and the bits 2, 3, 5 and 6 steps back, and Y the
incoming bit and the bits 1, 2, 3 and 6 steps back.

That direction rests on one drawing. Clause 5.3.1.1 gives the two octal
numbers and does not say which end is the incoming bit. Figure 4 draws the
taps, and they spell 133 and 171 only with the incoming bit as the leading
digit. The figure was read that way twice, by the author and by a reviewer,
from separate renders of the ETSI PDF. The oracle uses the
same reading, so no test would notice if the taps ran in the opposite
direction. No issue tracks this; a coded stream from an independent
implementation would settle it.

The free distance of the program's code is 10:
`the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten` searches
the 64 states. The 10 is what the search finds and the test pins; it is not
taken from a standard. It is evidence for the two tap sets and none for the
direction: both generators reversed, 155 and 117 octal, are the same code run
backwards and also give 10.

## Instance

`bits.csv` has the column `value` and 12,096 rows: 12,090 random bits
drawn with seed 53 by `generated_bits` in
`tests/convolutional_encoder.rs`, then six zeros. 12,096 is 84 symbols of
144 data bits, the 16QAM mode of code rate 3/4 in clause 5.1, table 1.

`value` is an `enum Bit` with the variants `0` and `1`, so a row that holds
anything else fails in `ok_or_panic()`.

## Tests

`tests/convolutional_encoder.rs`, built with the `io` feature.

- The oracle has no register. It multiplies the data, as a polynomial over
  GF(2), by each generator, written as a list of delays: for every data
  bit that is 1 it flips the output coefficient at each delay.
- A test recovers the whole coded stream from the program by running it on
  every prefix of an input and taking `x` and `y` each time.
- `ends_the_instance_with_the_last_pair_the_multiplication_gives` compares
  the final pair on the instance.
- `a_tail_of_six_zeros_clears_the_register` checks the purpose clause
  5.3.1.1 gives for the tail: the register is zero after
  the instance, is not zero before its tail, and for nine ones is not zero
  after five zeros and is zero after six.
- `encodes_prefixes_of_the_instance_as_the_multiplication_does` runs the
  program on 48 prefixes of the instance, at lengths drawn with seed 54,
  and also compares the register with the last six bits of the prefix.
- `encodes_every_prefix_of_random_files_as_the_multiplication_does` runs
  it on every prefix of random files of 1 to 64 bits.
- `a_single_one_reads_out_both_generators_from_their_leading_digit` feeds
  a one and seven zeros: X and Y spell the binary digits of 133 and 171
  octal from the left.
- `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check` checks
  that X times the Y generator equals Y times the X generator, which holds
  for every codeword of a code with these two generators.
- `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`
  calls `shift_and_encode` on each of the 64 states and finds the lightest
  path from the zero state back to it. It uses no oracle.
- `an_empty_file_leaves_the_zero_state`,
  `a_value_that_is_not_a_bit_is_rejected`.
- `returns_one_final_state_where_2n_coded_bits_are_wanted_gap_issue_502`
  pins what the analyzer reports.

## Bench

`convolutional_encoder` in `ieee_802_11a_bench` pushes 12,096 bits per
run. Local Criterion median on 2026-12-25: 1.19 ms per run, 98 ns per bit
(`cargo bench -p ieee_802_11a --bench ieee_802_11a_bench --features
tokio,io`, AMD Ryzen AI 7 350, load average about 16 from other jobs, so
read it as an upper bound).

## Mutants

Each mutant below was applied to the program, the tests were run with `cargo
test -p ieee_802_11a --all-features --test convolutional_encoder
--no-fail-fast`, and the program was restored. All were killed.

- `0o133` changed to `0o155`: killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`,
  `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check`.
- `0o171` changed to `0o117`: killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`,
  `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check`.
- `0o133` changed to `0o131`: killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`,
  `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check`.
- `0o171` changed to `0o175`: killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`,
  `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check`.
- `x` and `y` swapped: `x` from `generator_y()` and `y` from `generator_x()`:
  killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check`.
- `incoming << 6` changed to `incoming << 5`: killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `a_tail_of_six_zeros_clears_the_register`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `ends_the_instance_with_the_last_pair_the_multiplication_gives`,
  `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`,
  `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check`.
- `register: window >> 1` changed to `register: window & 0x3f`: killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `a_tail_of_six_zeros_clears_the_register`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `ends_the_instance_with_the_last_pair_the_multiplication_gives`,
  `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`,
  `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check`.
- `& 1 == 0` changed to `& 1 == 1`: killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `ends_the_instance_with_the_last_pair_the_multiplication_gives`,
  `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`,
  `the_two_outputs_of_a_terminated_file_satisfy_the_parity_check`.
- `Bit::One => 1,` changed to `Bit::One => 0,`: killed by
  `a_single_one_reads_out_both_generators_from_their_leading_digit`,
  `a_tail_of_six_zeros_clears_the_register`,
  `encodes_every_prefix_of_random_files_as_the_multiplication_does`,
  `encodes_prefixes_of_the_instance_as_the_multiplication_does`,
  `ends_the_instance_with_the_last_pair_the_multiplication_gives`,
  `the_lightest_path_that_leaves_the_zero_state_and_returns_weighs_ten`.

[etsi]: https://www.etsi.org/deliver/etsi_ts/101400_101499/101475/01.03.01_60/ts_101475v010301p.pdf
[i502]: https://github.com/DominicBurkart/marigold/issues/502
