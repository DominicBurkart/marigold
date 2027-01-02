# data_scrambler

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. `scan`, [#502][i502] S1, removes it.
- Reference: [ETSI TS 101 475][etsi], clause 5.2 and figure 2.
- The stage XORs each data bit with the output of a seven-cell feedback
  shift register and emits the result, one scrambled bit per data bit.
- The nearest program that runs computes less: the register and the
  scrambled bit after the last row of
  `programs/data_scrambler/bits.csv`. It does not emit the scrambled
  stream.
- Output: one `Scrambler`. `register` holds the seven cells, cell 7 in bit
  6 and cell 1 in bit 0. `scrambled` is the last scrambled bit; for an
  empty file it is a placeholder `0`.
- Canonical, for the stage: n bits in, n bits out, time O(n), space O(1).
- Analyzer, with the input bound to `n`: `$n` bits in, 1 out, time `O(n)`,
  exact `O(2n)`, space `O(1)`, exact `O(2)`. The count out is 1 where the
  stage's is n.

## The gap

The scrambler carries state from each bit to the next and emits for each
bit. Today a stage either emits per item and has no state (`map`,
`filter`, `filter_map`) or has state and emits once, at the end (`fold`).

With `scan` ([#502][i502] S1), which emits the state after every step, the
two functions of the nearest program below, `seeded` and `shift_and_xor`,
give the stage itself:

```text
read_file("bits.csv", csv, struct=DataBit)
    .ok_or_panic()
    .scan(seeded, shift_and_xor)
    .map(scrambled)
    .return
```

Two forms that would emit n bits today were rejected, because each hides
the register:

- A position column and a function that steps a register up to 126 times
  to find the sequence bit at that position. The loop sits in a function,
  where the analyzer cannot see it ([#416][i416]), and each bit costs up
  to 126 register steps where the stage needs one.
- A 127-bit constant holding one period of the sequence, indexed by a
  position column. The register is then a table, and the table depends on
  the initial state.

## Nearest program

```text
read_file("bits.csv", csv, struct=DataBit)
    .ok_or_panic()
    .fold(seeded, shift_and_xor)
    .return
```

`shift_and_xor` is one clock of the register in figure 2. The feedback bit
is the XOR of cells 7 and 4, the two taps of the generator x^7 + x^4 + 1
that clause 5.2 names. The scrambled bit is the data bit XOR the feedback
bit. Every cell moves up one place and the feedback bit enters cell 1.
Descrambling is the same operation.

`seeded` starts the fold with the register at `seed()`, `111 1001` written
from cell 7 to cell 1. It is this collection's choice. It has the form clause
5.2 prescribes, three ones followed by a four-bit frame counter, here 9, but
the program does not derive it from a counter. It is not the initial state of
the example in clause 5.2. A register of all zeros would never leave that
state; the program does not check for it, because the seed is in the program
text.

Which cell is which in figure 2, and which end of the initial state is
written first, were checked once, outside the tests, against the worked
example in clause 5.2. That example is not reproduced here and no test
uses it. The oracle shares this
reading, so no test would notice if it were wrong.

## Instance

`bits.csv` has the column `value` and 12,096 rows of random bits drawn with
seed 52 by `generated_bits` in `tests/data_scrambler.rs`. 12,096 is 84
symbols of 144 data bits, the 16QAM mode of code rate 3/4 in clause 5.1,
table 1.

`value` is an `enum Bit` with the variants `0` and `1`, so a row that holds
anything else fails in `ok_or_panic()`.

## Tests

`tests/data_scrambler.rs`, built with the `io` feature.

- The oracle is the register's recurrence in another layout, so it is a weaker
  second method than the other pages' oracles: it would not notice a
  misreading of the taps or of the digit order that the program shares. It
  writes the seven digits of the initial state into a vector and extends it,
  each term being the XOR of the terms seven and four places back. The
  scrambling sequence is everything after the seven digits, and the register
  after k steps is read from seven consecutive terms. It has its own copy of
  the taps and digits, and the two period tests below do not use it.
- A test recovers the whole scrambled stream from the program by running
  it on every prefix of an input and taking `scrambled` each time.
- `ends_the_instance_in_the_state_the_recurrence_gives` compares the final
  state on the instance.
- `scrambles_prefixes_of_the_instance_as_the_recurrence_does` runs the
  program on 48 prefixes of the instance, at lengths drawn with seed 53.
- `scrambles_every_prefix_of_random_files_as_the_recurrence_does` runs it
  on every prefix of random files of 1 to 160 bits.
- `the_sequence_repeats_after_127_bits_and_not_sooner` scrambles 254 zeros:
  the two halves are equal, no shorter shift maps the first half onto
  itself, each period has 64 ones, and the register is back at the seed
  after 127 bits.
- `every_non_zero_register_returns_to_itself_after_127_steps_and_not_sooner`
  steps `shift_and_xor` 127 times on zero data bits from each of the 127
  non-zero registers. Each comes back to its start at step 127 and at no step
  before, which holds only for a generator of full period. The test also
  checks that the zero register stays zero.
- `scrambling_twice_restores_the_bits` scrambles 300 random bits and
  scrambles the result.
- `an_empty_file_leaves_the_seed_in_the_register` also checks the
  placeholder bit. `a_value_that_is_not_a_bit_is_rejected`.
- `returns_one_final_state_where_n_scrambled_bits_are_wanted_gap_issue_502`
  pins what the analyzer reports.

## Bench

`data_scrambler` in `ieee_802_11a_bench` pushes 12,096 bits per run. Local
Criterion median on 2026-12-25: 1.19 ms per run, 98 ns per bit (`cargo
bench -p ieee_802_11a --bench ieee_802_11a_bench --features tokio,io`, AMD
Ryzen AI 7 350, load average about 16 from other jobs, so read it as an
upper bound).

## Mutants

Each mutant below was applied to the program, the tests were run with `cargo
test -p ieee_802_11a --all-features --test data_scrambler --no-fail-fast`, and
the program was restored. All were killed.

- `0b111_1001` changed to `0b111_1011`: killed by
  `an_empty_file_leaves_the_seed_in_the_register`,
  `ends_the_instance_in_the_state_the_recurrence_gives`,
  `scrambles_every_prefix_of_random_files_as_the_recurrence_does`,
  `scrambles_prefixes_of_the_instance_as_the_recurrence_does`,
  `the_sequence_repeats_after_127_bits_and_not_sooner`.
- the placeholder `scrambled: Bit::Zero` in `seeded` changed to `Bit::One`:
  killed by
  `an_empty_file_leaves_the_seed_in_the_register`.
- `state.register >> 3` changed to `state.register >> 2`: killed by
  `ends_the_instance_in_the_state_the_recurrence_gives`,
  `scrambles_every_prefix_of_random_files_as_the_recurrence_does`,
  `scrambles_prefixes_of_the_instance_as_the_recurrence_does`.
- `state.register >> 6` changed to `state.register >> 5`: killed by
  `ends_the_instance_in_the_state_the_recurrence_gives`,
  `every_non_zero_register_returns_to_itself_after_127_steps_and_not_sooner`,
  `scrambles_every_prefix_of_random_files_as_the_recurrence_does`,
  `scrambles_prefixes_of_the_instance_as_the_recurrence_does`,
  `the_sequence_repeats_after_127_bits_and_not_sooner`.
- `(state.register << 1) | feedback` changed to `(state.register << 1)`:
  killed by
  `ends_the_instance_in_the_state_the_recurrence_gives`,
  `every_non_zero_register_returns_to_itself_after_127_steps_and_not_sooner`,
  `scrambles_every_prefix_of_random_files_as_the_recurrence_does`,
  `scrambles_prefixes_of_the_instance_as_the_recurrence_does`,
  `the_sequence_repeats_after_127_bits_and_not_sooner`.
- `& 0x7f` changed to ``: killed by
  `ends_the_instance_in_the_state_the_recurrence_gives`,
  `every_non_zero_register_returns_to_itself_after_127_steps_and_not_sooner`,
  `scrambles_every_prefix_of_random_files_as_the_recurrence_does`,
  `scrambles_prefixes_of_the_instance_as_the_recurrence_does`.
- the two results of the `match` in `shift_and_xor` swapped, so the scrambled
  bit is inverted: killed by
  `ends_the_instance_in_the_state_the_recurrence_gives`,
  `scrambles_every_prefix_of_random_files_as_the_recurrence_does`,
  `scrambles_prefixes_of_the_instance_as_the_recurrence_does`,
  `the_sequence_repeats_after_127_bits_and_not_sooner`.
- `(Bit::Zero, 0) | (Bit::One, 1) => Bit::Zero,` changed to `(Bit::Zero, 0) |
  (Bit::One, 0) => Bit::Zero,`: killed by
  `scrambles_every_prefix_of_random_files_as_the_recurrence_does`,
  `scrambles_prefixes_of_the_instance_as_the_recurrence_does`,
  `scrambling_twice_restores_the_bits`.
- `(Bit::Zero, 0) | (Bit::One, 1) => Bit::Zero,` changed to `(Bit::Zero, 0) |
  (Bit::Zero, 1) => Bit::Zero,`: killed by
  `ends_the_instance_in_the_state_the_recurrence_gives`,
  `scrambles_every_prefix_of_random_files_as_the_recurrence_does`,
  `scrambles_prefixes_of_the_instance_as_the_recurrence_does`,
  `scrambling_twice_restores_the_bits`,
  `the_sequence_repeats_after_127_bits_and_not_sooner`.

[etsi]: https://www.etsi.org/deliver/etsi_ts/101400_101499/101475/01.03.01_60/ts_101475v010301p.pdf
[i416]: https://github.com/DominicBurkart/marigold/issues/416
[i502]: https://github.com/DominicBurkart/marigold/issues/502
