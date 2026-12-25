# cbc_mode

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. This program is the decryption half of the member.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S4
  (`windows`) and S3 (`chunks`) would remove the workaround. The
  encryption half is a second program, `cbc_mode_encryption`, a gap
  report.
- Source: [Cryptopals challenge 10](https://cryptopals.com/sets/2/challenges/10).
  The mode is section 6.2 of
  [NIST SP 800-38A](https://doi.org/10.6028/NIST.SP.800-38A) (2001). The
  cipher is written from
  [FIPS 197](https://doi.org/10.6028/NIST.FIPS.197-upd1), sections 5.3,
  5.2, 5.1.1 and 4.2. See also
  [Block cipher mode of operation](https://en.wikipedia.org/wiki/Block_cipher_mode_of_operation).
- Computes: the plaintext of the AES-128 ciphertext in
  `programs/cbc_mode/ciphertext.csv`, which was encrypted in cipher block
  chaining mode under the key that `key()` returns.
- Output: one `[u8; 16]` per ciphertext block, in order.
- Canonical: n blocks in, n blocks out, O(n) time, O(1) space. A decryptor
  holds one earlier block.
- Analyzer, with the input bound to `n`: `$n` items at every stage, time
  class `O(n)`, space class `O(1)`. All match, but see "Workaround": the
  one block of state is in the data file.

The generator does two jobs for the program: it cuts the ciphertext into
16-byte blocks, and it writes on every row the block before it, the
initialization vector on the first. The program decrypts a row from
those two values.

This is a classroom exercise. The cipher is not constant-time, and CBC
without authentication lets anyone who can change the ciphertext change
the plaintext. It must not be used to protect anything. See the README.

## Program

```text
read_file("ciphertext.csv", csv, struct=ChainedBlock)
    .ok_or_panic()
    .map(decrypt_and_unchain)
    .return
```

A plaintext block is the inverse cipher of its ciphertext block, combined
by exclusive or with the ciphertext block before it. The first block is
combined with the initialization vector. `decrypt_and_unchain` does that
for one row. The inverse cipher is the one in `aes_in_ecb_mode`, copied,
because a program cannot import functions.

## Workaround

Decryption needs each block together with the one before it. No stage
gives a function two neighbouring items, so every row of the data file
carries both: `previous` and `block`. The first row's `previous` is the
initialization vector. The file therefore holds every ciphertext block
twice, and the program cannot tell whether a row's `previous` really is
the row above. With `windows(2)` (#502, S4) the file would hold the
initialization vector and then the ciphertext, one block per row, and the
stream would be `windows(2).map(decrypt_and_unchain)`.

## Encryption

Encryption is a recurrence over the program's own output, which a data
file cannot supply. It is the program `cbc_mode_encryption`; see
`docs/cbc_mode_encryption.md`.

## Instance

`ciphertext.csv` has two columns, `previous` and `block`, and 10,000 rows.
The generator builds 160,000 bytes of prose and an initialization vector
from fixed seeds, and the test's own AES encrypts the prose in CBC mode
under the program's key. The key is the example key of SP 800-38A Appendix
F, a public test value.

## Tests

`tests/cbc_mode.rs`. The tests under `aes_functions` come from the macro
`aes_function_tests` in `tests/common/mod.rs` and are described in
`docs/aes_in_ecb_mode.md`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle is the other direction: `common::Cipher::cbc_encrypt`, a loop
  over the test's own cipher.
  `the_test_cipher_reproduces_sp_800_38a_appendix_f_2_1` holds it to the
  published encryption.
- `decrypts_the_instance_to_the_generated_plaintext` checks that the
  program returns the generated prose.
- `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2` asserts the
  published decryption. The values are republished courtesy of the
  National Institute of Standards and Technology.
- `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`
  and `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`
  work the chaining rule by hand from the published blocks.
- `decrypts_random_chains` runs the program on random chains of 0 to 12
  blocks with `run_in`.
- `a_previous_block_that_is_not_the_row_above_is_used_as_written` pins
  what the workaround costs: a row whose `previous` is wrong decrypts to
  the wrong block and nothing reports it.
- `a_short_block_is_refused`, `a_short_previous_block_is_refused` and
  `an_empty_file_decrypts_to_nothing` cover the input.
- `block_count_is_n_and_the_work_per_block_is_not_counted_gap_issue_416`
  asserts the analyzer's report.

## Bench

`cbc_mode` in `cryptopals_bench` pushes 10,000 blocks per run. Local
Criterion median on 2026-12-25: 6.90 ms per run, 690 ns per block (`cargo
bench -p cryptopals --bench cryptopals_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
about 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test cbc_mode
```

- InvShiftRows shifts left:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `inverse_shift_rows_moves_row_r_right_by_r_columns`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- InvMixColumns uses 0x0f for 0x0e:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `inverse_mix_columns_undoes_round_1_of_fips_197_appendix_b`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- InvMixColumns swaps 0x0b and 0x0d:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `inverse_mix_columns_undoes_round_1_of_fips_197_appendix_b`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- nine rounds:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- last round key not added:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- first round key is round 9:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- reduction polynomial 0x1d:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `expands_the_key_of_fips_197_appendix_a_1`,
  `inverse_mix_columns_undoes_round_1_of_fips_197_appendix_b`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `multiplication_is_the_field_product_of_fips_197_section_4_2`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- round constant not doubled:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `expands_the_key_of_fips_197_appendix_a_1`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- RotWord left out:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `expands_the_key_of_fips_197_appendix_a_1`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- round constant added to every row:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `expands_the_key_of_fips_197_appendix_a_1`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- one S-box entry changed:
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `substitution_tables_follow_the_definition_in_fips_197_section_5_1_1`
- one inverse S-box entry changed:
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `substitution_tables_follow_the_definition_in_fips_197_section_5_1_1`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- key byte changed:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `key_is_the_sp_800_38a_example_key`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- hex digits read low nibble first:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `hexadecimal_digits_are_read_in_either_case`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- upper-case digits ten too low:
  `hexadecimal_digits_are_read_in_either_case`
- length check removed:
  `a_short_block_is_refused`,
  `a_short_previous_block_is_refused`
- previous block not combined:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_short_previous_block_is_refused`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- previous block combined before the inverse cipher:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- the two columns exchanged:
  `a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit`,
  `a_previous_block_that_is_not_the_row_above_is_used_as_written`,
  `a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2`,
  `decrypts_random_chains`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2`,
  `decrypts_the_instance_to_the_generated_plaintext`

## Missing abstractions

- `windows`, as above (#502, S4). The analyzer would then report a window
  of two blocks; today a window's space would be reported as `O(1)`
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)).
- `chunks`, to cut the ciphertext into blocks (#502, S3).
- Array fields read from CSV as hexadecimal
  ([#499](https://github.com/DominicBurkart/marigold/issues/499), E8), a
  one-row stream for the round keys (#499, E4) and imports, as in
  `docs/aes_in_ecb_mode.md`.
