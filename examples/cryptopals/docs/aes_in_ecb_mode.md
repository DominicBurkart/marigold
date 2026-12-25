# aes_in_ecb_mode

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S3 (`chunks`) and
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E8 (array fields)
  would remove it.
- Source: [Cryptopals challenge 7](https://cryptopals.com/sets/1/challenges/7).
  The cipher is written from
  [FIPS 197](https://doi.org/10.6028/NIST.FIPS.197-upd1): section 5.3 for
  the inverse cipher, 5.2 for the key expansion, 5.1.1 for the substitution
  table and 4.2 for the multiplication. The mode is section 6.1 of
  [NIST SP 800-38A](https://doi.org/10.6028/NIST.SP.800-38A) (2001). See
  also [Advanced Encryption Standard](https://en.wikipedia.org/wiki/Advanced_Encryption_Standard).
- Computes: the plaintext of the AES-128 ciphertext in
  `programs/aes_in_ecb_mode/ciphertext.csv`, decrypted one block at a time
  under the key that `key()` returns.
- Output: one `[u8; 16]` per ciphertext block, in order.
- Canonical: n blocks in, n blocks out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` items at every stage, time
  class `O(n)`, space class `O(1)`. All match.

The generator does one job for the program: it cuts the ciphertext into
16-byte blocks, one per row, written as hexadecimal text. The program
checks that a row is 32 hexadecimal digits and decodes it.

This is a classroom exercise. The cipher looks bytes up in tables, so its
running time depends on the key and the data. It is not constant-time and
must not be used to protect anything. See the README.

## Program

```text
read_file("ciphertext.csv", csv, struct=CipherBlock)
    .ok_or_panic()
    .map(decrypt)
    .return
```

One item is one 16-byte block. In ECB mode a block is decrypted without
reference to any other, so the mode is a `map`. `decrypt` reads the block's
32 hexadecimal digits, expands the key into eleven round keys and applies
the inverse cipher: the last round key, then nine rounds of inverse row
shift, inverse substitution, round key and inverse column mix, then a last
round without the column mix. The ten rounds are inside one function
because a function handles one item and the item is a block.

`s_box` and `inverse_s_box` are tables of 256 bytes. They were computed
from the definition in section 5.1.1, a field inverse followed by an affine
map, and a test computes them again. Each lookup is indexed by a `u8`, so
it cannot leave the table.

## Workaround

A ciphertext is a run of bytes, and ECB mode cuts it into blocks. No
stage cuts a stream, so each row of the data file is already one block.
With `chunks(16)` (#502, S3) the file would hold one byte per row and the
stream would be `chunks(16).map(decrypt)`; a ciphertext that is not a
whole number of blocks would then stop the run, where here it cannot be
written at all. A struct field cannot be an array either, so a block is
read as text (#499, E8).

## Instance

`ciphertext.csv` has one column, `hex`, and 10,000 rows of 32 hexadecimal
digits. The generator `generated_plaintext` builds 160,000 bytes of prose
from a fixed seed, and the test's own AES encrypts them under the program's
key. The key is the example key of SP 800-38A Appendix F, a public test
value.

## Tests

`tests/aes_in_ecb_mode.rs`. The tests under `aes_functions` come from the
macro `aes_function_tests` in `tests/common/mod.rs`, which `cbc_mode`
expands too.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle is the other direction of the cipher: `common::Cipher`
  encrypts. It is written differently from the program. It keeps the state
  as four rows, computes its substitution table from the field inverse,
  expands the key as 32-bit words and multiplies by reducing a carry-less
  product.
- `the_test_cipher_reproduces_the_published_encryptions` holds that oracle
  to SP 800-38A Appendix F.1.1 and FIPS 197 Appendix B.
- `decrypts_the_instance_to_the_generated_plaintext` checks that the
  program returns the generated prose.
- `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `expands_the_key_of_fips_197_appendix_a_1` and
  `inverse_mix_columns_undoes_round_1_of_fips_197_appendix_b` assert
  published values. They are republished courtesy of the National Institute
  of Standards and Technology.
- `substitution_tables_follow_the_definition_in_fips_197_section_5_1_1`
  and `multiplication_is_the_field_product_of_fips_197_section_4_2` compare
  both tables and all 65,536 products with the test's own arithmetic.
- `inverse_shift_rows_moves_row_r_right_by_r_columns` and
  `add_round_key_is_a_bytewise_exclusive_or` are worked by hand.
- `key_expansion_matches_the_word_schedule_of_the_test_cipher` and
  `inverse_cipher_undoes_the_test_cipher_under_random_keys` use keys other
  than the program's.
- `decrypts_random_files_block_by_block` runs the program on random files
  of 0 to 12 blocks with `run_in`.
- `a_short_block_is_refused`, `a_block_with_a_letter_past_f_is_refused`,
  `hexadecimal_digits_are_read_in_either_case` and
  `an_empty_file_decrypts_to_nothing` cover the input.
- `block_count_is_n_and_the_work_per_block_is_not_counted_gap_issue_416`
  asserts the analyzer's report.

## Bench

`aes_in_ecb_mode` in `cryptopals_bench` pushes 10,000 blocks per run. Local
Criterion median on 2026-12-25: 5.36 ms per run, 536 ns per block (`cargo
bench -p cryptopals --bench cryptopals_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
about 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test aes_in_ecb_mode
```

- InvShiftRows shifts left:
  `inverse_shift_rows_moves_row_r_right_by_r_columns`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- InvMixColumns uses 0x0f for 0x0e:
  `inverse_mix_columns_undoes_round_1_of_fips_197_appendix_b`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- InvMixColumns swaps 0x0b and 0x0d:
  `inverse_mix_columns_undoes_round_1_of_fips_197_appendix_b`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- nine rounds:
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- last round key not added:
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- first round key is round 9:
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- reduction polynomial 0x1d:
  `expands_the_key_of_fips_197_appendix_a_1`,
  `inverse_mix_columns_undoes_round_1_of_fips_197_appendix_b`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `multiplication_is_the_field_product_of_fips_197_section_4_2`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- round constant not doubled:
  `expands_the_key_of_fips_197_appendix_a_1`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- RotWord left out:
  `expands_the_key_of_fips_197_appendix_a_1`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- round constant added to every row:
  `expands_the_key_of_fips_197_appendix_a_1`,
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- one S-box entry changed:
  `key_expansion_matches_the_word_schedule_of_the_test_cipher`,
  `substitution_tables_follow_the_definition_in_fips_197_section_5_1_1`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- one inverse S-box entry changed:
  `inverts_the_cipher_example_of_fips_197_appendix_b`,
  `substitution_tables_follow_the_definition_in_fips_197_section_5_1_1`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`,
  `inverse_cipher_undoes_the_test_cipher_under_random_keys`
- key byte changed:
  `key_is_the_sp_800_38a_example_key`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- hex digits read low nibble first:
  `hexadecimal_digits_are_read_in_either_case`,
  `decrypts_random_files_block_by_block`,
  `decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2`,
  `decrypts_the_instance_to_the_generated_plaintext`
- upper-case digits ten too low:
  `hexadecimal_digits_are_read_in_either_case`
- length check removed:
  `a_short_block_is_refused`

## Missing abstractions

- `chunks`, as above (#502, S3).
- Array fields read from CSV as hexadecimal (#499, E8) would replace
  `block_bytes`. The data file would not change.
- A function sees one item and nothing else, so `decrypt` expands the key
  again for every block. With `fold_each` (#499, E4) the round keys would
  be a one-row stream that every block is checked against.
- A program cannot import functions, so `cbc_mode` holds a copy of every
  function here. #502 lists imports under "Not proposed".
- The analyzer counts a function as one step
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)). Here
  that is a true constant: the same number of table lookups and
  multiplications for every block.
