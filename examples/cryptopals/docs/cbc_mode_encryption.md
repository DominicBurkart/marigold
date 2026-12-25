# cbc_mode_encryption

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. It is the second program of the member `cbc_mode`
  and returns the last ciphertext block only.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S1
  (`scan`) would let it return every block.
- Source: [Cryptopals challenge 10](https://cryptopals.com/sets/2/challenges/10).
  The mode is section 6.2 of
  [NIST SP 800-38A](https://doi.org/10.6028/NIST.SP.800-38A) (2001). The
  cipher is written from
  [FIPS 197](https://doi.org/10.6028/NIST.FIPS.197-upd1), sections 5.1,
  5.2 and 4.2. See also
  [Block cipher mode of operation](https://en.wikipedia.org/wiki/Block_cipher_mode_of_operation).
- Computes: the last block of the AES-128 ciphertext of
  `programs/cbc_mode_encryption/plaintext.csv` in cipher block chaining
  mode, under the key that `key()` returns and the initialization vector
  that `initialization_vector()` returns. For an empty file it returns
  the initialization vector.
- Output: one `[u8; 16]`.
- Canonical: n blocks in, n blocks out, O(n) time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` blocks into the `fold`, one
  item after it; time class `O(n)`, space class `O(1)`. The classes
  match. The output count does not: the canonical n blocks are one here.

The generator does one job for the program: it cuts the plaintext into
16-byte blocks, one per row, written as hexadecimal text.

This is a classroom exercise. The cipher is not constant-time, and CBC
without authentication lets anyone who can change the ciphertext change
the plaintext. The key and the initialization vector are published test
values, fixed in the program; a real initialization vector is never
reused. It must not be used to protect anything. See the README.

## Program

```text
read_file("plaintext.csv", csv, struct=PlainBlock)
    .ok_or_panic()
    .fold(initialization_vector, chain)
    .return
```

One item is one 16-byte plaintext block. Each ciphertext block is the
cipher of the plaintext block combined by exclusive or with the
ciphertext block before it, and the first is combined with the
initialization vector. So the fold state is the previous ciphertext
block, it starts as the initialization vector, and `chain` is one step of
the recurrence. The cipher is the forward direction of FIPS 197: the
first round key, nine rounds of substitution, row shift, column mix and
round key, and a last round without the column mix.

## What is missing

Every state the fold passes through is a ciphertext block, and the
ciphertext is all of them in order. A stream returns a fold's state once,
at the end, so this program returns the last block and the n - 1 before
it are computed and dropped. `scan(initialization_vector, chain)` (#502,
S1) emits the state after every item: the same two functions would return
the whole ciphertext, and the analyzer would report n blocks out.

No form that exists today gets nearer. A `map` cannot see the previous output. The
decryption program, `cbc_mode`, avoids the question by reading each block
beside its predecessor from the file, which works because both are
input; here the predecessor is output.

`chain` expands the key for every block, because a function sees one
item and the state. Keeping the eleven round keys in the fold state would
expand it once, and would move 192 bytes of state for every block
([#524](https://github.com/DominicBurkart/marigold/issues/524)).

## Instance

`plaintext.csv` has one column, `hex`, and 10,000 rows of 32 hexadecimal
digits: 160,000 bytes of generated prose, written by
`generated_plaintext` from a fixed seed. The key and the initialization
vector are the example values of SP 800-38A Appendix F.2, public test
values.

## Tests

`tests/cbc_mode_encryption.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle is `common::Cipher::cbc_encrypt`, a loop over the test's own
  cipher, which is written differently from the program: it keeps the
  state as four rows, computes its substitution table from the field
  inverse and expands the key as 32-bit words.
  `the_test_cipher_reproduces_sp_800_38a_appendix_f_2_1` holds it to the
  published encryption.
- `returns_the_last_ciphertext_block_of_the_instance` compares the
  program with the last block the oracle produces.
- `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`
  runs the program on the first one, two, three and four published
  plaintext blocks. Each run returns one block, so the four runs together
  check every block of the published ciphertext.
- `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `round_1_passes_through_the_states_of_fips_197_appendix_b` and
  `expands_the_key_of_fips_197_appendix_a_1` assert published values. All
  of these are republished courtesy of the National Institute of
  Standards and Technology.
- `substitution_table_follows_the_definition_in_fips_197_section_5_1_1`
  computes the table again from the definition.
- `shift_rows_moves_row_r_left_by_r_columns` is worked by hand, and
  `mix_columns_multiplies_by_two_three_one_one` compares with the test's
  own field product.
- `key_and_initialization_vector_are_the_sp_800_38a_examples` compares
  the program's constants with the test's copies.
- `cipher_matches_the_test_cipher_under_random_keys` and
  `returns_the_last_block_of_random_chains` are proptests; the second
  runs the program on random files of 0 to 12 blocks with `run_in`.
- `an_empty_file_returns_the_initialization_vector`,
  `a_short_block_is_refused`, `a_block_with_a_letter_past_f_is_refused`
  and `hexadecimal_digits_are_read_in_either_case` cover the input.
- `only_the_last_block_is_returned_where_encryption_emits_n_gap_issue_502`
  pins the analyzer's report, with the output count that is the gap.

## Bench

`cbc_mode_encryption` in `cryptopals_bench` pushes 10,000 blocks per run.
Local Criterion median on 2026-12-25: 6.48 ms per run, 648 ns per block
(`cargo bench -p cryptopals --bench cryptopals_bench --features tokio,io`,
AMD Ryzen AI 7 350). The machine was running other jobs at a load average of
about 14, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test cbc_mode_encryption
```

- ShiftRows shifts right:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`,
  `round_1_passes_through_the_states_of_fips_197_appendix_b`,
  `shift_rows_moves_row_r_left_by_r_columns`
- MixColumns triples the first byte:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `mix_columns_multiplies_by_two_three_one_one`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`,
  `round_1_passes_through_the_states_of_fips_197_appendix_b`
- MixColumns leaves out the fourth byte:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `mix_columns_multiplies_by_two_three_one_one`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`,
  `round_1_passes_through_the_states_of_fips_197_appendix_b`
- nine rounds:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- MixColumns in the last round:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- first round key not added:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- reduction polynomial 0x1d:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `expands_the_key_of_fips_197_appendix_a_1`,
  `mix_columns_multiplies_by_two_three_one_one`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`,
  `round_1_passes_through_the_states_of_fips_197_appendix_b`
- round constant not doubled:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `expands_the_key_of_fips_197_appendix_a_1`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- RotWord left out:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `expands_the_key_of_fips_197_appendix_a_1`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- one S-box entry changed:
  `cipher_matches_the_test_cipher_under_random_keys`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `encrypts_the_cipher_example_of_fips_197_appendix_b`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`,
  `substitution_table_follows_the_definition_in_fips_197_section_5_1_1`
- key byte changed:
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `key_and_initialization_vector_are_the_sp_800_38a_examples`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- initialization vector byte changed:
  `an_empty_file_returns_the_initialization_vector`,
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `key_and_initialization_vector_are_the_sp_800_38a_examples`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- hex digits read low nibble first:
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- upper-case digits ten too low:
  `hexadecimal_digits_are_read_in_either_case`
- length check removed:
  `a_short_block_is_refused`
- previous block not combined:
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- previous block combined after the cipher:
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`
- every block chained to the initialization vector:
  `each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block`,
  `returns_the_last_block_of_random_chains`,
  `returns_the_last_ciphertext_block_of_the_instance`

## Missing abstractions

- `scan`, as above (#502, S1).
- `chunks`, to cut the plaintext into blocks (#502, S3).
- Array fields read from CSV as hexadecimal
  ([#499](https://github.com/DominicBurkart/marigold/issues/499), E8).
- Imports: the key expansion and the tables are a third copy of those in
  `aes_in_ecb_mode` and `cbc_mode`. #502 lists imports under "Not
  proposed".
- The analyzer counts a function as one step
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)). Here
  that is a true constant per block.
