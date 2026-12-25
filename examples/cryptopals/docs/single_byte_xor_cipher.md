# single_byte_xor_cipher

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround, and a bench exception: one run pushes 256 items,
  below the 10,000 that every other program pushes. See "Bench".
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E4
  (`fold_each`) would remove the workaround.
- Source: [Cryptopals challenge 3](https://cryptopals.com/sets/1/challenges/3).
  No standard defines this; see
  [XOR cipher](https://en.wikipedia.org/wiki/XOR_cipher).
- Computes: the one-byte key under which the ciphertext in
  `programs/single_byte_xor_cipher/candidates.csv` decrypts to the most
  plausible text, and that text's score.
- Output: one `Guess`: whether anything was found, the key and the score.
  The program does not return the decrypted text; the test decrypts with
  the returned key.
- Canonical: 256 keys, each scored over m ciphertext bytes: O(256 * m)
  time, O(1) space.
- Analyzer, with the input bound to `n`: `$n` candidates through the
  `map`, one item after the `fold`, time class `O(n)`, space class
  `O(1)`. That matches with n = 256. The m bytes scored per key are
  inside a function
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)).

The generator does one job for the program: it writes the ciphertext 256
times, once beside each key. The program scores the rows it is given and
does not check that every key is there.

This is a classroom exercise on a cipher that was never meant to hold. The
ciphertext is a sentence written for this directory. See the README.

## Program

```text
read_file("candidates.csv", csv, struct=Candidate)
    .ok_or_panic()
    .map(score)
    .fold(no_guess, more_plausible)
    .return
```

The search space is the stream: one item per candidate key. `score`
decrypts the ciphertext under the key of its row and adds a weight for
each byte: 3 for a letter or a space, 1 for a digit, a full stop, a comma
or an apostrophe, 0 for other printable characters and -8 for anything
else. `more_plausible` is one fold step: the higher score wins, then the
lower key, so the answer does not depend on the order of the rows.

The reduction is a `fold` and not `keep_first_n(1, ...)` because
`keep_first_n` does not compile on a stream that comes from `read_file`
([#504](https://github.com/DominicBurkart/marigold/issues/504)). The fold
needs a starting state, so an empty file gives one `Guess` whose `found`
is false.

The score counts kinds of character. It needs no table of letter
frequencies, and it tells text from noise, not English from another
language. Two limits follow, and tests pin both:

- Upper and lower case weigh the same, so text in either case is found.
  The price is that a key and the key that differs from it in bit 5 turn
  every letter into a letter of the other case. Text with no space and no
  punctuation scores the same under both, and the lower key is returned,
  right or wrong. One space settles it: under the wrong key the space
  becomes a control byte.
- The weight -8 is a choice, not a measurement. It makes one control byte
  cost more than two letters earn. The tests assert the value and do not
  show that another value would do worse.

## Workaround

Scoring a key means reading every byte of the ciphertext. A function sees
one item and nothing else, so each row carries the whole ciphertext
beside its key, and `score` loops over the bytes of its own item. The
file is 256 copies of the ciphertext. With `fold_each` (#499, E4) the
ciphertext would be a file of bytes, read once, and the stream would be
`range(0, 256).fold_each(bytes, no_score, add_weight).fold(no_guess, more_plausible)`:
the loop over the ciphertext would be in the pipeline, and the analyzer
would count 256 * m steps.

## Instance

`candidates.csv` has two columns, `key` and `hex`, and 256 rows. The
ciphertext is 72 bytes: a sentence written for this directory, combined
with the key 0x5d. The test's `csv` writes the file from the test's copy
of the sentence and the key.

## Tests

`tests/single_byte_xor_cipher.rs`. Every test below except the two on
`weight` runs the stream, on the instance or with `run_in` on a file the
test writes.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle uses a different statistic. It measures each candidate
  plaintext's byte counts against the byte frequencies of 20,000 bytes of
  generated prose with a chi-squared distance, and takes the key with the
  smallest. The frequencies are computed in the test from that prose, in
  upper case for the upper-case texts.
- `recovers_the_key_and_the_sentence_of_the_instance` checks the key, the
  sentence and the score, 214, which is worked by hand: 71 letters and
  spaces and one full stop.
- `a_chi_squared_search_finds_the_same_key` runs the oracle on the
  instance.
- `recovers_twenty_four_seeded_texts_in_lower_and_upper_case` runs the
  stream on twelve generated texts of 40 to 120 bytes and on the same
  twelve in upper case, each under its own key, one of them key 0. It
  checks the key and the decrypted text against the planted ones and
  against the oracle.
- `text_of_letters_only_cannot_tell_a_key_from_its_case_swap` pins the
  first limit above, and shows that the same words with spaces are found.
- `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`,
  `the_higher_score_wins_wherever_it_is_and_the_lower_key_breaks_a_tie`
  and `a_negative_score_still_beats_no_guess` are worked by hand.
- `a_file_without_the_right_key_returns_the_best_of_the_keys_it_has` pins
  the cost of the workaround: with the row of the right key removed, the
  program returns another key and a lower score, and gives no sign that
  a key was missing.
- `an_empty_file_reports_that_nothing_was_found`,
  `half_an_octet_is_refused` and `a_letter_past_f_is_refused` cover the
  input.
- `the_key_space_is_256_items_below_the_ten_thousand_of_the_bench_rule`
  asserts the item count of one run.
- `recovers_random_keys_as_chi_squared_does` is a proptest: the stream on
  random prose of 40 to 120 bytes under random keys, checked against the
  planted key and the oracle.
- `candidate_count_is_n_and_the_bytes_scored_per_key_are_not_counted_gap_issue_416`
  pins what the analyzer reports.

## Bench

`single_byte_xor_cipher` in `cryptopals_bench` pushes 256 candidates per
run. That is below the 10,000 items that rule 8 of the README asks for,
and the bench is kept all the same. The key space is 256 and cannot grow.
Searching a batch of ciphertexts would reach 10,000 rows, but that
program is `detect_single_character_xor`, which exists. #503 says a
program in this position has no bench; the build helper makes a
bench for every program and has no way to leave one out, so this one
exists. It mostly times the start of a stream and the opening of a file,
and should not gate a regression check. Nothing excludes it today. Local Criterion median on
2026-12-25: 162 µs per run, 634 ns per candidate (`cargo bench -p cryptopals
--bench cryptopals_bench --features tokio,io`, AMD Ryzen AI 7 350). The
machine was running other jobs at a load average of about 14, so read this
as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test single_byte_xor_cipher
```

- lowest score kept:
  `recovers_random_keys_as_chi_squared_does`,
  `recovers_the_key_and_the_sentence_of_the_instance`,
  `recovers_twenty_four_seeded_texts_in_lower_and_upper_case`,
  `text_of_letters_only_cannot_tell_a_key_from_its_case_swap`,
  `the_higher_score_wins_wherever_it_is_and_the_lower_key_breaks_a_tie`
- tie goes to the higher key:
  `text_of_letters_only_cannot_tell_a_key_from_its_case_swap`,
  `the_higher_score_wins_wherever_it_is_and_the_lower_key_breaks_a_tie`
- tie goes to the later row:
  `text_of_letters_only_cannot_tell_a_key_from_its_case_swap`,
  `the_higher_score_wins_wherever_it_is_and_the_lower_key_breaks_a_tie`
- first guess must beat score 0:
  `a_negative_score_still_beats_no_guess`
- space weighs 0:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `recovers_random_keys_as_chi_squared_does`,
  `recovers_the_key_and_the_sentence_of_the_instance`,
  `recovers_twenty_four_seeded_texts_in_lower_and_upper_case`,
  `text_of_letters_only_cannot_tell_a_key_from_its_case_swap`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`
- upper case weighs 1:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `recovers_the_key_and_the_sentence_of_the_instance`,
  `text_of_letters_only_cannot_tell_a_key_from_its_case_swap`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`
- control bytes weigh 0:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `a_negative_score_still_beats_no_guess`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`
- control bytes weigh -1:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `a_negative_score_still_beats_no_guess`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`
- key not applied:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `recovers_random_keys_as_chi_squared_does`,
  `recovers_the_key_and_the_sentence_of_the_instance`,
  `recovers_twenty_four_seeded_texts_in_lower_and_upper_case`,
  `text_of_letters_only_cannot_tell_a_key_from_its_case_swap`
- hex digits read low nibble first:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `recovers_random_keys_as_chi_squared_does`,
  `recovers_the_key_and_the_sentence_of_the_instance`,
  `recovers_twenty_four_seeded_texts_in_lower_and_upper_case`,
  `text_of_letters_only_cannot_tell_a_key_from_its_case_swap`,
  `the_higher_score_wins_wherever_it_is_and_the_lower_key_breaks_a_tie`
- upper-case digits ten too low:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`
- a scored guess is marked not found:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `a_file_without_the_right_key_returns_the_best_of_the_keys_it_has`,
  `a_negative_score_still_beats_no_guess`,
  `recovers_random_keys_as_chi_squared_does`,
  `recovers_the_key_and_the_sentence_of_the_instance`,
  `recovers_twenty_four_seeded_texts_in_lower_and_upper_case`,
  `text_of_letters_only_cannot_tell_a_key_from_its_case_swap`,
  `the_higher_score_wins_wherever_it_is_and_the_lower_key_breaks_a_tie`
- parity check removed:
  `half_an_octet_is_refused`

## Missing abstractions

- `fold_each`, as above (#499, E4).
- `keep_first_n` after `read_file` (#504).
- Array fields read from CSV as hexadecimal (#499, E8) have a fixed
  length; the one ciphertext here could use one.
