# detect_single_character_xor

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E4
  (`fold_each`) would remove it.
- Source: [Cryptopals challenge 4](https://cryptopals.com/sets/1/challenges/4).
  No standard defines this; see
  [XOR cipher](https://en.wikipedia.org/wiki/XOR_cipher).
- Computes: among the byte strings in
  `programs/detect_single_character_xor/candidates.csv`, the one that
  decrypts to the most plausible text under a one-byte key, and that key.
- Output: one `Guess`: whether anything was found, the line, the key and
  the score.
- Canonical: L lines of w bytes and 256 keys: `L * 256` candidates,
  `O(L * 256 * w)` time, `O(1)` space.
- Analyzer, with the input bound to `n`: `$n` candidates through the
  `map`, one item after the `fold`, time class `O(n)`, space class
  `O(1)`. That matches with n = L * 256. The w bytes scored per candidate
  are inside a function
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)).

The generator does one job for the program: it writes every line 256
times, once beside each key. The program scores the rows it is given and
does not check that every pair of line and key is there.

This is a classroom exercise on a cipher that was never meant to hold. See
the README.

## Program

```text
read_file("candidates.csv", csv, struct=Candidate)
    .ok_or_panic()
    .map(score)
    .fold(no_guess, more_plausible)
    .return
```

The search space is the stream: one item per pair of line and key.
`score` decrypts one line under one key and adds a weight for each byte,
with the weights of `single_byte_xor_cipher`. `more_plausible` is one
fold step: it keeps the guess with the higher score, then the lower line,
then the lower key, so the answer does not depend on the order of the
rows.

The reduction is a `fold` and not `keep_first_n(1, ...)` because
`keep_first_n` does not compile on a stream that comes from `read_file`
([#504](https://github.com/DominicBurkart/marigold/issues/504)). The fold
needs a starting state, so an empty file gives one `Guess` whose `found`
is false.

## Workaround

The candidates are every line with every key. No stage pairs the items of
one stream with those of another, so the data file is the product: each
line is written 256 times, once beside each key. The file is 256 times
the size of the lines, and nothing checks that it holds every pair. With
`fold_each` (#499, E4) the file would hold each line once and the stream
would be `fold_each(keys, no_guess, better_key)` with `keys` a named
`range(0, 256)`. `cross`
([#502](https://github.com/DominicBurkart/marigold/issues/502), S9) would
also do it.

## Instance

`candidates.csv` has three columns, `line`, `key` and `hex`, and 10,240
rows: 40 lines of 30 bytes, each beside the 256 keys. Line 23 is 30 bytes
of generated prose combined with the key 0xb7. The other 39 are random
bytes. `generated_lines` writes them from fixed seeds.

## Tests

`tests/detect_single_character_xor.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle uses a different statistic: the chi-squared distance of
  `docs/single_byte_xor_cipher.md`, over every line and key, in two
  loops.
- `finds_the_line_of_text_and_its_key` checks the line, the key and the
  decrypted prose, and `a_chi_squared_search_finds_the_same_line_and_key`
  runs the oracle on the instance.
- `an_upper_case_line_is_found_under_the_planted_key` plants a line of
  capitals. Upper and lower case weigh the same; the limit that follows
  for text with no spaces is in `docs/single_byte_xor_cipher.md`.
- `a_line_written_without_its_right_key_is_not_found_under_it` pins what
  the workaround costs: with one row removed the program returns another
  guess and gives no sign that a pair was missing.
- `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`,
  `the_higher_score_wins_wherever_it_is_in_the_file`,
  `equal_scores_go_to_the_lower_line_then_the_lower_key` and
  `a_negative_score_still_beats_no_guess` are worked by hand.
- `finds_a_line_of_text_planted_among_random_lines` runs the program with
  `run_in` on random files of 2 to 5 lines of 24 to 30 bytes, one of them
  prose under a random key, and checks the result against the planted
  line and the oracle.
- `an_empty_file_reports_that_nothing_was_found`,
  `half_an_octet_is_refused` and `a_letter_past_f_is_refused` cover the
  input.
- `pushes_at_least_ten_thousand_candidates` and
  `candidate_count_is_n_and_time_is_linear` assert the counts.

## Bench

`detect_single_character_xor` in `cryptopals_bench` pushes 10,240
candidates per run. Local Criterion median on 2026-12-25: 4.30 ms per run,
420 ns per candidate (`cargo
bench -p cryptopals --bench cryptopals_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
about 14, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored by
writing the file again. Every run rebuilt the crate. All were killed. After
each mutant are the tests that failed.

```sh
cargo test -p cryptopals --all-features --no-fail-fast \
    --test detect_single_character_xor
```

- tie goes to the later row:
  `equal_scores_go_to_the_lower_line_then_the_lower_key`
- tie goes to the higher key:
  `equal_scores_go_to_the_lower_line_then_the_lower_key`
- first guess must beat score 0:
  `a_negative_score_still_beats_no_guess`
- lowest score kept:
  `an_upper_case_line_is_found_under_the_planted_key`,
  `equal_scores_go_to_the_lower_line_then_the_lower_key`,
  `finds_a_line_of_text_planted_among_random_lines`,
  `finds_the_line_of_text_and_its_key`,
  `the_higher_score_wins_wherever_it_is_in_the_file`
- key not applied:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `an_upper_case_line_is_found_under_the_planted_key`,
  `finds_a_line_of_text_planted_among_random_lines`,
  `finds_the_line_of_text_and_its_key`
- hex digits read low nibble first:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `an_upper_case_line_is_found_under_the_planted_key`,
  `equal_scores_go_to_the_lower_line_then_the_lower_key`,
  `finds_a_line_of_text_planted_among_random_lines`,
  `finds_the_line_of_text_and_its_key`,
  `the_higher_score_wins_wherever_it_is_in_the_file`
- space weighs 0:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `an_upper_case_line_is_found_under_the_planted_key`,
  `finds_a_line_of_text_planted_among_random_lines`,
  `finds_the_line_of_text_and_its_key`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`
- control bytes weigh 0:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `a_negative_score_still_beats_no_guess`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`
- a scored guess is marked not found:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `a_line_written_without_its_right_key_is_not_found_under_it`,
  `a_negative_score_still_beats_no_guess`,
  `an_upper_case_line_is_found_under_the_planted_key`,
  `equal_scores_go_to_the_lower_line_then_the_lower_key`,
  `finds_a_line_of_text_planted_among_random_lines`,
  `finds_the_line_of_text_and_its_key`,
  `the_higher_score_wins_wherever_it_is_in_the_file`
- parity check removed:
  `half_an_octet_is_refused`
- upper case weighs 1:
  `a_candidate_scores_the_weights_of_its_decrypted_bytes`,
  `weights_favour_letters_and_spaces_and_punish_control_bytes`

## Missing abstractions

- `fold_each` or `cross`, as above (#499, E4; #502, S9). With either,
  the analyzer could report L * 256 from two sizes, which needs the
  product count that #499 describes.
- `keep_first_n` after `read_file` (#504).
- Array fields read from CSV as hexadecimal (#499, E8) have a fixed
  length; the lines here could use one because they are all 30 bytes.
