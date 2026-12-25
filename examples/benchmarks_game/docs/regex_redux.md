# regex_redux

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The task runs a regular-expression engine over a
  text and rewrites the text. Marigold has no text of variable length and
  no such engine, and
  [#502](https://github.com/DominicBurkart/marigold/issues/502) names a
  regex engine under "Not proposed", in its entry on values that are not
  fixed-size: the gap stays.
- Source: the Benchmarks Game task
  [regex-redux](https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/regexredux.html),
  sections "The work" and "How to implement". That page credits the
  substitution patterns to Jeremy Zerfas and Matt Brubeck.
- Computes: for the DNA sequence in `programs/regex_redux/bases.csv`, how
  many matches each of the task's nine counting patterns has, and the
  length of the sequence. This is the first half of the task, done without
  a regex engine. The second half, five substitutions and the length of
  the result, is not done.
- Output: one `Matches` with the nine counts and the number of bases.
- Canonical: n characters and p patterns, O(n * p) time with an automaton
  per pattern, and O(n) space, because the task holds the whole text.
  UNVERIFIED: this figure is reasoned here, not taken from a source.
- This program: n bases, constant work per base, constant space.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the fold,
  time class `O(n)`, space class `O(1)`. Both are true of this program.
  The space is the gap: the text is never held.

## What the task asks

Read a FASTA file and note its length. Remove the header lines and the
line ends with a regex substitution and note the length again. Count the
matches of nine patterns, one pattern at a time. Each pattern is an 8-base
sequence or its reverse complement; the first is exact and the other
eight allow, at one position, any of the three other bases. Then apply
five substitutions, one at a time and in order, each to the text the one
before left, and note the final length. The later substitutions match
text that the earlier ones wrote. The task is a test of a regex library.

## Program

```text
read_file("bases.csv", csv, struct=Base)
    .ok_or_panic()
    .fold(none, roll)
    .return
```

One item is one character of the sequence, and `roll` is one fold step.
The state keeps the last eight characters in a `u32`, three bits each: one
code for each of `a`, `c`, `g` and `t`, and one for everything else. The
patterns are in lower case; the first sequence of the input is in upper
case and the second has other letters, and all of those take the fifth
code.

The nine patterns are not written out. They are one rule: the window
either equals the 8-base sequence `agggtaaa` or its reverse complement
`tttaccct` (pattern 0), or differs from one of them at exactly one
position by another of the four bases. The position decides the pattern:
a difference at position p of the sequence, counted from 1, is pattern p,
and a difference at position p of the reverse complement is pattern 9 - p.
`differs_at` compares a window with one of the two, and `pattern_matched`
gives the pattern's number. A window matches at most one pattern.

A regex engine counts matches that do not overlap: after a match it goes
on from the match's end. All matches here are eight characters long, so
`after_match` counts a match of a pattern only if eight characters have
passed since the last match it counted for that pattern. The state has a
count and that position for each of the nine patterns, as 18 named
fields, because a `struct` field cannot be an array
([#499](https://github.com/DominicBurkart/marigold/issues/499), E8).

## What the language lacks

- A regex engine. The nine patterns happen to be windows of fixed length,
  which is why a fold can count them, and the program compiles them by
  hand into one comparison. A pattern with a repetition, such as the
  task's fourth substitution pattern, has no such form.
- Text of variable length. Every item is fixed-size and `Copy` (#499, I5).
  Each substitution changes the length of the text by an amount the data
  decides, and each reads what the one before wrote. `flatten` with
  `filter_map` (#502, S5) lets one item become at most k items, which
  covers a single substitution over a window; five in a row, each over the
  output of the last, would be five hand-built automata chained in the
  stream, and still no engine.
- A sliding window. With `windows(8)` (#502, S4) the item would be the
  window and the state would hold only the counts.
- `read_file` reads CSV only (a line reader is under "Not proposed" in
  #502), so the generator removes the headers and line ends that the task
  removes with its first substitution.

What this program therefore does not do: read FASTA text, remove
anything, apply any substitution, or report the first and third of the
task's three lengths. Of the task's twelve output lines it gives ten: the
nine counts and the middle length.

## Instance

`bases.csv` has one column, `code`, and 15,000 rows: the three sequences
that the fasta task generates for N = 1500, one after another, as the
task's text is after the headers and line ends are removed. A match may
run across the join of two sequences. The generator in
`tests/common/mod.rs` writes them, stepping the random number generator
once per base; it does not use the `fasta` program of this directory. The
first 3,000 rows repeat the fixed sequence of 287 bases: see
`docs/fasta.md`, section "Constants", and `LICENSE-BSD-3-Clause`.

## Tests

`tests/regex_redux.rs`, built with the `io` feature.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator writes.
- The oracle does the whole task with the `regex` crate, on FASTA text,
  with the nine patterns and the five substitutions as the description
  page lists them.
  `oracle_reproduces_the_published_output_from_the_published_input` runs
  it on the text for N = 1000, which is the input the site publishes, and
  compares the length, 262 bytes, and the SHA-256 digest of its report
  with those of the output the site publishes
  (<https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/regexredux-output.txt>).
  The digest was computed from that file on 2026-12-25. Neither file is in
  the repository.
- `counts_for_the_published_input_are_the_published_ones` runs the program
  on the same sequences and compares its nine counts and its length with
  the ten numbers of that file that the program can give: 1, 0, 0, 0, 1,
  0, 0, 0, 2 and 10,000.
- `counts_of_the_instance_are_those_a_regex_engine_finds` compares with
  the oracle on the instance, and
  `matches_a_regex_engine_on_random_sequences` on random sequences with
  the two 8-base sequences and pieces of them planted, from a fixed seed,
  through `run_in`.
- `each_pattern_counts_its_own_two_alternatives` gives each of the 18
  alternatives one text that matches it, written by hand, and checks the
  program and the oracle. `near_misses_match_nothing`,
  `one_difference_names_its_place_and_two_name_none` and
  `short_inputs_and_the_window_edge` are also by hand.
- `a_match_that_overlaps_the_one_before_is_not_counted` and
  `a_match_is_counted_when_eight_bases_have_passed_since_the_last` cover
  the rule for overlaps, for one pattern and across two.
- `reads_n_bases_and_returns_one_record_in_linear_time` pins the counts
  and the time class, and
  `text_cannot_be_held_or_rewritten_so_space_is_constant_gap_issue_502_not_proposed`
  the space.

## Bench

`regex_redux` in `benchmarks_game_bench` pushes 15,000 bases per run. Local
Criterion median on 2026-12-25: 1.57 ms per run, 104 ns per base (`cargo
bench -p benchmarks_game --bench benchmarks_game_bench --features tokio,io`,
AMD Ryzen AI 7 350). The machine was running other jobs at a load average of
about 16, so read this as an upper bound. Most of the time is probably CSV
parsing; it was not profiled. This is not a Benchmarks Game measurement, and
it is not comparable with one: the site measures a regex library on
50,000,000 bases, substitutions included.

## Mutants

Each of the 20 mutants was applied to the program, run with the command
below under `timeout 120` and restored by writing the file again. Every run
rebuilt the crate. Run on 2026-12-25. All were killed, on a suite whose
random tests have fixed seeds. After each killed mutant are the tests that
failed.

```sh
timeout 120 cargo test -p benchmarks_game --all-features --no-fail-fast \
    --test regex_redux
```

- g and c share a code:
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`, `near_misses_match_nothing`,
  `one_difference_names_its_place_and_two_name_none`
- upper case accepted: `near_misses_match_nothing`,
  `one_difference_names_its_place_and_two_name_none`
- other letters read as t:
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `matches_a_regex_engine_on_random_sequences`, `near_misses_match_nothing`,
  `one_difference_names_its_place_and_two_name_none`
- 8-mer misspelt: `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`,
  `one_difference_names_its_place_and_two_name_none`,
  `short_inputs_and_the_window_edge`
- reverse complement misspelt:
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`,
  `one_difference_names_its_place_and_two_name_none`
- window read from its newest base:
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`,
  `one_difference_names_its_place_and_two_name_none`,
  `short_inputs_and_the_window_edge`
- two differences accepted:
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`, `near_misses_match_nothing`,
  `one_difference_names_its_place_and_two_name_none`,
  `short_inputs_and_the_window_edge`
- a letter outside acgt accepted as the wildcard:
  `matches_a_regex_engine_on_random_sequences`, `near_misses_match_nothing`,
  `one_difference_names_its_place_and_two_name_none`
- wildcard numbered from 0:
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`,
  `one_difference_names_its_place_and_two_name_none`
- reverse complement not mirrored:
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`
- reverse complement never tried:
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`
- overlapping matches counted:
  `a_match_is_counted_when_eight_bases_have_passed_since_the_last`,
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `matches_a_regex_engine_on_random_sequences`
- a match needs nine bases since the last:
  `a_match_is_counted_when_eight_bases_have_passed_since_the_last`,
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `matches_a_regex_engine_on_random_sequences`
- end of a match not recorded:
  `a_match_is_counted_when_eight_bases_have_passed_since_the_last`,
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `matches_a_regex_engine_on_random_sequences`,
  `short_inputs_and_the_window_edge`
- window matched before it is full:
  `matches_a_regex_engine_on_random_sequences`, `near_misses_match_nothing`,
  `short_inputs_and_the_window_edge`
- window of seven bases:
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `each_pattern_counts_its_own_two_alternatives`,
  `matches_a_regex_engine_on_random_sequences`, `near_misses_match_nothing`
- wildcard 3 counted as wildcard 2:
  `each_pattern_counts_its_own_two_alternatives`
- wildcard 8 shares the record of where wildcard 7 ended:
  `matches_a_regex_engine_on_random_sequences`
- a base counts twice in `seen`:
  `a_match_that_overlaps_the_one_before_is_not_counted`,
  `counts_for_the_published_input_are_the_published_ones`,
  `counts_of_the_instance_are_those_a_regex_engine_finds`,
  `matches_a_regex_engine_on_random_sequences`, `near_misses_match_nothing`,
  `short_inputs_and_the_window_edge`
- `ok()` in place of `ok_or_panic()`:
  `reads_n_bases_and_returns_one_record_in_linear_time`

## Missing abstractions

- Values that are not fixed-size and a regex engine (#502, "Not
  proposed"; #499, I5).
- `windows` and `flatten` (#502, S4 and S5), as above.
- Array fields (#499, E8).
- A line reader (#502, "Not proposed").
