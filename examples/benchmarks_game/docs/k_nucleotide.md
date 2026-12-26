# k_nucleotide

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S4
  (`windows`) and S2 (`fold_by`) would remove it: see "Workaround".
- Source: the Benchmarks Game task
  [k-nucleotide](https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/knucleotide.html),
  sections "The work" and "How to implement". See also
  [k-mer](https://en.wikipedia.org/wiki/K-mer).
- Computes: for the DNA sequence in `programs/k_nucleotide/three.csv`, how
  often each base and each pair of adjacent bases occurs, and how often
  each of five given sequences of 3, 4, 6, 12 and 18 bases occurs.
  Occurrences may overlap.
- Output: one `Counts` with 4 counts of bases, 16 of pairs and 5 of the
  given sequences.
- Canonical: n bases, O(n) time for each length k, and a table of at most
  min(n, 4^k) keys.
- Analyzer, with the input bound to `n`: `$n` items in, 1 after the fold,
  time class `O(n)`, space class `O(1)`. That matches this program, which
  holds 25 counters whatever the input. It is not the task's space: see
  "Workaround".

## Program

```text
read_file("three.csv", csv, struct=Base)
    .ok_or_panic()
    .fold(empty, roll)
    .return
```

One item is one base, and `roll` is one fold step. The state keeps the last
32 bases in a `u64`, two bits a base, and the number of bases seen; the
longest sequence it looks for has 18. `roll`
shifts the new base in. It then adds one to the count of that base, to the
count of the pair that the last two bases form, and to the count of each
given sequence that the last bases spell. A window is compared only once
enough bases have been seen to fill it.

The five sequences are the ones the description page names. They are
spelt in `roll` as lists of the `Nucleotide` enum.

## Workaround

The task is about a hash table: for each length k it counts every sequence
of k bases in a table, and then prints the whole table for k = 1 and 2 and
looks up one key for each of the other five lengths. This program does
less. For k = 1 and 2 its named counters are the whole table. For the
other lengths it counts only the one key the task looks up, so it never
holds the table, and it is not a k-nucleotide program in the site's sense.

Two stages are missing.

- A sliding window. The program keeps the last bases in its fold state
  by hand. With `windows(k)` (#502, S4) each item would be the last k
  bases.
- A count per key. With `fold_by` (#502, S2) the stream for one length
  would be `bases.windows(2).map(encode).fold_by(code, zero, count_one,
  keys=16)`, which is the task's table, and the analyzer could report its
  16 states. For k = 12 and 18 the number of keys is bounded by the input,
  not by 4^k, so `keys=` would have to name the input size.

The task makes seven passes, one for each length. A program here has one
stream that ends in `.return`, so the one fold does the work of all seven.

The counters are 25 named fields because a `struct` field cannot be an
array ([#499](https://github.com/DominicBurkart/marigold/issues/499), E8).

## Departures from the task

- The program counts five keys where the task fills a hash table for each
  length, as above.
- The task makes seven passes; the program makes one.
- The task sorts the tables for k = 1 and 2 by count and prints
  percentages. The test does both from the returned counts.
- The task reads a FASTA file and takes the third sequence out of it. The
  program reads a CSV file that holds that sequence: see "Instance".

## Instance

`three.csv` has one column, `code`, and 25,000 rows, each one of `a`, `c`,
`g` and `t`. It is the third sequence that the fasta task generates for
N = 5000. The generator in `tests/common/mod.rs` writes it, stepping the
random number generator once per base; it does not use the `fasta` program
of this directory. The task reads a FASTA file and takes the third
sequence out of it. `read_file` reads CSV only, so that step is done by
the generator.

The file contains no letter but those four. A row with another letter does
not parse as a `Nucleotide`, and `ok_or_panic` stops the program.

## Tests

`tests/k_nucleotide.rs`, built with the `io` feature.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in `tests/common/mod.rs` writes.
- The oracle cuts every substring of each length out of the sequence as
  text and counts them in a `HashMap`, which is the task's method.
  `counts_of_the_instance_match_tables_of_every_substring` compares all 25
  counters on the instance, and
  `matches_substring_tables_on_random_sequences` on random sequences with
  the given sequences planted in them, from a fixed seed, through `run_in`.
- `report_for_the_published_input_has_the_digest_of_the_published_output`
  runs the program on the third sequence for N = 1000, which is the input
  the site publishes, formats the counts as the task prints them, and
  compares the length, 242 bytes, and the SHA-256 digest with those of the
  output the site publishes
  (<https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/knucleotide-output.txt>).
  The digest was computed from that file on 2026-12-25. Neither file is in
  the repository.
- `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `a_target_one_base_short_or_one_base_wrong_is_not_counted`,
  `overlapping_occurrences_are_all_counted` and
  `short_inputs_count_no_window_they_cannot_fill` are cases worked by hand.
- `a_window_matches_only_once_enough_bases_were_seen` calls `ends_with` on
  a state that has seen fewer bases than the window. An empty window reads
  as a run of `a`, and none of the five sequences starts with `a`, so no input
  file can expose a missing check; only this direct call does. It also
  asks for four `a` after three, which a check against the shorter of the
  window and 3 would pass.
- `window_keeps_the_last_thirty_two_bases` rolls 34 and then 36 bases and
  reads the oldest bases left in the window.
- `reads_n_bases_and_returns_one_record_in_linear_time` asserts the
  analyzer's counts and classes.

## Bench

`k_nucleotide` in `benchmarks_game_bench` pushes 25,000 bases per run. Local
Criterion median on 2026-12-25: 2.91 ms per run, 116 ns per base (`cargo
bench -p benchmarks_game --bench benchmarks_game_bench --features tokio,io`,
AMD Ryzen AI 7 350). The machine was running other jobs at a load average of
about 16, so read this as an upper bound. Most of the time is probably CSV
parsing; it was not profiled. This is not a Benchmarks Game measurement: the
site measures a hash table over 125,000,000 bases on its own machine.

## Mutants

Each of the 15 mutants was applied to the program, run with the command
below under `timeout 120` and restored by writing the file again. Every run
rebuilt the crate. Run on 2026-12-25. All were killed, on a suite whose
random tests have fixed seeds. After each killed mutant are the tests that
failed.

```sh
timeout 120 cargo test -p benchmarks_game --all-features --no-fail-fast \
    --test k_nucleotide
```

- codes of c and g swapped:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `overlapping_occurrences_are_all_counted`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`,
  `short_inputs_count_no_window_they_cannot_fill`
- pairs counted from the first base:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `overlapping_occurrences_are_all_counted`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`,
  `short_inputs_count_no_window_they_cannot_fill`
- a window matches before it is full:
  `a_window_matches_only_once_enough_bases_were_seen`
- one target misspelt:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`
- a counted as t:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `overlapping_occurrences_are_all_counted`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`,
  `short_inputs_count_no_window_they_cannot_fill`
- cg counted as gc:
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`
- target spelt one bit per base:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `a_target_one_base_short_or_one_base_wrong_is_not_counted`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `overlapping_occurrences_are_all_counted`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`,
  `window_keeps_the_last_thirty_two_bases`
- a base counts twice in `seen`:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `a_window_matches_only_once_enough_bases_were_seen`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `overlapping_occurrences_are_all_counted`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`,
  `short_inputs_count_no_window_they_cannot_fill`,
  `window_keeps_the_last_thirty_two_bases`
- mask of one bit per base:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `a_target_one_base_short_or_one_base_wrong_is_not_counted`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `overlapping_occurrences_are_all_counted`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`,
  `short_inputs_count_no_window_they_cannot_fill`,
  `window_keeps_the_last_thirty_two_bases`
- `ok()` in place of `ok_or_panic()`:
  `reads_n_bases_and_returns_one_record_in_linear_time`
- longest target not counted:
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `window_keeps_the_last_thirty_two_bases`
- pairs counted from the third base:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `overlapping_occurrences_are_all_counted`,
  `report_for_the_published_input_has_the_digest_of_the_published_output`,
  `short_inputs_count_no_window_they_cannot_fill`
- window masked to 17 bases:
  `a_sequence_that_is_the_longest_target_counts_each_target_once`,
  `a_target_one_base_short_or_one_base_wrong_is_not_counted`,
  `counts_of_the_instance_match_tables_of_every_substring`,
  `matches_substring_tables_on_random_sequences`,
  `window_keeps_the_last_thirty_two_bases`
- window masked to 18 bases:
  `window_keeps_the_last_thirty_two_bases`
- `seen >= bases.min(3)`:
  `a_window_matches_only_once_enough_bases_were_seen`

The window is not masked to 18 bases, because no test could observe such a
mask; adding one, to 18 or to 17 bases, is killed. `seen >= bases.min(3)`
is equivalent for the five sequences the program counts and is killed only
by the direct call of `ends_with`: see "Tests".

## Missing abstractions

- `windows` and `fold_by`, as above
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S4 and
  S2).
- Array fields
  ([#499](https://github.com/DominicBurkart/marigold/issues/499), E8).
- `read_file` reads CSV only. A format that reads lines of text is listed
  in #502 under "Not proposed".
