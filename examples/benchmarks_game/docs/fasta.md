# fasta

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S1 (`scan`)
  and S6 (`chain`) would remove most of it: see "Workaround".
- Source: the Benchmarks Game task
  [fasta](https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/fasta.html),
  section "How to implement". See also
  [FASTA format](https://en.wikipedia.org/wiki/FASTA_format) and
  [Linear congruential generator](https://en.wikipedia.org/wiki/Linear_congruential_generator).
- Computes: three DNA sequences for N = 1000. The first is 2N bases taken
  cyclically from a fixed sequence of 287. The second is 3N bases
  drawn at random from 15 codes with given probabilities, and the third is
  5N bases drawn from 4 codes. One generator of random numbers serves both
  draws, the third sequence continuing where the second stopped.
- Output: one `Base` per base, 10N in all, with the number of its sequence,
  its position in that sequence and its letter as a byte.
- Canonical: 10N bases, each chosen by a search of at most m cumulative
  probabilities, so O(N * m) time and O(1) space. m is 15 or 4.
- Analyzer: 10,000 items, as it should be. Time class `O(1)`, because the
  range is a literal
  ([#415](https://github.com/DominicBurkart/marigold/issues/415)). The
  search of the table and the jump of the generator are loops in
  functions, which the analyzer does not count
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)).

## Program

```text
range(0, 10000)
    .map(base_at)
    .return
```

One item is one base. `base_at` decides from the index which sequence the
base belongs to. For the first sequence it reads the fixed sequence at the
position modulo 287. For the other two it asks `seed_after` for the
generator's seed at that base and passes it to `select`.

The generator is the one the description gives: the next seed is the seed
times 3877 plus 29573, modulo 139968, starting from 42. A base uses the
seed after its own step, divided by the modulus, as a number from 0 up to
but not including 1. `select` adds up the probabilities of the codes in
order and returns the first code whose running sum is above that number.

## Workaround

The task says to step the generator once for each base and not to
precompute its numbers. That is a state carried from one item to the next,
with one output per item, and no stage does it: `fold` carries a state but
returns only the last one. So the program computes the seed of base i
directly. One step is a multiplication and an addition modulo a constant,
and two such steps composed are again one multiplication and one
addition; the function `then` composes two. `seed_after` builds the step
for any distance by squaring, in at most 13 rounds for the distances
here. The seeds are exact integers, so
the output is the same as stepping, base for base. The method is not the
task's.

With `scan` (#502, S1) the stream would carry the seed. For one random
sequence:

```text
range(0, 3000).scan(first_seed, step).map(select_ambiguity_code).return
```

Joining the three sequences in order then needs `chain` (#502, S6), and
the third sequence would start from the seed the second ended with, which
`chain` alone does not hand over. The program would keep an offset of 3N
steps for that, as it does now.

## Departures from the task

- The jump, above.
- The task writes FASTA text: a header line for each sequence, then lines
  of 60 letters. The program returns bases. The test adds the headers and
  cuts the lines. `chunks(60)` (#502, S3) would cut the lines in the
  stream. A last line that is short would have to be padded and the
  padding removed by the reader, because a chunk has a fixed size.

## Constants

The generator's four constants are on the description page. The fixed
sequence of 287 bases, the two tables of probabilities and the three header
lines are not: they are those of the site's fasta programs. They were
written from memory. No program page was opened to copy or to compare
them, so what validates them is the published output alone:

- The fixed sequence and the three headers are proven exactly. The
  published file contains the headers and six full copies of the
  sequence, and the formatted run has that file's length and SHA-256 digest.
- The table of 15 ambiguity codes has two decimals per entry and is
  proven to the second, except its last entry. `published_digest_fixes_the_ambiguity_table_to_its_last_digit`
  changes one probability at a time by 0.01 in the test's own copy of the
  computation, and each change in the first 14 gives other bases. The
  fifteenth probability is never read as a boundary, so any value passes.
- The table of 4 human frequencies is proven to three decimals only.
  `published_digest_fixes_three_digits_of_the_human_table_and_not_its_last_seven`
  shows that a change of 0.001 in any of the first three entries gives
  other bases, and that a change of 0.000001 or less does not: the 5,000
  draws at N = 1000 do not land that close to a boundary. Changes in the
  fourth and fifth decimals were not pinned; some are noticed and some are
  not. The fourth entry is never read as a boundary. So decimals four to
  thirteen of those entries, and the fourth entry, are UNVERIFIED.
- Agreement of any of these with the site's program pages is UNVERIFIED.
  Someone allowed to read those pages should compare the two tables once;
  see "Program pages" in the README.

The unpublished research notes for #503 name
[fasta C gcc #1](https://benchmarksgame-team.pages.debian.net/benchmarksgame/program/fasta-gcc-1.html),
by Paul Hsieh, as a page that has them; that address and credit are
UNVERIFIED here. The site's programs are under its Revised BSD licence,
which is in `LICENSE-BSD-3-Clause` in this directory. No code is taken
from them. The sequence and the tables are in `programs/fasta.marigold`;
the test suite has its own copy, and the headers, in
`tests/common/mod.rs`.

## Instance

The bases are generated by the stream. There is no input file. N = 1000 is
the size for which the site publishes an output file, and it gives exactly
10,000 items.

## Tests

`tests/fasta.rs`.

- `run_formatted_as_fasta_has_the_digest_of_the_published_file` formats the
  run as FASTA text and compares its length, 10,245 bytes, and its SHA-256
  digest with those of the file the site publishes for N = 1000
  (<https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/fasta-output.txt>).
  The digest was computed from that file on 2026-12-25. The file is not in
  the repository.
- The second oracle is the task's own method, in `tests/common/mod.rs`: a
  generator stepped once per base, and a binary search of the cumulative
  probabilities where the program searches in order.
  `run_matches_a_generator_stepped_once_per_base` compares all three
  sequences.
- `jumping_ahead_gives_the_seed_that_stepping_gives` checks `seed_after`
  against stepping for every distance up to 20,000, with the first step
  worked by hand, and `jump_matches_stepping_at_random_distances` for
  random distances up to 200,000.
- `composing_two_steps_applies_the_first_then_the_second` works `then` by
  hand, including a case that needs the modulus.
- `selection_walks_the_cumulative_probabilities` checks `select` at the
  edges of each code's share, where the number equals a running sum, and
  when the probabilities sum to less than 1.
- `sequences_start_and_end_where_the_sizes_say` and
  `third_sequence_continues_the_generator_of_the_second` cover the three
  ranges of the index.
- `constants_are_the_documented_ones` holds every constant of the program
  to the test suite's own copy.
- `base_count_is_exact_but_classes_are_constant_and_the_jump_and_table_search_are_not_counted_gap_issues_415_416`
  pins the analyzer's report: the counts, the constant classes (#415), and
  an exact time of `O(1)`, one unit for the one stage, whatever the length
  of the jump or the size of the table (#416).
- The two `published_digest_fixes_...` tests are described under
  "Constants".

## Bench

`fasta` in `benchmarks_game_bench` pushes 10,000 bases per run. Local
Criterion median on 2026-12-25: 1.13 ms per run, 113 ns per base (`cargo
bench -p benchmarks_game --bench benchmarks_game_bench --features tokio,io`,
AMD Ryzen AI 7 350). The machine was running other jobs at a load average of
about 16, so read this as an upper bound. This is not a Benchmarks Game
measurement: the site measures N = 25,000,000 on its own machine.

## Mutants

Each of the 16 mutants was applied to the program, run with the command
below under `timeout 120` and restored by writing the file again. Every run
rebuilt the crate. Run on 2026-12-25. All were killed, on a suite whose
random tests have fixed seeds. After each killed mutant are the tests that
failed.

```sh
timeout 120 cargo test -p benchmarks_game --all-features --no-fail-fast \
    --test fasta
```

- multiplier 3878: `constants_are_the_documented_ones`,
  `jump_matches_stepping_at_random_distances`,
  `jumping_ahead_gives_the_seed_that_stepping_gives`,
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `third_sequence_continues_the_generator_of_the_second`
- increment 29574: `constants_are_the_documented_ones`,
  `jump_matches_stepping_at_random_distances`,
  `jumping_ahead_gives_the_seed_that_stepping_gives`,
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `third_sequence_continues_the_generator_of_the_second`
- composition applies the second step first:
  `composing_two_steps_applies_the_first_then_the_second`
- second sequence uses the seed before the step:
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `third_sequence_continues_the_generator_of_the_second`
- third sequence restarts the generator:
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `third_sequence_continues_the_generator_of_the_second`
- selection `<=`: `selection_walks_the_cumulative_probabilities`
- fallback is the first code: `selection_walks_the_cumulative_probabilities`
- repeat length 286:
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `sequences_start_and_end_where_the_sizes_say`
- third sequence starts at 4n:
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `sequences_start_and_end_where_the_sizes_say`,
  `third_sequence_continues_the_generator_of_the_second`
- jump uses the clear bits: `jump_matches_stepping_at_random_distances`,
  `jumping_ahead_gives_the_seed_that_stepping_gives`,
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `third_sequence_continues_the_generator_of_the_second`
- two probabilities swapped: `constants_are_the_documented_ones`,
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`
- first seed 43: `constants_are_the_documented_ones`,
  `jump_matches_stepping_at_random_distances`,
  `jumping_ahead_gives_the_seed_that_stepping_gives`,
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `third_sequence_continues_the_generator_of_the_second`
- `range(0, 9999)`:
  `base_count_is_exact_but_classes_are_constant_and_the_jump_and_table_search_are_not_counted_gap_issues_415_416`,
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`
- one base of the repeated sequence changed:
  `constants_are_the_documented_ones`,
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`
- fraction divides by the modulus less 1:
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`
- modulus 139967:
  `composing_two_steps_applies_the_first_then_the_second`,
  `constants_are_the_documented_ones`,
  `jump_matches_stepping_at_random_distances`,
  `jumping_ahead_gives_the_seed_that_stepping_gives`,
  `run_formatted_as_fasta_has_the_digest_of_the_published_file`,
  `run_matches_a_generator_stepped_once_per_base`,
  `third_sequence_continues_the_generator_of_the_second`

## Missing abstractions

- `scan`, as above
  ([#502](https://github.com/DominicBurkart/marigold/issues/502), S1).
- `chain` and `chunks`, as above (#502, S6 and S3).
- `fold_each`
  ([#499](https://github.com/DominicBurkart/marigold/issues/499), E4) would
  let the table of codes and probabilities be a second stream, and make the
  search of it a cost the analyzer sees.
