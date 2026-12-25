# first_true

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: program.
- Recipe: `first_true`, under the heading "Basic one liners" of the
  [Itertools Recipes][recipes] code block.
- Computes: the first reading in `programs/first_true/readings.csv` whose
  value is above 990.
- Output: one `First`. `found` says whether any reading matched and
  `value` is the first match, or 0 when there is none.
- Canonical: time O(p), where p is the position of the first match, so O(n)
  in the worst case; space O(1).
- Analyzer, with the input bound to `n`: `$n` items in, 0 to `$n` after
  the filter, 1 after the fold, time `O(n)`, space `O(1)`. That is the
  worst case. The program also does the worst case's work on every input:
  it cannot stop at the match ([#429][i429]).

## Program

```text
read_file("readings.csv", csv, struct=Reading)
    .ok_or_panic()
    .filter(is_large)
    .fold(nothing_found, keep_first)
    .return
```

The recipe filters by the predicate and takes the next item, or a default
when there is none. `filter(is_large)` is the same filter. `keep_first` is
one fold step that keeps the first reading it is given and ignores the rest.
It relies on a fold receiving rows in file order.

Differences from the recipe:

- The predicate is fixed in `is_large`.
- The recipe's default is the state `nothing_found` returns, so the
  program always emits one item.
- The recipe stops reading at the first match. A fold reads to the end.
  `take(1)` ([#499][i499] E5) would stop early.

## Instance

`readings.csv` has one column, `value`, and 20,000 rows, written with seed
4 by `generated_values` in `tests/first_true.rs`. The first 15,000 rows are
drawn from 0 to 990 and cannot match; the rest are drawn from 0 to 999. The
first match is at row 15,033 and 35 rows match.

## Tests

`tests/first_true.rs`, built with the `io` feature.

- The oracle searches a vector for the position of the first match and
  reads the value at that position.
- `finds_the_first_large_reading_of_the_instance` compares the program
  with the oracle on the instance, and checks that the first and the last
  match have different values.
- `first_match_of_the_instance_is_past_the_quiet_rows` checks the
  instance's shape.
- `matches_a_position_search_on_random_files` runs the program on random
  files of 0 to 12 rows with `run_in`, including files with no match.
- `finds_nothing_in_an_empty_file` runs it on a file that holds only the
  header.
- `scans_all_n_readings_whatever_the_position_of_the_match_gap_issue_429`
  pins the counts and classes above.

The recipe's code block gives no example for `first_true`, so no value is
quoted.

## Bench

`first_true` in `python_itertools_recipes_bench` pushes 20,000 readings per run.
Local Criterion median on 2026-12-24: 1.79 ms per run, 89 ns per reading (`cargo
bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 20 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test first_true --no-fail-fast` and
reverted. All were killed.

- `> 990` changed to `>= 990`: killed by
  `finds_the_first_large_reading_of_the_instance`,
  `matches_a_position_search_on_random_files`.
- `if first.found` changed to `if !first.found`: killed by
  `finds_the_first_large_reading_of_the_instance`,
  `matches_a_position_search_on_random_files`.
- `if first.found` changed to `if false`: killed by
  `finds_the_first_large_reading_of_the_instance`,
  `matches_a_position_search_on_random_files`.
- `found: true` changed to `found: false`: killed by
  `finds_the_first_large_reading_of_the_instance`,
  `matches_a_position_search_on_random_files`.
- `.filter(is_large)` removed: killed by
  `finds_the_first_large_reading_of_the_instance`,
  `matches_a_position_search_on_random_files`,
  `scans_all_n_readings_whatever_the_position_of_the_match_gap_issue_429`.
- `First { found: false, value: 0 }` changed to `First { found: false, value: -1
  }`: killed by `finds_nothing_in_an_empty_file`,
  `matches_a_position_search_on_random_files`.

## Missing abstractions

- A stream cannot stop on a condition in the data ([#429][i429]; `take`,
  [#499][i499] E5).
- `filter(is_large).keep_first_n(1, earliest)` over a position column does
  not build after `read_file` ([#504][i504]); see `docs/tail.md`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i429]: https://github.com/DominicBurkart/marigold/issues/429
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i504]: https://github.com/DominicBurkart/marigold/issues/504
