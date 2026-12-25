# unique_justseen

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. `scan`, [#502][i502] S1, removes it.
- Recipe: `unique_justseen`, under the heading "Data pipelines" of the
  [Itertools Recipes][recipes] code block.
- Computes: the readings of `programs/unique_justseen/readings.csv` that
  differ from the reading before them, and the first reading.
- Output: one `i64` per run of equal values, in file order.
- Canonical: n items in, at most n out, time O(n), space O(1).
- Analyzer, with the input bound to `n`: `$n^2` candidates, time
  `O(n^2)`, space `O(n)`. Both classes differ from canonical, and the
  analyzer is right about the program: the difference is the workaround.

## Program

```text
read_file("readings.csv", csv, struct=Reading)
    .ok_or_panic()
    .permutations_with_replacement(2)
    .filter(starts_a_run)
    .map(later_value)
    .return
```

## The workaround

The recipe remembers one item, the previous one. Marigold has no stage that
carries state from item to item and still emits per item: a `fold` emits
once, at the end. The closest form that keeps the work in the stream
enumerates every ordered pair of rows, a row with itself included, and
keeps two kinds of pair:

- a row followed by the next row, when their values differ: the later row
  starts a run;
- the first row paired with itself: it starts a run and has no row before
  it.

For the 120 rows of the instance that is 14,400 candidates for 81 runs.

What stands in for the missing stage:

- `permutations_with_replacement(2)` followed by `filter(starts_a_run)`, in
  place of `scan` ([#502][i502] S1) with a `filter_map`. `windows(2)`
  ([#502][i502] S4) would give the adjacent pairs in linear time, but not
  the first row.
- The `position` column in the data, in place of `enumerate`
  ([#499][i499] E7). With `scan` it is not needed at all.

The program relies on `permutations_with_replacement` keeping file order
inside a candidate and emitting candidates in lexicographic order. The
tests would fail if either changed.

The recipe's optional `key` function is not implemented: values are
compared directly.

## Instance

`readings.csv` has the columns `position` and `value`, and 120 rows drawn
from 0 to 3 with seed 9 by `generated_values` in
`tests/unique_justseen.rs`, so runs are short. The test helper that reads
the file asserts that `position` is the row number from 0.

## Tests

`tests/unique_justseen.rs`, built with the `io` feature.

- The oracle is the standard library's `dedup` on a vector.
- `emits_the_first_reading_of_each_run_of_the_instance` compares the
  program with the oracle on the instance, order included.
- `example_quoted_from_the_python_documentation` runs the program on the
  example in the recipe's code block, `unique_justseen('AAAABBBCCDAABBB') →
  A B C D A B` (quoted from the Python documentation).
- `matches_dedup_on_random_files` runs the program on random files of 0 to
  14 rows with `run_in`.
- `emits_nothing_for_an_empty_file` runs it on a file that holds only the
  header.
- `checks_every_ordered_pair_to_find_the_adjacent_ones_gap_issue_502` pins
  what the analyzer reports.

## Bench

`unique_justseen` in `python_itertools_recipes_bench` pushes 14,400 candidates
per run. Local Criterion median on 2026-12-24: 0.32 ms per run, 22 ns per
candidate (`cargo bench -p python_itertools_recipes --bench
python_itertools_recipes_bench --features tokio,io`, AMD Ryzen AI 7 350, load
average about 20 from other jobs, so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test unique_justseen --no-fail-fast`
and reverted. All were killed.

- `pair[1].value != pair[0].value` changed to `pair[1].value == pair[0].value`:
  killed by `emits_the_first_reading_of_each_run_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_dedup_on_random_files`.
- `pair[0].position + 1` changed to `pair[0].position + 2`: killed by
  `emits_the_first_reading_of_each_run_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_dedup_on_random_files`.
- `is_first_row || (` changed to `(`: killed by
  `emits_the_first_reading_of_each_run_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_dedup_on_random_files`.
- `pair[1].value` changed to `pair[0].value`: killed by
  `emits_the_first_reading_of_each_run_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_dedup_on_random_files`.
- `permutations_with_replacement(2)` changed to `permutations(2)`: killed by
  `checks_every_ordered_pair_to_find_the_adjacent_ones_gap_issue_502`,
  `emits_the_first_reading_of_each_run_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_dedup_on_random_files`.
- `permutations_with_replacement(2)` changed to `combinations(2)`: killed by
  `checks_every_ordered_pair_to_find_the_adjacent_ones_gap_issue_502`,
  `emits_the_first_reading_of_each_run_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_dedup_on_random_files`.
- `pair[1].position == 0 && pair[0].position == 0` changed to `pair[1].position
  == 0`: killed by `emits_the_first_reading_of_each_run_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_dedup_on_random_files`.
- `pair[1].position == 0 && pair[0].position == 0` changed to `pair[1].position
  == pair[0].position && pair[1].value == 0`: killed by
  `emits_the_first_reading_of_each_run_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_dedup_on_random_files`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
