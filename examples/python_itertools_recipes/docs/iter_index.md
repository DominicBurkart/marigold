# iter_index

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. The positions the program emits are a column of the
  data file. `enumerate`, [#499][i499] E7, removes it.
- Recipe: `iter_index`, under the heading "Data pipelines" of the
  [Itertools Recipes][recipes] code block.
- Computes: the positions at which the value 7 occurs in
  `programs/iter_index/readings.csv`, in ascending order.
- Output: one `u32` per occurrence.
- Canonical: n items in, at most n out, time O(n), space O(1).
- Analyzer, with the input bound to `n`: `$n` items in, 0 to `$n` after
  the filter, time `O(n)`, space `O(1)`. It matches.

## Program

```text
read_file("readings.csv", csv, struct=Reading)
    .ok_or_panic()
    .filter(is_target)
    .map(position)
    .return
```

## The workaround

The recipe counts positions itself. Marigold has no stage that numbers
items, so each row carries its position in a `position` column that the
generator writes, and the program copies that column out. The program
never checks it: on a file whose column is wrong, the output is wrong.
With `enumerate` ([#499][i499] E7) the file would hold values only and
the positions would come from the stream.

Other differences from the recipe:

- The value searched for is the constant in `target`, because a program has
  no scalar parameter. With [#499][i499] E4 a one-row second stream could
  carry it.
- The recipe's optional `start` and `stop` arguments are not implemented.

## Instance

`readings.csv` has the columns `position` and `value`, and 20,000 rows
with values drawn from 0 to 15 with seed 2 by `generated_values` in
`tests/iter_index.rs`. The generator then writes the target into the first
and the last row, so both ends of the file are checked. 1,250 rows hold the
target. The test helper that reads the file asserts that `position` is the
row number from 0.

## Tests

`tests/iter_index.rs`, built with the `io` feature.

- The oracle builds a table from each value to the list of its positions
  and looks the target up.
- `emits_the_positions_of_the_target_in_the_instance` compares the program
  with the oracle on the instance.
- `example_quoted_from_the_python_documentation` runs the program on the
  example in the recipe's code block, `iter_index('AABCADEAF', 'A') → 0 1 4
  7` (quoted from the Python documentation), with the letter A written as
  the target value.
- `matches_the_value_table_on_random_files` runs the program on random
  files of 0 to 40 rows with `run_in`.
- `emits_nothing_for_an_empty_file` runs it on a file that holds only the
  header.
- `analyzer_reports_linear_time_and_at_most_n_positions` asserts the
  canonical figures above.

## Bench

`iter_index` in `python_itertools_recipes_bench` pushes 20,000 readings per run.
Local Criterion median on 2026-12-25: 2.22 ms per run, 111 ns per reading
(`cargo bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 15 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test iter_index --no-fail-fast` and
reverted. All were killed. The first survived until the tests stopped
reading the target from the program.

- `7` in `target` changed to `8`: killed by
  `emits_the_positions_of_the_target_in_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_the_value_table_on_random_files`.
- `reading.value == target()` changed to `reading.value != target()`: killed by
  `emits_the_positions_of_the_target_in_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_the_value_table_on_random_files`.
- `reading.position` changed to `reading.position + 1`: killed by
  `emits_the_positions_of_the_target_in_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_the_value_table_on_random_files`.
- `.filter(is_target)` removed: killed by
  `analyzer_reports_linear_time_and_at_most_n_positions`,
  `emits_the_positions_of_the_target_in_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_the_value_table_on_random_files`.
- `ok_or_panic()` changed to `ok()`: killed by
  `analyzer_reports_linear_time_and_at_most_n_positions`.
- `reading.value == target()` changed to `reading.value == target() &&
  reading.position != 19999`: killed by
  `emits_the_positions_of_the_target_in_the_instance`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i499]: https://github.com/DominicBurkart/marigold/issues/499
