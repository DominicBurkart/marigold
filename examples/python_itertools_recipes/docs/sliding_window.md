# sliding_window

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. `windows(3)`, [#502][i502] S4, removes it.
- Recipe: `sliding_window`, under the heading "Data pipelines" of the
  [Itertools Recipes][recipes] code block.
- Computes: every run of three consecutive readings of
  `programs/sliding_window/readings.csv`.
- Output: one `[i64; 3]` per window, in file order.
- Canonical: n - w + 1 windows of width w, time O(n * w), space O(w).
- Analyzer, with the input bound to `n`: `C($n, 3)` candidates, time
  `O(C(n,3))`, space `O(n)`. All three differ from canonical, and the
  analyzer is right about the program: the difference is the workaround.

## Program

```text
read_file("readings.csv", csv, struct=Reading)
    .ok_or_panic()
    .combinations(3)
    .filter(is_contiguous)
    .map(values)
    .return
```

## The workaround

Marigold has no stage that looks at neighbouring items. The closest form
that keeps the work in the stream enumerates every 3-subset of the rows and
keeps those whose positions are consecutive. For the 50 rows of the
instance that is 19,600 candidates for 48 windows.

Two things stand in for the missing stage:

- `combinations(3)` followed by `filter(is_contiguous)`, in place of
  `windows(3)` ([#502][i502] S4).
- The `position` column in the data, in place of `enumerate`
  ([#499][i499] E7). With `windows` it is not needed at all.

With S4 the program is `read_file(..).ok_or_panic().windows(3).map(values)`
and holds three items. Its instance would then need 10,000 rows to push
10,000 items, so the two forms cannot share an instance.

The program relies on `combinations` keeping file order inside a candidate
and emitting candidates in lexicographic order. The tests would fail if
either changed.

The width is a literal, as in the recipe's example, and the recipe's
arbitrary item type is an integer here.

## Instance

`readings.csv` has the columns `position` and `value`, and 50 rows drawn
from -1000 to 1000 with seed 8 by `generated_values` in
`tests/sliding_window.rs`. The test helper that reads the file asserts that
`position` is the row number from 0.

## Tests

`tests/sliding_window.rs`, built with the `io` feature.

- The oracle is the standard library's `windows(3)` on a vector.
- `emits_every_window_of_three_readings_of_the_instance` compares the
  program with the oracle on the instance, order included.
- `example_quoted_from_the_python_documentation` runs the program on the
  example in the recipe's code block, `sliding_window('ABCDEFG', 3) → ABC
  BCD CDE DEF EFG` (quoted from the Python documentation).
- `matches_slice_windows_on_random_files` runs the program on random files
  of 0 to 12 rows with `run_in`.
- `emits_nothing_for_an_empty_file` runs it on a file that holds only the
  header.
- `checks_every_triple_to_find_the_consecutive_ones_gap_issue_502` pins
  what the analyzer reports.

## Bench

`sliding_window` in `python_itertools_recipes_bench` pushes 19,600 candidates
per run. Local Criterion median on 2026-12-24: 0.37 ms per run, 19 ns per
candidate (`cargo bench -p python_itertools_recipes --bench
python_itertools_recipes_bench --features tokio,io`, AMD Ryzen AI 7 350, load
average about 20 from other jobs, so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test sliding_window --no-fail-fast`
and reverted. All were killed.

- `candidate[0].position + 1` changed to `candidate[0].position + 2`: killed by
  `emits_every_window_of_three_readings_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_slice_windows_on_random_files`.
- `&&` changed to `||`: killed by
  `emits_every_window_of_three_readings_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_slice_windows_on_random_files`.
- `combinations(3)` changed to `permutations(3)`: killed by
  `checks_every_triple_to_find_the_consecutive_ones_gap_issue_502`.
- `reading.value)` changed to `reading.value + 1)`: killed by
  `emits_every_window_of_three_readings_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_slice_windows_on_random_files`.
- `.filter(is_contiguous)` removed: killed by
  `checks_every_triple_to_find_the_consecutive_ones_gap_issue_502`,
  `emits_every_window_of_three_readings_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_slice_windows_on_random_files`.
- `candidate[2].position == candidate[1].position + 1` changed to
  `candidate[2].position == candidate[0].position + 3`: killed by
  `emits_every_window_of_three_readings_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_slice_windows_on_random_files`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
