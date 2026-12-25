# quantify

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: program.
- Recipe: `quantify`, under the heading "Basic one liners" of the
  [Itertools Recipes][recipes] code block.
- Computes: how many readings in `programs/quantify/readings.csv` have a
  value above zero. The recipe counts the items for which a predicate is
  true by summing the predicate's results; the program does the same with
  `map` and `fold`.
- Output: one `u64`.
- Canonical: n items in, time O(n), space O(1).
- Analyzer, with the input bound to `n`: `$n` items at every stage before
  the fold and 1 after it, time `O(n)`, space `O(1)`. It matches.

## Program

```text
read_file("readings.csv", csv, struct=Reading)
    .ok_or_panic()
    .map(one_if_positive)
    .fold(0, add)
    .return
```

`one_if_positive` turns one reading into 1 or 0 and `add` is one fold step.

The recipe takes any predicate. The program fixes it in `one_if_positive`,
because a stage takes a function name and a program has no parameters.

## Instance

`readings.csv` has one column, `value`, and 20,000 rows drawn from -1000
to 1000 with seed 1 by `generated_values` in `tests/quantify.rs`.

## Tests

`tests/quantify.rs`, built with the `io` feature.

- The oracle sorts the values and subtracts the position of the first
  positive one from the length.
- `counts_the_positive_readings_of_the_instance` compares the program with
  the oracle on the instance.
- `matches_sorting_on_random_files` writes random files of 0 to 40 rows,
  zeros included, and runs the program on each with `run_in`.
- `counts_nothing_in_an_empty_file` runs it on a file that holds only the
  header.
- `analyzer_reports_linear_time_and_constant_space` asserts the canonical
  figures above.

The recipe's code block gives no example for `quantify`, so no value is
quoted.

## Bench

`quantify` in `python_itertools_recipes_bench` pushes 20,000 readings per run.
Local Criterion median on 2026-12-24: 1.77 ms per run, 89 ns per reading (`cargo
bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 20 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test quantify --no-fail-fast` and
reverted. All were killed.

- `> 0` changed to `>= 0`: killed by
  `counts_the_positive_readings_of_the_instance`,
  `matches_sorting_on_random_files`.
- `> 0` changed to `< 0`: killed by
  `counts_the_positive_readings_of_the_instance`,
  `matches_sorting_on_random_files`.
- `total + flag` changed to `total + 1`: killed by
  `counts_the_positive_readings_of_the_instance`,
  `matches_sorting_on_random_files`.
- `ok_or_panic()` changed to `ok()`: killed by
  `analyzer_reports_linear_time_and_constant_space`.
- `reading.value > 0` changed to `reading.value > 0 && reading.value != 1000`:
  killed by `counts_the_positive_readings_of_the_instance`.
- `fold(0, add)` changed to `fold(18446744073709551615, add)`: killed by
  `counts_nothing_in_an_empty_file`,
  `counts_the_positive_readings_of_the_instance`,
  `matches_sorting_on_random_files`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
