# tail

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. The program returns one struct with a field per
  kept reading, where the recipe emits k items. Array fields,
  [#499][i499] E8, and `flatten`, [#502][i502] S5, remove it.
- Recipe: `tail`, under the heading "Basic one liners" of the
  [Itertools Recipes][recipes] code block.
- Computes: the last three readings of `programs/tail/readings.csv`.
- Output: one `Tail`: the number of readings kept (fewer than three for a
  shorter file) and the last three values in arrival order. Slots that were
  never filled hold 0.
- Canonical: n items in, time O(n), space O(k) for the last k items.
- Analyzer, with the input bound to `n`: `$n` items in, 1 out, time
  `O(n)`. Space is reported as `O(1)`, exact `O(2)`: the three held values
  do not appear ([#501][i501]).

## Program

```text
read_file("readings.csv", csv, struct=Reading)
    .ok_or_panic()
    .fold(empty, push)
    .return
```

The recipe keeps a buffer of at most k items and returns what is left in it
when the input ends. The fold does the same: its state is that buffer, and
`push` shifts one reading in.

## The workaround

Two things narrow the scope:

- k is fixed at 3 by the field names of `Tail`. A struct field cannot be
  an array ([#499][i499] E8), so each slot is a field, and another k means
  another struct and another `push`.
- The recipe emits the k items one by one. The fold emits its state as one
  item, with a `length` field to say how many slots are real. Turning it
  into k items needs `flatten` ([#502][i502] S5).

`keep_first_n(3, latest)` over a position column would emit three items,
latest first. It does not build after `read_file` ([#504][i504]): see
"Missing abstractions".

## Instance

`readings.csv` has one column, `value`, and 20,000 rows drawn from -1000
to 1000 with seed 3 by `generated_values` in `tests/tail.rs`. Its last
three values differ from each other.

## Tests

`tests/tail.rs`, built with the `io` feature.

- The oracle reads the whole file into a vector and slices off its last
  three elements.
- `keeps_the_last_three_readings_of_the_instance` compares the program
  with the oracle on the instance.
- `example_quoted_from_the_python_documentation` runs the program on the
  example in the recipe's code block, `tail(3, 'ABCDEFG') → E F G` (quoted
  from the Python documentation).
- `matches_slicing_on_random_files` runs the program on random files of 0
  to 8 rows with `run_in`.
- `keeps_nothing_of_an_empty_file` runs it on a file that holds only the
  header.
- `analyzer_reports_linear_time_and_one_item` asserts the counts and the
  time class.
- `space_for_k_kept_readings_is_reported_as_constant_gap_issue_501` pins
  the space class and the exact space.

## Bench

`tail` in `python_itertools_recipes_bench` pushes 20,000 readings per run. Local
Criterion median on 2026-12-24: 3.27 ms per run, 164 ns per reading (`cargo
bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 20 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test tail --no-fail-fast` and
reverted. All were killed.

- `.min(3)` changed to `.min(2)`: killed by
  `example_quoted_from_the_python_documentation`,
  `keeps_the_last_three_readings_of_the_instance`,
  `matches_slicing_on_random_files`.
- `third_last: tail.second_last` changed to `third_last: tail.last`: killed by
  `example_quoted_from_the_python_documentation`,
  `keeps_the_last_three_readings_of_the_instance`,
  `matches_slicing_on_random_files`.
- `second_last: tail.last` changed to `second_last: tail.second_last`: killed by
  `example_quoted_from_the_python_documentation`,
  `keeps_the_last_three_readings_of_the_instance`,
  `matches_slicing_on_random_files`.
- `last: reading.value` changed to `last: tail.last`: killed by
  `example_quoted_from_the_python_documentation`,
  `keeps_the_last_three_readings_of_the_instance`,
  `matches_slicing_on_random_files`.
- `tail.length + 1` changed to `tail.length + 2`: killed by
  `matches_slicing_on_random_files`.
- `Tail { length: 0, third_last: 0,` changed to `Tail { length: 0, third_last:
  7,`: killed by `keeps_nothing_of_an_empty_file`,
  `matches_slicing_on_random_files`.

## Missing abstractions

- A bound on space that is set by a literal or a type and not by the input
  size cannot be reported ([#501][i501]).
- `keep_first_n` cannot directly follow `read_file`. The generated Rust
  does not compile, with any runtime feature: `keep_first_n` requires a
  stream that is `Sync`, and the stream of CSV records is not. It builds
  after `combinations` or `permutations`, which collect their input
  ([#504][i504]).

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i501]: https://github.com/DominicBurkart/marigold/issues/501
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[i504]: https://github.com/DominicBurkart/marigold/issues/504
