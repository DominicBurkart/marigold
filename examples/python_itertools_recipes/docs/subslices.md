# subslices

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. The program emits the bounds of each subslice and
  never meets a sequence. `fold_each`, [#499][i499] E4, would let each
  pair of bounds fold over a sequence. Emitting the slices themselves
  stays out; see "The workaround".
- Recipe: `subslices`, under the heading "Data pipelines" of the
  [Itertools Recipes][recipes] code block.
- Computes: the bounds `start < stop` of every stretch of one or more
  neighbouring items in a sequence of 150. There is no sequence: only its
  length is in the program.
- Output: one `Subslice` per subslice, with `start` included and `stop`
  excluded, ordered by `start` and then by `stop`.
- Canonical: C(n + 1, 2) = n(n + 1)/2 subslices of a sequence of n, time
  O(n^2), space O(n).
- Analyzer: the counts are exact, 151 boundaries and 11,325 pairs. Every
  class is `O(1)`, because the source is a constant `range`
  ([#415][i415]).

## Program

```text
range(0, =150).combinations(2).map(to_subslice).return
```

This is the recipe's own construction: every pair of the n + 1 slice
boundaries, in order, is one subslice.

## The workaround

The recipe then cuts the sequence at each pair of bounds and emits the
slices. The program stops at the bounds, which is a narrower scope, for
two reasons:

- A function sees one item and nothing else, so a pair of bounds cannot
  reach a second stream that holds the sequence. `fold_each`
  ([#499][i499] E4) would fold each pair of bounds over the rows of that
  stream.
- A slice has no fixed size, and a stream item must have one. Even with
  E4 the output would be a summary of fixed size for each slice (a sum, a
  maximum), not the slice. [#502][i502] lists values that are not
  fixed-size under "Not proposed", so that part stays.

One other difference from the recipe:

- The length 150 is a literal. A named size on `range` ([#499][i499] E10)
  would let the analyzer report `C($n, 2)`.

## Instance

The instance is the literal in `range(0, =150)`. There is no data file.

## Tests

`tests/subslices.rs`.

- The oracle is two nested loops over `start` and `stop`.
- `emits_every_subslice_of_a_sequence_of_150` compares the program with
  the oracle, order included.
- `example_quoted_from_the_python_documentation` takes the bounds the
  program emits whose `stop` is at most 4, which are the subslices of a
  sequence of 4 in the same order, cuts `ABCD` at them and compares the
  result with the example in the recipe's code block, `subslices('ABCD') →
  A AB ABC ABCD B BC BCD C CD D` (quoted from the Python documentation).
- `emitted_bounds_cut_the_windows_of_every_length` does the same for
  random sequences of 0 to 12 items, against the windows of every length
  that Rust's `slice::windows` returns.
- `candidate_count_is_exact_but_classes_are_constant_gap_issue_415` pins
  the counts and the classes.

## Bench

`subslices` in `python_itertools_recipes_bench` pushes 11,325 pairs of bounds
per run. Local Criterion median on 2026-12-24: 1.03 ms per run, 91 ns per pair
(`cargo bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 20 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test subslices --no-fail-fast` and
reverted. All were killed.

- `combinations(2)` changed to `permutations(2)`: killed by
  `candidate_count_is_exact_but_classes_are_constant_gap_issue_415`,
  `emits_every_subslice_of_a_sequence_of_150`,
  `emitted_bounds_cut_the_windows_of_every_length`,
  `example_quoted_from_the_python_documentation`.
- `range(0, =150)` changed to `range(0, 150)`: killed by
  `candidate_count_is_exact_but_classes_are_constant_gap_issue_415`,
  `emits_every_subslice_of_a_sequence_of_150`.
- `start: bounds[0]` changed to `start: bounds[1]`: killed by
  `emits_every_subslice_of_a_sequence_of_150`,
  `emitted_bounds_cut_the_windows_of_every_length`,
  `example_quoted_from_the_python_documentation`.
- `stop: bounds[1] as u32` changed to `stop: bounds[1] as u32 + 1`: killed by
  `emits_every_subslice_of_a_sequence_of_150`,
  `emitted_bounds_cut_the_windows_of_every_length`,
  `example_quoted_from_the_python_documentation`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i415]: https://github.com/DominicBurkart/marigold/issues/415
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
