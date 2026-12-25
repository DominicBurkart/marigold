# derangements

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: program.
- Recipe: `derangements`, under the heading "Data pipelines" of the
  [Itertools Recipes][recipes] code block. The source credits the algorithm
  to Stefan Pochmann.
- Computes: every arrangement of the items 0 to 7 in which no item is at the
  position of its own number.
- Output: one `[i32; 8]` per derangement, in lexicographic order.
- Canonical: n! candidates, of which D(n) pass, with D(n) = (n - 1)(D(n -
  1) + D(n - 2)); time O(n * n!); space O(n). Here 40,320 candidates and
  14,833 derangements.
- Analyzer: the counts are exact, 40,320 after `permutations(8)` and 0 to
  40,320 after the check. Every class is `O(1)`: the source is a constant
  `range` ([#415][i415]), and no factorial class exists ([#435][i435]).

## Program

```text
range(0, 8).permutations(8).filter_map(if_deranged).return
```

This is the recipe's method: generate every permutation and keep those in
which each item differs from the item originally at its position.
`is_derangement` checks one candidate; its loop runs over the eight
positions of that candidate, not over the stream.

Differences from the recipe:

- The recipe takes any items and an optional length `r`. The program
  arranges the numbers 0 to 7, and the length is the literal in
  `permutations(8)` and in the candidate type.
- The recipe compares items by identity, so equal items at different
  positions are distinct. The numbers here are all different.
- The check is a `filter_map` where a `filter` would do, because the
  build helper, `examples/collection_build`, cannot type a stream ending
  `permutations(8).filter(...)`. It reads the item type of a program from
  the function of its last `map`, `fold` or `filter_map`.

With `orderings()` ([#499][i499] E2) the candidates would come from a data
stream and their count would be symbolic.

## Instance

The instance is the literal in `range(0, 8)`. There is no data file.

## Tests

`tests/derangements.rs`.

- The oracle is a backtracking search that never places an item at its own
  position, so it builds no candidate that fails. A second oracle is the
  recurrence for D(n).
- `emits_the_derangements_of_eight_items` compares the program with the
  backtracking search, order included, and the count with the recurrence.
- `example_quoted_from_the_python_documentation` applies `is_derangement`
  to the 24 arrangements of four items and compares the result with the
  example in the recipe's code block, `derangements('ABCD') → BADC BCDA
  BDAC CADB CDAB CDBA DABC DCAB DCBA` (quoted from the Python
  documentation).
- `program_function_counts_match_the_recurrence_up_to_seven_items` does
  the same for 0 to 7 items against both oracles.
- `keeps_an_arrangement_only_when_no_item_is_in_its_place` checks
  `if_deranged` on random arrays, repeated items included.
- `factorial_candidate_count_is_exact_but_classes_are_constant_gap_issues_415_and_435`
  pins the counts and the classes.

## Bench

`derangements` in `python_itertools_recipes_bench` pushes 40,320 candidates per
run. Local Criterion median on 2026-12-24: 2.75 ms per run, 68 ns per candidate
(`cargo bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 20 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test derangements --no-fail-fast` and
reverted. All were killed.

- `*item != position` changed to `*item == position`: killed by
  `emits_the_derangements_of_eight_items`,
  `example_quoted_from_the_python_documentation`,
  `keeps_an_arrangement_only_when_no_item_is_in_its_place`,
  `program_function_counts_match_the_recurrence_up_to_seven_items`.
- `.all(` changed to `.any(`: killed by `emits_the_derangements_of_eight_items`,
  `example_quoted_from_the_python_documentation`,
  `keeps_an_arrangement_only_when_no_item_is_in_its_place`,
  `program_function_counts_match_the_recurrence_up_to_seven_items`.
- `range(0, 8)` changed to `range(1, 9)`: killed by
  `emits_the_derangements_of_eight_items`.
- `position as i32)` changed to `position as i32 + 1)`: killed by
  `emits_the_derangements_of_eight_items`,
  `example_quoted_from_the_python_documentation`,
  `keeps_an_arrangement_only_when_no_item_is_in_its_place`,
  `program_function_counts_match_the_recurrence_up_to_seven_items`.
- `is_derangement(&arrangement).then_some` changed to
  `(!is_derangement(&arrangement)).then_some`: killed by
  `emits_the_derangements_of_eight_items`,
  `keeps_an_arrangement_only_when_no_item_is_in_its_place`.
- `.enumerate()` changed to `.enumerate().skip(1)`: killed by
  `emits_the_derangements_of_eight_items`,
  `example_quoted_from_the_python_documentation`,
  `keeps_an_arrangement_only_when_no_item_is_in_its_place`,
  `program_function_counts_match_the_recurrence_up_to_seven_items`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i415]: https://github.com/DominicBurkart/marigold/issues/415
[i435]: https://github.com/DominicBurkart/marigold/issues/435
[i499]: https://github.com/DominicBurkart/marigold/issues/499
