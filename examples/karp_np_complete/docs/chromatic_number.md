# chromatic_number

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 12, Chromatic number. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Graph coloring](https://en.wikipedia.org/wiki/Graph_coloring).
- Question decided: can the 10 vertices of the graph returned by `edges()`
  be given at most 3 colours so that the two ends of every edge differ?
- Output: one item, a `Colouring`, when the answer is yes; no item when it is
  no. `first`, `second` and `third` are bit masks of the vertices in each
  colour, and `code` is the labelling read as a base-3 number with vertex 0 as
  its most significant digit. Of all solutions the one with the lowest `code`
  is returned.
- Canonical candidate count: k^n. Here k = 3 and n = 10, so 59,049.
- Analyzer: 59,049 items after `permutations_with_replacement(10)`. Time
  class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 3)
    .permutations_with_replacement(10)
    .filter(is_proper_instance)
    .map(paint_instance)
    .keep_first_n(1, lower_code)
    .return
```

The search space is the stream: each item gives one of 3 labels to each of
the 10 vertices. `is_proper` judges one labelling by checking
that no edge has the same label at both ends. `paint` turns a solution into a
`Colouring`, and `keep_first_n` keeps one. A label may stay unused, so the
program answers "at most 3".

## Instance

The instance is a constant: `edges()` in the program. The tests call it, so
the oracle reads the same definition and no test parses the program text.

It has 10 vertices and 19 edges. It was made up for this example and is not
taken from a benchmark library. A one-off Python script, not kept in the
repository, called `random.seed(500)` and added each pair `u < v`, in order,
when `random.random() < 0.4`; the seed is the first from 498 up whose graph
has at least 18 edges and can be coloured with 3 colours but not with 2.

## Tests

`tests/chromatic_number.rs`.

- The oracle is a depth-first search that labels one vertex at a time and
  backs up as soon as the new label breaks the rule. It does not enumerate
  complete labellings.
- `returns_the_witness_that_backtracking_finds` compares the program with the
  oracle on the instance and asserts that the answer is yes.
- `instance_needs_all_three_colours`,
  `four_mutually_adjacent_vertices_need_a_fourth_colour` and
  `colours_may_stay_unused` are fixed cases.
- `program_functions_match_backtracking_on_random_graphs` is a proptest. The
  instance is a constant, so it cannot run the stream on other instances. It
  applies `is_proper`, `paint` and `lower_code` to every labelling of random
  graphs of 0 to 6 vertices and compares the result with the oracle.
- `pushes_three_to_the_n_candidates_and_at_least_ten_thousand` asserts that
  the analyzer's count after `permutations_with_replacement(10)` equals 3^10.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports: time class `O(1)`, exact `O(4)`, cardinality `min(≤3^10, 1)`.

## Bench

`chromatic_number` in `karp_np_complete_bench` pushes 59,049 candidates per run.
Local Criterion median on 2026-12-25: 1.46 ms per run, 25 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The 1-minute load average was below 10 during the run.

## Mutants

Each was applied to the program or the instance, run with `cargo test -p
karp_np_complete --features io --test chromatic_number --no-fail-fast` and
reverted.

Killed by the tests on the instance, the fixed cases and the proptest:

- `==` in place of `!=` in `is_proper`
- both ends read as `edge.u` in `is_proper`
- `any` in place of `all`
- `!= wanted` in `paint`
- `2u32 << vertex` in `paint`
- `code * 2` in `paint`
- `second: members(2)` in `paint`
- `a.code.cmp(&b.code)` in `lower_code`

Killed by the analyzer tests, and for some also by tests on the instance:

- `range(0, 4)` and `range(0, 2)` in place of `range(0, 3)`
- the `filter` stage removed
- `keep_first_n(2, lower_code)`

Killed by `instance_is_a_simple_graph`:

- `link(4, 0)` in place of `link(0, 4)`

Survivor:

- `&edges()[1..]` in `is_proper_instance`, which drops the edge between
  vertices 0 and 4, is equivalent. The other 18 edges already force those two
  apart: no 3-colouring of them gives both the same colour.

## Missing abstractions

- There is no stage for the labellings of a stream, E3 `labelings(c)` in
  [#499](https://github.com/DominicBurkart/marigold/issues/499). The vertex
  count is therefore a literal in the program text.
- A function used in a stream cannot take data from another stream, so the
  edges live in a function of the program, not in a CSV file, and the check
  loops over them inside a function. E4 (`all_of`) in #499 removes both.
- The whole stream is read after a witness is found. E5 (`take`) in #499
  would stop at the first one.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
