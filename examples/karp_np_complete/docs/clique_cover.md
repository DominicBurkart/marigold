# clique_cover

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 13, Clique cover. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Clique cover](https://en.wikipedia.org/wiki/Clique_cover).
- Question decided: can the 10 vertices of the graph returned by `edges()`
  be split into at most 3 cliques, sets of pairwise adjacent vertices?
- Output: one item, a `Cover`, when the answer is yes; no item when it is
  no. `first`, `second` and `third` are bit masks of the vertices in each
  clique, and `code` is the labelling read as a base-3 number with vertex 0 as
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
    .filter(is_cover_instance)
    .map(cover_instance)
    .keep_first_n(1, lower_code)
    .return
```

The search space is the stream: each item gives one of 3 labels to each of the
10 vertices. `is_clique_cover` judges one labelling by checking that every two
vertices with the same label are adjacent. `cover` turns a solution into a
`Cover`, and `keep_first_n` keeps one. A label may stay unused, so the program
answers "at most 3".

## Instance

The instance is a constant: `edges()` in the program. The tests call it, so
the oracle reads the same definition and no test parses the program text.

It has 10 vertices and 33 edges. It was made up for this example and is not
taken from a benchmark library. A one-off Python script, not kept in the
repository, called `random.seed(498)` and added each pair `u < v`, in order,
when `random.random() < 0.6`; the seed is the first from 498 up whose graph
can be covered by 3 cliques but not by 2.

## Tests

`tests/clique_cover.rs`.

- The oracle is a depth-first search that labels one vertex at a time and
  backs up as soon as the new label breaks the rule. It does not enumerate
  complete labellings.
- `returns_the_witness_that_backtracking_finds` compares the program with the
  oracle on the instance and asserts that the answer is yes.
- `instance_needs_all_three_cliques`,
  `four_vertices_without_edges_need_a_fourth_clique` and
  `one_clique_covers_a_complete_graph` are fixed cases.
- `program_functions_match_backtracking_on_random_graphs` is a proptest. The
  instance is a constant, so it cannot run the stream on other instances. It
  applies `is_clique_cover`, `cover` and `lower_code` to every labelling of
  random graphs of 0 to 6 vertices and compares the result with the oracle.
- `pushes_three_to_the_n_candidates_and_at_least_ten_thousand` asserts that
  the analyzer's count after `permutations_with_replacement(10)` equals 3^10.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports: time class `O(1)`, exact `O(4)`, cardinality `min(≤3^10, 1)`.

## Bench

`clique_cover` in `karp_np_complete_bench` pushes 59,049 candidates per run.
Local Criterion median on 2026-12-25: 1.73 ms per run, 29 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The 1-minute load average was below 10 during the run.

## Mutants

Each was applied to the program or the instance, run with `cargo test -p
karp_np_complete --features io --test clique_cover --no-fail-fast` and
reverted.

Killed by the tests on the instance, the fixed cases and the proptest:

- `==` in place of `!=` between two labels
- `&&` in place of `||`
- `any` in place of either `all`
- `0..v.saturating_sub(1)` in place of `0..v`
- `(v, u)` in place of `(u, v)` in `adjacent`
- `!= wanted` in `cover`
- `2u32 << vertex` in `cover`
- `code * 2` in `cover`
- `second: members(2)` in `cover`
- `a.code.cmp(&b.code)` in `lower_code`

Killed by the analyzer tests, and for some also by tests on the instance:

- `range(0, 4)` and `range(0, 2)` in place of `range(0, 3)`
- the `filter` stage removed
- `keep_first_n(2, lower_code)`

Killed by `returns_the_witness_that_backtracking_finds`:

- `&edges()[1..]` in `is_cover_instance`

Killed by `instance_is_a_simple_graph`:

- `link(1, 0)` in place of `link(0, 1)`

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
