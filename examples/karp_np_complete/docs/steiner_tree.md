# steiner_tree

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 16, Steiner tree. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Steiner tree problem](https://en.wikipedia.org/wiki/Steiner_tree_problem).
- Question decided: does the weighted graph returned by `links()` have a tree,
  made of its edges, that contains every vertex in `terminals()` and weighs at
  most `bound()`?
- Output: one item, a `Tree` with a bit mask of the chosen edges and their
  weight, when the answer is yes; no item when it is no. Of all solutions the
  lightest is returned, and among those the one with the lowest mask.
- Canonical candidate count: 2^m for m edges. Here m = 16, so 65,536.
- Analyzer: 65,536 items after `permutations_with_replacement(16)`. Time
  class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 2)
    .permutations_with_replacement(16)
    .map(grow_instance)
    .filter(solves_instance)
    .keep_first_n(1, lighter)
    .return
```

The search space is the stream: each item takes or leaves each edge. `grow`
adds up the weight of one choice. `within` and `is_tree_spanning` judge it:
the chosen edges must have no cycle, and their ends together with the
terminals must number one more than the edges, which makes them one tree.

## Instance

The instance is a constant: `links()`, `terminals()` and `bound()` in the
program. The tests call all three, so the oracle reads the same definition
and no test parses the program text.

It has 9 vertices, 16 edges with weights from 1 to 9, the terminals 0 to 3
and the bound 17. It was made up for this example and is not taken from a
benchmark library. A one-off Python script, not kept in the repository,
called `random.seed(500)`, took `random.sample` of 16 of the 36 pairs, sorted
them and drew each weight with `random.randint(1, 9)`. The seed is the first
from 498 up whose lightest tree has at least 6 vertices. The bound is the
weight of that tree, so the answer is yes by the smallest margin. Two trees
have that weight, and the tree needs a vertex that is not a terminal.

## Tests

`tests/steiner_tree.rs`.

- The oracle tries every set of vertices that holds the terminals and builds
  the minimum spanning tree of the edges inside it by Prim's method, breaking
  ties on the edge position. It does not enumerate sets of edges.
- `returns_the_witness_that_the_vertex_set_search_finds` compares the program
  with the oracle on the instance and asserts that the answer is yes.
- `bound_is_the_weight_of_the_lightest_tree` and
  `instance_needs_a_vertex_outside_the_terminals` check the instance.
- Five fixed cases cover two separate edges, a tree with a stray edge, a cycle
  that is lighter than any tree, a single terminal and a missed terminal.
- `program_functions_match_the_vertex_set_search_on_random_graphs` is a
  proptest. The instance is a constant, so it cannot run the stream on other
  instances. It applies `grow`, `is_tree_spanning`, `within` and `lighter` to
  every edge set of random graphs of 1 to 5 vertices, with negative weights
  among them.
- `pushes_two_to_the_m_candidates_and_at_least_ten_thousand` asserts that the
  analyzer's count after `permutations_with_replacement(16)` equals 2^16.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports: time class `O(1)`, exact `O(4)`, cardinality `min(≤2^16, 1)`.

## Bench

`steiner_tree` in `karp_np_complete_bench` pushes 65,536 candidates per run.
Local Criterion median on 2026-12-25: 2.43 ms per run, 37 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The 1-minute load average was below 10 during the run.

## Mutants

Each was applied to the program or the instance, run with `cargo test -p
karp_np_complete --features io --test steiner_tree --no-fail-fast` and
reverted.

Killed by tests on the instance, fixed cases and the proptest:

- `2 << index` in `grow`
- `tree.weight - link.weight` in `grow`
- `let mut covered = 0u32` in `is_tree_spanning`
- `>= used + 1` in `is_tree_spanning`
- `lighter` reversed, or comparing only the weight

Killed by the fixed cycle case and the proptest:

- `lighter` comparing only the mask

Killed by tests on the instance and the proptest:

- the cycle check in `is_tree_spanning` disabled
- `**part == kept` in place of `**part == merged`
- `tree.weight < bound` in `within`

Killed only by tests on the instance:

- `bound()` returning 16 or 18
- `terminals()` returning `0b0111`
- `||` in place of `&&` in `solves_instance`
- `0b0011` in place of `terminals()` in `solves_instance`
- `filter(solves_instance)` removed (also the analyzer pin)
- `keep_first_n(2, lighter)` (also the analyzer pin)
- `link(1, 0, 4)` in place of `link(0, 1, 4)`

Killed only by the two analyzer tests, because a pick of 2 is ignored:

- `range(0, 3)` in place of `range(0, 2)`

Survivors:

- `**pick == 0` in `grow` is equivalent. It takes the complement of each
  choice, and the complements of all choices are all choices.
- `<= used + 1` in `is_tree_spanning` is equivalent when there is a terminal:
  edges without a cycle always have more ends than edges.

## Missing abstractions

- There is no stage for the subsets of a stream, E1 `subsets()` in
  [#499](https://github.com/DominicBurkart/marigold/issues/499). The edge
  count is therefore a literal in the program text.
- A function used in a stream cannot take data from another stream, so the
  edges, terminals and bound live in functions of the program. E4
  (`fold_each`) in #499 would check a choice against the edges in the
  pipeline.
- The cycle and connectivity check is a union-find loop over the edges inside
  `is_tree_spanning`. As a `fold_each` it needs the component of each vertex
  as an array field, E8, and the position of each edge, E7.
- The whole stream is read after witnesses are found. E5 (`take`) in #499
  would stop at the first one, which gives up the lightest witness.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
