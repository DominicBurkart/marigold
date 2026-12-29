# max_cut

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 21, Max cut. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Maximum cut](https://en.wikipedia.org/wiki/Maximum_cut).
- Question decided: can the 16 vertices of the weighted graph returned by
  `edges()` be split into two sides so that the edges between the sides weigh
  at least `threshold()` in total?
- Output: one item, a `Cut` with a bit mask of the vertices on one side and
  the weight that crosses, when the answer is yes; no item when it is no. Of
  all solutions the one with the lowest mask is returned.
- Canonical candidate count: 2^n. Here n = 16, so 65,536.
- Analyzer: 65,536 items after `permutations_with_replacement(16)`. Time
  class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 2)
    .permutations_with_replacement(16)
    .map(cut_instance)
    .filter(reaches_threshold)
    .keep_first_n(1, lower_side)
    .return
```

The search space is the stream: each item puts each vertex on side 0 or 1.
`cut` scores one split, `reaches` judges it, and `keep_first_n` keeps one
witness. Each split also appears with its sides swapped; the lower mask of
the two is the one with vertex 15 on side 0.

## Instance

The instance is a constant: `edges()` and `threshold()` in the program. The
tests call both, so the oracle reads the same definition and no test parses
the program text.

It has 16 vertices, 32 edges with weights from 1 to 9, and the threshold 144.
It was made up for this example and is not taken from a benchmark library. A
one-off Python script, not kept in the repository, called `random.seed(498)`,
added each pair `u < v`, in order, when `random.random() < 0.3`, and then
drew a weight with `random.randint(1, 9)` for each edge in the same order.
The threshold is the weight of the heaviest cut, so the answer is yes by the
smallest margin.

## Tests

`tests/max_cut.rs`.

- The oracle is a branch and bound that places one vertex at a time, from the
  highest, and drops a branch when the crossing weight plus every positive
  weight still open is below the threshold.
- `returns_the_witness_that_branch_and_bound_finds` compares the program with
  the oracle on the instance and asserts that the answer is yes.
- `threshold_is_the_weight_of_the_heaviest_cut` asserts that the oracle finds
  nothing at `threshold() + 1` and that the witness weighs `threshold()`.
- `a_triangle_cuts_two_of_its_three_edges` is a fixed case.
- `program_functions_match_branch_and_bound_on_random_graphs` is a proptest.
  The instance is a constant, so it cannot run the stream on other instances.
  It applies `cut`, `reaches` and `lower_side` to every split of random
  graphs of 0 to 7 vertices, with negative weights among them.
- `pushes_two_to_the_n_candidates_and_at_least_ten_thousand` asserts that the
  analyzer's count after `permutations_with_replacement(16)` equals 2^16.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports: time class `O(1)`, exact `O(4)`, cardinality `min(≤2^16, 1)`.

## Bench

`max_cut` in `karp_np_complete_bench` pushes 65,536 candidates per run.
Local Criterion median on 2026-12-25: 6.71 ms per run, 102 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The 1-minute load average was below 10 during the run.

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --features io --test max_cut --no-fail-fast`
and reverted.

Killed by tests on the instance, the triangle and the proptest:

- `2u32 << vertex` in `cut`
- `==` in place of `!=` between the two ends in `cut`
- `cut.weight > threshold` and `cut.weight <= threshold` in `reaches`
- `a.side.cmp(&b.side)` in `lower_side`

Killed by tests on the instance and the proptest:

- `.map(|_| 1i64)` in place of the edge weight

Killed only by tests on the instance:

- `threshold()` returning 143 or 145
- `&edges()[1..]` in `cut_instance`
- the weight of the first edge negated
- `filter(reaches_threshold)` removed (also the analyzer pin)
- `keep_first_n(2, lower_side)` (also the analyzer pin)
- `range(0, 3)` in place of `range(0, 2)` (also the analyzer tests)

Survivor:

- `**pick == 0` in `cut` is equivalent. It names the other side of each split,
  and the set of all splits is the same.

## Missing abstractions

- There is no stage for the subsets of a stream, E1 `subsets()` in
  [#499](https://github.com/DominicBurkart/marigold/issues/499). The vertex
  count is therefore a literal in the program text.
- A function used in a stream cannot take data from another stream, so the
  edges and the threshold live in functions of the program, and the score
  loops over the edges inside a function. E4 (`fold_each`) in #499 removes
  both.
- The whole stream is read after a witness is found. E5 (`take`) in #499
  would stop at the first one.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
