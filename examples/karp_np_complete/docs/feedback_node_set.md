# feedback_node_set

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 7, Feedback node set. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Feedback vertex set](https://en.wikipedia.org/wiki/Feedback_vertex_set).
- Question decided: can 5 vertices be removed from the directed graph in
  `programs/feedback_node_set/vertices.csv`, which has 20 vertices, so that no
  directed cycle is left? This is the same as asking for at most 5.
- Output: one item, the ids of the 5 removed vertices, when the answer is yes;
  no item when it is no. Of all such sets the one with the lowest ids is
  returned.
- Limit: the program answers only for graphs of exactly 20 vertices. With
  more it can answer yes wrongly; with 15 to 19 it can miss a yes, and a
  witness can name ids that do not exist; with fewer than 15 it emits
  nothing.
- Canonical candidate count: C(n, k). Here n = 20 and k = 5, so 15,504.
- Analyzer, with the input bound to `n`: `C($n, 15)` items after
  `combinations(15)`, time class `O(C(n,15))`. It equals C(n, 5) only at
  n = 20.

## Program

```text
read_file("vertices.csv", csv, struct=Vertex)
    .ok_or_panic()
    .combinations(15)
    .filter(is_acyclic)
    .map(removed_ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream, but each item is the set of 15 vertices that
are kept, not the 5 that are removed. A function sees only its candidate, and
whether a cycle is left depends on the arcs among the kept vertices, which
the kept vertices carry. Each set of 15 kept vertices is the complement of
one set of 5, so the count is the same.
The whole graph is not packed into every row, as `feedback_arc_set` does it,
because one `u64` holds 8 vertices and C(n, 5) first reaches 10,000 at
n = 19.

`is_acyclic` judges one candidate. It drops every kept vertex with no arc to
another vertex still left, repeats until none drops, and accepts the
candidate if nothing is left. `removed_ids` lists the 5 ids that are not
kept, and `lowest_ids` is a total order on them.

n and k are fixed in the program text: 15 is n - k and `removed_ids` names
the ids 0 to 19.

## Instance

`vertices.csv` has one row per vertex: `id`, and `successors`, a bit mask in
which bit `j` is set when there is an arc from the vertex to vertex `j`. Ids
are the row numbers from 0.

The instance has 20 vertices and 42 arcs, needs 5 removals and has 8 sets of
5 that work. It was made up for this example and is not taken from a
benchmark library: a one-off Python script, not kept in the repository, used
`random.Random(499)`, added each ordered pair of distinct vertices as an arc
with probability 0.09, and drew again until the graph had no set of 4 that
works, between 2 and 8 sets of 5 that work, and none of those used vertex 0.

## Tests

`tests/feedback_node_set.rs`, built with the `io` feature.

- The oracle finds a cycle by depth-first search and branches on removing one
  of its vertices, to a depth of 5. It finds the lowest set by keeping each
  vertex in id order if a solution still exists with it. It never enumerates
  subsets.
- `returns_the_lowest_set_that_cycle_branching_finds` compares the program
  with the oracle on the instance and asserts that the answer is yes.
- Fixed graphs run with `run_in` cover no arcs, self-loops, 2-cycles with
  many equal answers, a graph where the lowest first id wins although
  another answer has lower later ids, a long path and a graph that needs 6
  removals.
- `matches_cycle_branching_on_random_graphs` runs the program on random
  graphs of 20 vertices with up to 40 arcs.
- `candidate_count_is_n_choose_the_kept_vertices` binds the input size to `n`
  and asserts that the analyzer reports `C($n, 15)` after `combinations(15)`,
  that it evaluates to C(20, 5) for the instance, and that the time class is
  `OCombinatorial(15)`.

## Bench

`feedback_node_set` in `karp_np_complete_bench` pushes 15,504 candidates per
run. Local Criterion median on 2026-12-25: 1.04 ms per run, 67 ns per
candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350, 1-minute load below 20).

## Mutants

Each was applied to the program, run with
`cargo test -p karp_np_complete --features io --test feedback_node_set
--no-fail-fast` and reverted. The test named is one fixed-input test that
failed.

- `successors == 0` for a sink:
  `peels_a_long_path_without_mistaking_it_for_a_cycle`
- `left.count_ones() <= 1`:
  `removes_every_vertex_with_a_self_loop`
- `return true`:
  `returns_nothing_when_six_vertices_are_needed`
- `2 << vertex.id` in `left`:
  `removes_every_vertex_with_a_self_loop`
- `1u32..21`:
  `removes_the_first_vertices_from_a_graph_without_arcs`
- `==` in place of `!=`:
  `removes_every_vertex_with_a_self_loop`
- `filter` removed:
  `returns_nothing_when_six_vertices_are_needed`
- `a.cmp(b)` in `lowest_ids`:
  `peels_a_long_path_without_mistaking_it_for_a_cycle`
- `lowest_ids` skips the first id:
  `prefers_the_set_with_the_lowest_first_id`
- `keep_first_n(2, lowest_ids)`:
  `peels_a_long_path_without_mistaking_it_for_a_cycle`
- `ok()` in place of `ok_or_panic()`:
  `candidate_count_is_n_choose_the_kept_vertices`

## Missing abstractions

The extension numbers are those of
[#499](https://github.com/DominicBurkart/marigold/issues/499); E11 is proposed
in a comment there.

- The loop in `is_acyclic` is a graph algorithm inside a function. E2,
  `orderings()`, with E4, `all_of` over the arcs, would replace it: an
  ordering of the vertices certifies that the kept ones have no cycle. That
  enumerates n! orderings instead of C(n, k) sets.
- A candidate cannot see the vertices it does not hold, so the program
  streams the kept vertices and fixes n. The proposed E11, `with`, with E8,
  array fields, would read the whole graph once, and the program could then
  stream `combinations(5)` of removed vertices.
- A vertex carries its adjacency as a packed `successors` mask. E4, a
  relation stage that reads the arcs, would remove it.
- k is a literal. E1, `subsets()`, with E4 would read the bound as a one-row
  relation.
- The program reads every candidate after the first answer. E5, `take`, would
  stop early, but in stream order that gives the removed set with the highest
  ids, not the lowest.
