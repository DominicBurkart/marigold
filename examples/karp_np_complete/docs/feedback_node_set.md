# feedback_node_set

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 7, Feedback node set. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Feedback vertex set](https://en.wikipedia.org/wiki/Feedback_vertex_set).
- Question decided: can 7 vertices be removed from the directed graph in
  `programs/feedback_node_set/vertices.csv` so that no directed cycle is left?
  When the graph has 7 or more vertices, this is the same as asking for at
  most 7.
- Output: one item, the ids of 7 such vertices, when the answer is yes; no
  item when it is no. Of all such sets the one with the lowest ids is
  returned.
- Limits: at most 16 vertices, because the four columns hold 16 successor
  masks; and at least 7, since with fewer the program emits nothing, although
  the answer to "at most 7" is yes.
- Canonical candidate count: C(n, k). Here n = 16 and k = 7, so 11,440.
- Analyzer, with the input bound to `n`: `C($n, 7)` items after
  `combinations(7)`, time class `O(C(n,7))`.

## Program

```text
read_file("vertices.csv", csv, struct=Vertex)
    .ok_or_panic()
    .combinations(7)
    .filter(breaks_every_cycle)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every set of 7 vertices is one item.
`breaks_every_cycle` judges one candidate. It starts from the 16 possible
vertices without the candidate's, drops every vertex with no arc to a vertex
still left, repeats until none drops, and accepts the candidate if no vertex
is left. An id with no row has no arcs, so it drops at once. `lowest_ids` is a
total order, so the witness does not depend on the build.

k is fixed at 7 in the program text, because `combinations` takes a literal
and the candidate type is `[Vertex; 7]`.

## Instance

`vertices.csv` has one row per vertex: `id` and four columns that hold the
whole graph, the same on every row. `from_0_to_3` holds the successors of
vertices 0 to 3 as four 16-bit masks: bit `16 * (v % 4) + w` of the column for
vertex `v` is set when there is an arc from `v` to `w`. The other three
columns do the same for the other vertices. Ids are the row numbers from 0.

The instance has 16 vertices and 66 arcs, needs 7 removals and has 7 sets of
7 that work. It was made up for this example and is not taken from a
benchmark library: a one-off Python script, not kept in the repository, used
`random.Random(499)`, added each ordered pair of distinct vertices as an arc
with probability 0.22, and drew again until the graph had no set of 6 that
works, between 2 and 8 sets of 7 that work, and none of those used vertex 0.
`instance_repeats_one_graph_over_its_own_vertices_on_every_row` checks that
every row holds the same columns and that no arc uses an id without a row. No
test checks the arc count, the minimum of 7 or the number of sets.

## Tests

`tests/feedback_node_set.rs`, built with the `io` feature.

- The oracle finds a cycle by depth-first search and branches on removing one
  of its vertices, to a depth of 7. It finds the lowest set by keeping each
  vertex in id order if a solution still exists with it. It never enumerates
  subsets.
- `returns_the_lowest_set_that_cycle_branching_finds` compares the program
  with the oracle on the instance and asserts that the answer is yes.
- Fixed graphs run with `run_in` cover a graph
  without arcs, self-loops, 2-cycles with many
  equal answers, a graph where the lowest first id wins although another
  answer has lower later ids, a long path and a graph that needs 8 removals.
- `matches_cycle_branching_on_random_graphs` runs the program on random graphs
  of 7 to 16 vertices with up to 40 arcs.
- `candidate_count_is_n_choose_k` binds the input size to `n` and asserts that
  the analyzer reports `C($n, 7)` after `combinations(7)`, that it evaluates
  to C(16, 7) for the instance, and that the time class is
  `OCombinatorial(7)`.

## Bench

`feedback_node_set` in `karp_np_complete_bench` pushes 11,440 candidates per
run. Local Criterion median on 2026-12-25: 780 µs per run, 68 ns per
candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350, 1-minute load below 20).

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --features io --test feedback_node_set
--no-fail-fast` and reverted. The test named is one fixed-input test that
failed.

- `0x7fffu64` for the vertices:
  `removes_every_vertex_with_a_self_loop`
- the candidate's vertices added instead of removed:
  `removes_every_vertex_with_a_self_loop`
- `removed[1..]`:
  `removes_every_vertex_with_a_self_loop`
- `from_0_to_3` read for `from_4_to_7`:
  `returns_nothing_when_eight_vertices_are_needed`
- `from_8_to_11` read for `from_12_to_15`:
  `removes_every_vertex_with_a_self_loop`
- `16 * (vertex / 4)`:
  `removes_every_vertex_with_a_self_loop`
- `successors[vertex % 4]`:
  `removes_every_vertex_with_a_self_loop`
- `0xffff` in place of `left` in the sink test:
  `peels_a_long_path_without_mistaking_it_for_a_cycle`
- `left.count_ones() <= 1`:
  `removes_every_vertex_with_a_self_loop`
- `return true`:
  `returns_nothing_when_eight_vertices_are_needed`
- `vertex.id + 1` in `ids`:
  `removes_the_first_vertices_from_a_graph_without_arcs`
- `filter` removed:
  `returns_nothing_when_eight_vertices_are_needed`
- `a.cmp(b)` in `lowest_ids`:
  `removes_the_first_vertices_from_a_graph_without_arcs`
- `lowest_ids` skips the first id:
  `prefers_the_set_with_the_lowest_first_id`
- `keep_first_n(2, lowest_ids)`:
  `removes_the_first_vertices_from_a_graph_without_arcs`
- `ok()` in place of `ok_or_panic()`:
  `candidate_count_is_n_choose_k`
- one digit added to a column in the data:
  `instance_repeats_one_graph_over_its_own_vertices_on_every_row`

## Missing abstractions

The extension numbers are those of
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- A function sees only its candidate, so the whole graph is packed into four
  `u64` columns and repeated on every row, which caps the graph at 16
  vertices. A relation stage, E4, would read the arcs as a stream. It could
  also fold them into the graph once, as one row that `fold_each` hands to
  every candidate, and E8, array fields, would hold that graph as `[u16; 16]`.
- The loop in `breaks_every_cycle` is a graph algorithm inside a function.
  E2, `orderings()`, with E4, `all_of` over the arcs, would replace it: an
  ordering of the vertices certifies that the kept ones have no cycle. That
  enumerates n! orderings instead of C(n, k) sets. The proposed S11,
  `iterate` ([comment on #502](https://github.com/DominicBurkart/marigold/issues/502#issuecomment-8042729237)),
  would also replace the repetition, with the peeling round still a function.
- k is a literal, and the question is "exactly 7". E1, `subsets()`, with a
  size filter read through E4 would take k from the instance.
- The program reads every candidate after the first answer. E5, `take`, would
  stop there.
