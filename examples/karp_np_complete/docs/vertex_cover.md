# vertex_cover

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 5, Node cover. Reference: Richard M. Karp, "Reducibility
  among combinatorial problems", in Complexity of Computer Computations,
  1972, and
  [Vertex cover](https://en.wikipedia.org/wiki/Vertex_cover).
- Question decided: can 5 vertices of the graph in
  `programs/vertex_cover/vertices.csv` be chosen so that every edge has at
  least one end among them? When the graph has 5 or more vertices, this is
  the same as asking for at most 5.
- Output: one item, the ids of such a cover, when the answer is yes; no item
  when it is no. Of all covers of 5 vertices the one with the lowest ids is
  returned.
- Limit: with fewer than 5 vertices the program emits nothing, although all
  the vertices together cover every edge. The instance must have at least 5
  and at most 64.
- Canonical candidate count: C(n, k). Here n = 28 and k = 5, so 98,280.
- Analyzer, with the input bound to `n`: `C($n, 5)` items after
  `combinations(5)`, time class `O(C(n,5))`.

## Program

```text
read_file("vertices.csv", csv, struct=Vertex)
    .ok_or_panic()
    .combinations(5)
    .filter(covers_every_edge)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every 5-subset of the vertices is one item.
`covers_every_edge` judges one candidate. It adds up the degrees of the
chosen vertices, which counts an edge with both ends chosen twice, subtracts
those edges once and compares the result with the number of edges in the
graph. `lowest_ids` is a total order, so the witness does not depend on the
build.

k is fixed at 5 in the program text, because `combinations` takes a literal
and the candidate type is `[Vertex; 5]`.

## Instance

`vertices.csv` has one row per vertex: `id`; `neighbours`, a bit mask in which
bit `j` is set when the vertex is adjacent to vertex `j`; and `edges`, the
number of edges in the whole graph, the same on every row. Ids are the row
numbers from 0, and a mask holds at most 64 vertices.

The instance has 28 vertices and 29 edges, has no cover of 4 vertices and
has 2 covers of 5. It was made up for this example and is not taken from a
benchmark library: a one-off Python script, not kept in the repository, used
`random.Random(498)`, picked 5 hub vertices, joined each hub to each other
vertex with probability 0.25, and drew again until the graph had no cover of
4, between 2 and 8 covers of 5, and none of those used vertex 0.
`instance_is_a_simple_undirected_graph_with_a_true_edge_count` checks the
masks and the `edges` column.

## Tests

`tests/vertex_cover.rs`, built with the `io` feature.

- The oracle picks an edge that is not yet covered and branches on its two
  ends, to a depth of 5. It finds the lowest cover by keeping each vertex in
  id order if a cover still exists with it. It never enumerates 5-subsets.
- `returns_the_lowest_cover_that_branching_finds` compares the program with
  the oracle on the instance and asserts that the answer is yes.
- Fixed graphs run with `run_in` cover a graph without edges, many equal
  covers, a graph where the lowest first id wins although another cover has
  lower later ids, a cover that does not use vertex 0, an edge inside the
  candidate, a candidate whose degrees add up to the edge count without
  covering, and a graph that needs 6 vertices.
- `matches_branching_on_random_graphs` runs the program on random graphs of 5
  to 11 vertices.
- `candidate_count_is_n_choose_k` binds the input size to `n` and asserts
  that the analyzer reports `C($n, 5)` after `combinations(5)`, that it
  evaluates to C(28, 5) for the instance, and that the time class is
  `OCombinatorial(5)`.

## Bench

`vertex_cover` in `karp_np_complete_bench` pushes 98,280 candidates per run.
Local Criterion median on 2026-12-25: 2.30 ms per run, 23 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350, 1-minute load below 20).

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --features io --test vertex_cover
--no-fail-fast` and reverted. The test named is one fixed-input test that
failed.

- `degrees` without subtracting:
  `counts_an_edge_inside_the_candidate_once`
- `ends_inside` not halved:
  `counts_an_edge_inside_the_candidate_once`
- `<=` in place of `==`:
  `returns_nothing_when_six_vertices_are_needed`
- `2 << vertex.id`:
  `keeps_the_lowest_of_many_covers`
- `neighbours | chosen`:
  `covers_a_graph_without_edges_with_the_first_vertices`
- `vertex.id + 1` in `ids`:
  `keeps_the_lowest_of_many_covers`
- `lowest_ids` skips the first id:
  `prefers_the_cover_with_the_lowest_first_id`
- `a.cmp(b)` in `lowest_ids`:
  `keeps_the_lowest_of_many_covers`
- `filter` removed:
  `returns_nothing_when_six_vertices_are_needed`
- `permutations(5)`:
  `candidate_count_is_n_choose_k`
- `keep_first_n(2, lowest_ids)`:
  `keeps_the_lowest_of_many_covers`
- `ok()` in place of `ok_or_panic()`:
  `candidate_count_is_n_choose_k`
- one digit added to a mask in the data:
  `instance_is_a_simple_undirected_graph_with_a_true_edge_count`

## Missing abstractions

The extension numbers are those of
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- A function sees only its candidate, so each vertex carries its adjacency
  and the edge count is repeated on every row. E4, `all_of(edges, touches)`,
  would read the edges as a stream and remove both. Alternatively,
  `covers_every_edge` could keep its degree count and take the edge count from
  E4: fold the edges into one row that holds their count, and let `fold_each`
  hand it to every candidate.
- k is a literal, and the question is "exactly 5". E1, `subsets()`, with a
  size filter would ask "at most k" and would remove the limit on graphs with
  fewer than k vertices.
- The program reads every candidate after the first cover. E5, `take`, would
  stop there.
