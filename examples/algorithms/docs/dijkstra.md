# dijkstra

- Issue: [#407](https://github.com/DominicBurkart/marigold/issues/407)
- Reference: Dijkstra 1959, "A note on two problems in connexion with
  graphs", Numerische Mathematik 1:269-271 (doi 10.1007/BF01386390),
  [Wikipedia](https://en.wikipedia.org/wiki/Dijkstra%27s_algorithm)
- Canonical complexity: O(V^2) with an array scan (O((V+E) log V) with a heap)

## Program

The stream is every ordered pair of vertices:
`read_file(..).permutations_with_replacement(2)`, V^2 items in row order. The
first vertex of a pair names the round and the second is one candidate. At the
start of a round the fold settles the vertex chosen in the round before. Each
item then relaxes the edge from that vertex to the candidate, if there is one,
and compares the candidate with the nearest unsettled vertex so far. This is
the array-scan algorithm with no loop over vertices in a function.

The source is the first vertex of the file. Ids are `0..V` with no gaps. The
program relies on `permutations_with_replacement` emitting all pairs of one
first vertex before the next one.

The state holds a map from vertex pairs to weights, a `Node` per vertex and
the settled and next vertices. An unreachable vertex keeps `u64::MAX`.

## Instance

`data/dijkstra/vertices.csv` and `data/dijkstra/edges.csv` hold nine vertices
and 13 undirected edges, carried over unchanged from the earlier version of
this example, where their origin was not recorded. Vertex 8 has no
edges. Edges 0-1, 2-5, 4-6 and 3-7 are each longer than the distance gap they
span, so the direct edge loses to a detour. Vertex 3 has two shortest paths,
vertices 3 and 6 are tied at distance 8, and edge 5-6 is needed from its
second end.

## What Marigold lacks

Numbers such as #499 E6 or #502 S8 name a stage proposed in
[#499](https://github.com/DominicBurkart/marigold/issues/499) or #502. None
exists yet.

- The weights cannot reach the fold step as a stream, so the function that
  builds the initial state reads `edges.csv` with `std::fs`. The analyzer does
  not see that input. A join of the pairs with the edges on their two ids
  would replace the map:
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S8, in the form
  that keeps unmatched items.
- The program makes all V rounds even when the rest of the graph is
  unreachable ([#429](https://github.com/DominicBurkart/marigold/issues/429),
  #499 E6).

## Analyzer

With the number of vertices named, the stage counts are `$n`, `$n`, `$n^2`,
and the time class is O(n^2), the canonical class. Space is reported as O(n),
the vertices buffered by `permutations_with_replacement`. The map of weights
and the distances held by the fold are not counted
([#501](https://github.com/DominicBurkart/marigold/issues/501)). Without a
name the classes are unknown.

## Tests

Bellman-Ford in Rust is the oracle, on the shared graph and on random graphs
of 1 to 11 vertices with zero weights, repeated edges and unreachable
vertices. `tests/dijkstra_source_inputs.rs` covers what those graphs do not: a
vertex file that starts at vertex 2, and a path longer than `u64::MAX`.

## Bench

`dijkstra/10000_vertex_pairs`: one run pushes 10,000 pairs through the stream
in 296 µs, 30 ns per pair (2026-12-25, 1-minute load below 20), from
`examples/algorithms`. The bench writes a graph of 100 vertices and 297 edges
to a temporary directory, because the shared graph gives only 81 pairs.

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^dijkstra/'
```

## Mutants

Each mutant was applied to the program and run with
`cargo test -p algorithms --features tokio,io`, then removed.

Killed by Bellman-Ford: relaxing a settled vertex; ignoring the weight;
edges in one direction only; taking the farthest vertex next; the last of two
repeated edges winning (random graphs only); source distance 1;
`combinations(2)` for the pairs; a relaxation that overwrites the distance.

Killed only by `tests/dijkstra_source_inputs.rs`: the source fixed at vertex 0;
`wrapping_add` for `saturating_add`.

Survived: breaking ties between next vertices by the later id, which changes
the order of settlement and no distance.
