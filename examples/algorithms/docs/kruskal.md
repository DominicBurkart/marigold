# kruskal

- Issue: [#408](https://github.com/DominicBurkart/marigold/issues/408)
- Reference: Kruskal 1956, "On the shortest spanning subtree of a graph and
  the traveling salesman problem", Proceedings of the AMS 7(1):48-50
  (doi 10.1090/S0002-9939-1956-0078686-7),
  [Wikipedia](https://en.wikipedia.org/wiki/Kruskal%27s_algorithm)
- Canonical complexity: O(E log E) for the sort, plus near-linear union-find

## Program

The stream is the edge file. `read_file` reads one `Edge` per row,
`keep_first_n(65536, lightest)` sorts them and `fold(no_forest, unite)` takes
one edge at a time. The fold's union-find joins the smaller tree under the
larger and grows as vertex ids appear. A disconnected graph gives a minimum
spanning forest.

`combinations(1).map(only)` between the file and the sort changes nothing. It
is there because `keep_first_n` straight after `read_file` does not compile
([#504](https://github.com/DominicBurkart/marigold/issues/504)).

The comparator orders equal weights by the two ids, lower first, because
`keep_first_n` orders equal items differently between builds
([#452](https://github.com/DominicBurkart/marigold/issues/452)). It returns
the largest first, so the comparison is reversed.

The program takes at most 65,535 edges and panics on more. `keep_first_n`
needs a literal, and a smaller file is sorted whole.

## Instance

`data/kruskal/edges.csv` holds eight vertices and 13 edges, carried over from
the earlier version of this example, where its origin was not recorded.
Vertices 0 to 6 have the eleven edges of the worked example in the linked
Wikipedia article, some with other weights; vertex 7 and two edges are added.
Edges 1-2 and 2-4 both weigh 8 and close a cycle with
edge 1-4, so there are two minimum spanning trees of weight 53; the tie-break
picks the one with 1-2.

## What Marigold lacks

Numbers such as #499 E8 or #502 S11 name a feature proposed in
[#499](https://github.com/DominicBurkart/marigold/issues/499) or
[#502](https://github.com/DominicBurkart/marigold/issues/502). None exists yet.

- There is no sort stage without a literal bound. The proposed
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S12,
  `sort_by(cmp)`, would sort the whole stream.
- `root`, which follows parents to the top of a tree, is a loop in a function.
  It walks the fold's state, which #502 S11 does not reach. With union by size
  it takes O(log V) steps. #499 E8 would let the forest be a struct with array
  fields for a fixed number of vertices.

## Analyzer

With the number of edges named, the time class is `O(C(n,1))`, which is linear,
and the exact time is `O(3C(n,1) + n)`. Stages after `keep_first_n` see at most
65,536 items, so they add no term that grows with the input. The analyzer charges
`keep_first_n` one unit per item whatever its bound, so the canonical O(E log E)
is not reported. No analyzer issue covers this
([#498](https://github.com/DominicBurkart/marigold/issues/498)). The space of
the sort's buffer is reported as the input's, and the forest held by the fold
is not counted ([#501](https://github.com/DominicBurkart/marigold/issues/501)).
The cost of `root` is not counted
([#416](https://github.com/DominicBurkart/marigold/issues/416)). Without a
name the classes are unknown.

## Tests

Prim, run from every component, is the oracle: the chosen edges must be edges
of the graph, hold no cycle, span every component and have Prim's weight. It
runs on the shared graph and on random multigraphs of up to ten vertices.
Another test runs 65,535 edges and checks that 65,536 or more panic.

## Bench

`kruskal/10000_edges`: one run pushes 10,000 edges through the stream in 2.47
ms, 247 ns per edge (2026-12-25, 1-minute load below 20), from
`examples/algorithms`. The bench writes a connected graph of 2,000 vertices to
a temporary directory.

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^kruskal/'
```

## Mutants

Each mutant was applied to the program and run with
`cargo test -p algorithms --features tokio,io`, then removed.

Killed by the run tests: no cycle check; heaviest first; ties broken by the
higher endpoints or not at all; `keep_first_n(13, ..)`; the weight not summed;
a `root` that never climbs; no edge bound.

Survived: union without sizes, which only lets trees grow deeper.
