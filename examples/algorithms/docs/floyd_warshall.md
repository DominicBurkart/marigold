# floyd_warshall

- Issue: [#411](https://github.com/DominicBurkart/marigold/issues/411)
- Reference: Floyd 1962 (doi 10.1145/367766.368168), Warshall 1962
  (doi 10.1145/321105.321107),
  [Wikipedia](https://en.wikipedia.org/wiki/Floyd%E2%80%93Warshall_algorithm)
- Canonical complexity: O(V^3) time, O(V^2) space
- Needs `--features io`.

## Program

The vertices are read from `data/floyd_warshall/vertices.csv`.
`permutations_with_replacement(3)` turns them into every `(via, from, to)`
triple with `via` changing slowest, and each triple is one relaxation in a
`fold` over the distance matrix. There is no loop in the step function.

The edges are in `data/floyd_warshall/edges.rs`, which the program and the
tests both include. Weights are positive. The `include!` is inside a function, so
the analyzer does not see the edges. The proposed
[#499](https://github.com/DominicBurkart/marigold/issues/499) E4 could replace it:
read the edges from a file, fold them into one matrix, and let `fold_each` hand
that matrix to every triple. The fold would then have to take its starting
matrix from the first triple it sees. It would need fixed-length array fields
(E8 there, also proposed) and would copy the matrix into each triple. E4 and E8
are not implemented.

The graph was made up for this example by a one-off Python script that is not
kept in the repository, using `random.Random(411)`. A cycle through vertices 0
to 17 in random order, with weights from 10 to 60, is joined by 14 random arcs
with weights from 20 to 200. Five arcs written by hand attach vertices 18 to
21.

## What the analyzer reports

With the vertex count named `n`, the triples are `n^3` and the time class is
O(n^3). The space class is O(n), the buffered vertices: the V^2 matrix inside
the fold is not counted
([#501](https://github.com/DominicBurkart/marigold/issues/501)). Without a
name the class is O(?);
[#499](https://github.com/DominicBurkart/marigold/issues/499) E10 would let the
program name its size.

## What Marigold lacks

The fold's first state is built from the edges inside a function, because a
fold cannot take edges from one stream and then triples from another.
[#502](https://github.com/DominicBurkart/marigold/issues/502) S6 `chain` would
let both arrive in one stream, once both are mapped to a common `struct`.

A test compares the result with Bellman-Ford from every source. A property test
shuffles the vertex file and checks that the result is a set of shortest
distances.

## Bench

`floyd_warshall/10648_triples`: one run pushes 10,648 items through the stream in
388.8 µs, 36.5 ns per item (2026-12-24, 1-minute load below 20), from
`examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^floyd_warshall/'
```

## Mutants

Each mutant was applied to the program, run with
`cargo test -p algorithms --features io`, and removed.

Killed by Bellman-Ford and by the property test: `via` moving fastest; `>` for
`<`; the diagonal left unreachable; parallel edges not reduced;
`wrapping_add`; the second leg read backwards.

`permutations(3)` fails only the analyzer pins. The triples it drops repeat a
vertex, and their relaxations change nothing.
