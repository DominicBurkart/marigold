# tsp_christofides

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: Nicos Christofides, "Worst-case analysis of a new heuristic for
  the travelling salesman problem", Report 388, Graduate School of Industrial
  Administration, CMU, 1976, as cited by the Wikipedia article
  [Christofides algorithm][chr-wiki]
  ([the report][chr-report], the link the article gives; the Internet
  Archive copy of 21 July 2019 was fetched and is an 11-page PDF with this
  title, dated February 1976, numbered 388)
- Canonical complexity: O(n^3) with a polynomial-time minimum-weight perfect
  matching, which this program does not have (see below); the tour is within a
  factor of 3/2 of optimal on metric instances (the Wikipedia article)

## Program

The program performs the steps of Christofides: a minimum spanning tree, a
minimum-weight perfect matching of its odd-degree vertices, an Euler circuit
of the two together, and a shortcut past repeated cities. **The matching is
exponential, so the program is not O(n^3).** It tries every pairing, (m-1)!!
of them for m odd vertices. Edmonds' blossom algorithm would be polynomial.

The spanning tree is the stream stage. It is Prim's algorithm over
`read_file(..).permutations_with_replacement(2)`: the first city of a pair
names the round, the second is one city outside the tree, and one item updates
that city's cheapest edge and the round's pick. Ties go to the lowest ids. The
`joined` mask is a `u128`, so an instance has at most 128 cities, with ids
`0..N`.

The fold's state is a `Vec<Slot>`. `cheapest` is indexed by city id and holds
the cheapest edge from the tree to that city. `picked` is indexed by round and
holds the edge of the tree chosen in it. `round` is indexed by city id and
holds the round that city's row opened, so an item finds its round without a
search. One `struct` cannot hold the whole state with a field for each list,
because a Marigold `struct` is `Copy` and a `Vec` is not.

## What stays in functions

- `cheapest_pairs` searches the pairings by recursion. Which vertices are odd
  is known only after the tree, and no stage can turn one folded value into a
  new stream whose length depends on the data. No proposed extension covers
  that ([#498](https://github.com/DominicBurkart/marigold/issues/498)). With
  such a stage, [#499](https://github.com/DominicBurkart/marigold/issues/499)
  E2 `orderings` would enumerate the pairings.
- `euler_circuit` loops until every edge is used
  ([#429](https://github.com/DominicBurkart/marigold/issues/429), #499 E6).

## Analyzer

With the number of cities named, the time class is O(n^2). That covers the
tree stream only: the matching and the circuit are inside functions, whose
cost is not counted
([#416](https://github.com/DominicBurkart/marigold/issues/416)), and there is
no exponential class
([#435](https://github.com/DominicBurkart/marigold/issues/435)). Space is
reported as O(n) and omits the edges held by the fold
([#501](https://github.com/DominicBurkart/marigold/issues/501)).

## Tests

A checker in Rust, on the shared cities and on random instances of 2 to 11
cities with shuffled rows, compares the tree's weight with Kruskal's algorithm
and the matching's with a dynamic program over subsets. It also rebuilds the
tree by scanning every crossing edge each round, and the tour by a recursive
lowest-neighbour circuit, both starting at the city in the first row, so
tie-breaks are checked. On the shared cities the tour is within 3/2 of the
optimum.

`tests/tsp_christofides_start_inputs.rs` runs one fixed instance of five cities
whose first row is city 3 and whose rows are out of id order. It fails if the
fold takes a row's id for the round that row opened.

## Bench

`tsp_christofides/10000_pairs`: one run pushes 10,000 pairs through the stream in
260 µs, 26 ns per pair
(2026-12-25, 1-minute load below 20), from `examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^tsp_christofides/'
```

The bench writes 100 cities on four straight arms to a temporary directory, so
the tree has four odd vertices and three pairings. That keeps the exponential
matching small: the same stream length takes 295 µs in nearest neighbour. On
an instance with many odd vertices the run time would be in the matching.

## Mutants

Each mutant was applied, run with `cargo test -p algorithms --features io`
(the test targets of this program), and removed.

Killed: the maximum matching; even vertices matched; the farthest edge per
city; y ignored; no shortcut; the matching left out of the circuit; ties that
ignore ids; the highest neighbour first in the circuit; the row id in place of
the round.

[chr-wiki]: https://en.wikipedia.org/wiki/Christofides_algorithm
[chr-report]: https://apps.dtic.mil/dtic/tr/fulltext/u2/a025602.pdf
