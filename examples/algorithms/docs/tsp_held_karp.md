# tsp_held_karp

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: Held and Karp 1962 and Bellman 1962, below, and
  [Held-Karp algorithm][held-karp]
- Canonical complexity: O(2^n n^2)

## Program

The stream is every transition of the dynamic program. `range(0, 102400)`
numbers the triples (set of visited cities, city the path ends at, next city)
for ten cities: 1024 sets by 10 by 10. `map` decodes a number, `filter` keeps
the 11,530 triples that extend a path, and `fold` applies one relaxation each.
Sets are visited in increasing order, so a set's paths are final before they
are extended. Returning to city 0 is a transition like any other, so the
answer is one table cell and no function loops over cities.

The fold's state is a `Vec<Path>` indexed by set and end city. Each cell also
carries the city it ends at, which is how a step finds the distance. The fold
moves the vector and does not copy it.

The cities are in `data/tsp/cities.csv`. The function that builds the empty
table reads that file, because no stage can hand a stream to a fold's initial
state. The function uses `std::fs`, so the analyzer does not see this input,
and the bench includes the read. The proposed
[#499](https://github.com/DominicBurkart/marigold/issues/499) E4 would cover it:
a stream of its own folds the file into one value, and `fold_each` over that one
row hands the value to every transition. The fold would take the city table from
the first transition it sees, so the empty table would no longer need the file.
The cost is one copy of the value in each item. The value has a fixed size, so
it would also need the arrays of E8. Neither is implemented. The number of
cities, ten, is written in the program, and that function panics on any other
number of rows.

## What Marigold lacks

- There is no source of subsets and no product of streams, so the three
  parts of a transition are decoded from one index.
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E1 `subsets` and
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S9 `cross`
  would replace the decoding and most of the filter.
- The size is a constant, so the analyzer reports O(1)
  ([#415](https://github.com/DominicBurkart/marigold/issues/415));
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E10
  would name it. There is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
- The table of 10,240 cells held by the fold is reported with no size
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)).

## Tests

Enumeration of every tour, in Rust, is the oracle: on the shared cities and on
random ten-city instances. A separate test gives the program nine, ten and
eleven rows and expects an answer for ten only.

## Bench

`tsp_held_karp/102400_transitions`: one run pushes 102,400 numbers through the
stream in 505 µs, 4.9 ns per number
(2026-12-24, 1-minute load below 20), from `examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^tsp_held_karp/'
```

## Mutants

Each mutant was applied, run with `cargo test -p algorithms --features io`
(the test targets of this program), and removed.

Killed by enumeration: y ignored in distances; the last relaxation winning
instead of the shortest; the answer read from another set. `range(0, 102300)`
fails only the analyzer pin, because the dropped numbers are not paths that
reach the answer.

Survived, and cannot change the answer: removing from the filter the test that
skips closed tours, or the test that the next city is unvisited. With
distances that obey the triangle inequality, those relaxations never shorten a
cell that the answer reads. The filter only saves work.

References for Held-Karp, as listed in the Wikipedia article (which gives no
DOI or URL for either):

- Richard Bellman, "Dynamic programming treatment of the travelling salesman
  problem", Journal of Assoc. Computing Mach. 9, 1962.
- Michael Held and Richard M. Karp, "A dynamic programming approach to
  sequencing problems", Journal for the Society for Industrial and Applied
  Mathematics 1:10, 1962.

[held-karp]: https://en.wikipedia.org/wiki/Held%E2%80%93Karp_algorithm
