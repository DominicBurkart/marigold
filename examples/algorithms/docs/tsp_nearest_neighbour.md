# tsp_nearest_neighbour

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: the Wikipedia article [Nearest neighbour algorithm][nn-wiki]. The
  Wikipedia article [Travelling salesman problem][tsp-wiki] says that
  Rosenkrantz et al. showed the factor is Theta(log |V|) for instances that
  satisfy the triangle inequality, citing Rosenkrantz, Stearns and Lewis,
  "Approximate algorithms for the traveling salesperson problem", 15th Annual
  Symposium on Switching and Automata Theory, 1974
  ([doi:10.1109/SWAT.1974.4][nn-swat]; the page numbers 33-42 come from
  Crossref, not from Wikipedia), and lists their "An Analysis of Several
  Heuristics for the Traveling Salesman Problem", SIAM Journal on Computing,
  1977 ([doi:10.1137/0206041][nn-siam]). The TSP article gives issue 5 for
  that paper; Crossref gives volume 6, issue 3, pages 563-581, September 1977,
  and this file follows Crossref. The nearest-neighbour article itself does
  not mention that bound.
- Canonical complexity: Theta(N^2) time (the Wikipedia infobox)

## Program

The stream is every ordered pair of cities:
`read_file(..).permutations_with_replacement(2)`, N^2 items in row order. The
first city of a pair names the step and the second is one candidate for it.
The fold keeps one `Leg` per step: the city the tour is at, the best candidate
seen so far, and the cities already visited as a bit mask. Each item does one
comparison, so no loop over cities is left in a function. When the first city
of a pair changes, the previous step is final and a new `Leg` starts.

The start is the first city of the file. Ties go to the lowest city id. The
mask is a `u128`, so an instance has at most 128 cities, with ids `0..N`.
The program relies on `permutations_with_replacement` emitting all pairs of
one first city before the next one.

The cities are in `data/tsp/cities.csv`.

## Analyzer

With the number of cities named, the stage counts are `$n`, `$n`, `$n^2`, and
the time class is O(n^2), the canonical class. Space is reported as O(n),
which is the input buffered by `permutations_with_replacement`. The vector the
fold holds is not counted
([#501](https://github.com/DominicBurkart/marigold/issues/501)). Without a
name the classes are unknown.

## Tests

On the ten shared cities and on random instances of 2 to 13 cities with
shuffled rows, a checker asserts that the tour starts at the first row, that
every step goes to a nearest unvisited city, that ties go to the lowest id, and
that the reported length is the length of the closed tour. On the shared cities
the first step is a tie between cities 1 and 2.

## Bench

`tsp_nearest_neighbour/10000_pairs`: one run pushes 10,000 pairs through the
stream in 600 µs, 60 ns per pair
(2026-12-24, 1-minute load below 20), from `examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^tsp_nearest_neighbour/'
```

The bench does not use the ten shared cities, which give only 100 pairs. It
writes 100 cities to a temporary directory and runs the program there.

## Mutants

Each mutant was applied, run with `cargo test -p algorithms --features io`
(the test targets of this program), and removed.

Killed by the step checker: ties going to the last candidate; the farthest
city; no visited test; no closing edge; y ignored in distances;
`combinations(2)` for the pairs.

[nn-wiki]: https://en.wikipedia.org/wiki/Nearest_neighbour_algorithm
[tsp-wiki]: https://en.wikipedia.org/wiki/Travelling_salesman_problem
[nn-swat]: https://doi.org/10.1109/SWAT.1974.4
[nn-siam]: https://doi.org/10.1137/0206041
