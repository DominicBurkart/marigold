# tsp_two_opt_or_opt

Best-improvement local search with 2-opt and Or-opt moves. This program was
called `tsp_lkh`, the label used in the issue. It is not LKH.

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: Shen Lin and Brian W. Kernighan, "An Effective Heuristic
  Algorithm for the Traveling-Salesman Problem", Operations Research
  21(2):498-516, 1973 ([doi:10.1287/opre.21.2.498][lk-doi]), and the Wikipedia
  article [Lin-Kernighan heuristic][lk-wiki]; Keld Helsgaun, "An effective
  implementation of the Lin-Kernighan traveling salesman heuristic", European
  Journal of Operational Research 126(1):106-130, 2000
  ([doi:10.1016/S0377-2217(99)00284-2][lkh-doi]), as the Wikipedia article
  cites it; and Keld Helsgaun, "An Extension of the Lin-Kernighan-Helsgaun TSP
  Solver for Constrained Traveling Salesman and Vehicle Routing Problems",
  Technical Report, Roskilde University, 2017, as named on the
  [LKH-3 page][lkh3-page]
- Canonical complexity: no polynomial worst-case bound; one pass over the 2-opt
  neighbourhood is O(n^2)

## Program

The stream is every move of every pass. `range(0, 24000)` numbers 30 passes of
800 move codes: a kind (reversal, or relocation of 1, 2 or 3 cities), two
positions and a direction. `map` decodes, `filter` keeps the first code of
each pass and the 424 legal moves, and `fold` tries one move on the tour the
pass started with, keeping the result if it is strictly shorter than the best
so far. The first code of a pass makes the best tour the current one.

The state is a `Vec<Slot>`, one per tour position, holding the current and the
best city there. The start tour is a shuffle of cities 1 to 9 by a linear
congruential generator with seed 982; city 0 stays first. The function that
builds it reads `data/tsp/cities.csv`, because no stage can hand a stream to a
fold's initial state. The proposed
[#499](https://github.com/DominicBurkart/marigold/issues/499) E4 would cover it:
fold the file into one value and let `fold_each` hand it to every move, so that
the fold builds the start tour from the first move it sees. It would also need
the arrays of E8. Neither is implemented. The move codes are written for ten
cities, and that function panics on any other number of rows.

The moves are a fixed neighbourhood. There is none of the variable-depth
search of Lin-Kernighan and none of the candidate sets of LKH.

## What Marigold lacks

- A stage that stops when a pass improves nothing. The program always runs 30
  passes ([#429](https://github.com/DominicBurkart/marigold/issues/429),
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E6).
- A product of streams, to build the move codes without decoding
  ([#502](https://github.com/DominicBurkart/marigold/issues/502) S9).
- The sizes are constants, so the analyzer reports O(1)
  ([#415](https://github.com/DominicBurkart/marigold/issues/415)). Measuring a
  tour inside the fold's step is not counted
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)), and the
  tour it holds has no size
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)).

## Tests

A second best-improvement search in Rust is the oracle: on the shared cities
and on random ten-city instances. On the shared cities it also checks that the
search has converged before the last pass and that no move shortens the
result.

On the random instances a second check does not repeat the search. The result
must visit every city once from city 0, have the reported length, be no shorter
than the best of all tours, and have no shorter neighbour among its reversals
and relocations, which the test enumerates itself. Another test gives the
program nine, ten and eleven rows and expects an answer for ten only.

The result on the shared cities is a tour of length 84, the optimum; the seed
was chosen to make mutants visible, so this says nothing about typical quality.

## Bench

`tsp_two_opt_or_opt/24000_moves`: one run pushes 24,000 move codes through the
stream in 2.64 ms, 110 ns per code
(2026-12-24, 1-minute load below 20), from `examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^tsp_two_opt_or_opt/'
```

## Mutants

Each mutant was applied, run with `cargo test -p algorithms --features io`
(the test targets of this program), and removed.

Killed by the Rust search: `<=` for `<`; no reversals; no relocations;
relocation of at most 2 cities; segments never reversed; gap range or reversal
range one short; seed 983; no shuffle. Relocation of single cities only gives
the same tour on the shared cities and is killed by the random instances.
`range(0, 4000)`, five passes, fails only the analyzer pin: the search has
converged by then.

[lk-wiki]: https://en.wikipedia.org/wiki/Lin%E2%80%93Kernighan_heuristic
[lk-doi]: https://doi.org/10.1287/opre.21.2.498
[lkh-doi]: https://doi.org/10.1016/S0377-2217(99)00284-2
[lkh3-page]: http://webhotel4.ruc.dk/~keld/research/LKH-3/
