# tsp_ant_colony

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: Dorigo, Maniezzo and Colorni, "Ant system: optimization by a
  colony of cooperating agents", IEEE Transactions on Systems, Man, and
  Cybernetics, Part B 26(1):29-41, 1996,
  [doi:10.1109/3477.484436][aco-doi], and the Wikipedia article
  [Ant colony optimization algorithms][aco-wiki]
- Canonical complexity: O(I m n^2) for I iterations, m ants and n cities
- Instance, random draws and tests:
  [shared notes](tsp_metaheuristics_shared_notes.md)

## Program

The stream is every city that every ant considers at every step: 200
iterations of 8 ants by 10 steps by 10 cities, `range(0, 160000)`. `map`
decodes a number into the ant, step, candidate and draw, `filter` keeps one
item for the first step, which places the ant on a drawn city, and `fold`
weighs one candidate.

An unvisited city replaces the ant's choice with probability `w / total`,
where `w` is its weight and `total` the weights seen so far in this step. This
picks each city with probability proportional to its weight in one pass, so no
function loops over cities to choose a step. The weight is the pheromone times
`1000000 / d^2`.

After the last ant of an iteration the pheromone falls to 90 percent, with a
floor of 10, and every ant adds `100000 / length` to each edge of its tour.
All ants of an iteration read the same pheromone.

The seed is 24680.

## What stays in functions

Evaporating the 100 trails, measuring the 8 tours and depositing on them is a
loop, run once per iteration. An iteration reads everything the one before it
left, so it is a repetition of one pipeline, which
[#502](https://github.com/DominicBurkart/marigold/issues/502) lists as not
proposed. Its S10, a fold over each run of equal keys, starts every run afresh,
so it cannot choose a city from the pheromone and the previous choice. No
proposed extension covers this
([#498](https://github.com/DominicBurkart/marigold/issues/498)).

The initial state also reads the city file in a function; see the
[shared notes](tsp_metaheuristics_shared_notes.md).

## Analyzer

See the shared notes. The canonical O(I m n^2) is not reported
([#415](https://github.com/DominicBurkart/marigold/issues/415),
[#416](https://github.com/DominicBurkart/marigold/issues/416)).

## Bench

`tsp_ant_colony/160000_candidates`: one run pushes 160,000 numbers through the
stream in 3.66 ms, 23 ns per number (2026-12-25, 1-minute load below 20), from
`examples/algorithms`.

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^tsp_ant_colony/'
```

## Mutants

Each mutant was applied to the program and run with
`cargo test -p algorithms --features tokio,io`, then removed.

Killed by the loop-based search: no evaporation; a floor of 2000; no distance
in the weight; depositing in one direction; always taking the last candidate;
allowing visited cities; evaporating after every ant; another seed; replacing
the best tour on a tie. 199 iterations and dropping the `filter` fail only the
analyzer pins. None of these survived.

[aco-doi]: https://doi.org/10.1109/3477.484436
[aco-wiki]: https://en.wikipedia.org/wiki/Ant_colony_optimization_algorithms
