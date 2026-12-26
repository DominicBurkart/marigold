# tsp_genetic

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: John Holland, "Adaptation in Natural and Artificial Systems", MIT
  Press, 1992 (the edition the Wikipedia article lists;
  [doi:10.7551/mitpress/1090.001.0001][ga-doi]), and the Wikipedia article
  [Genetic algorithm][ga-wiki]. Order crossover (OX1) follows the Wikipedia
  article [Crossover (evolutionary algorithm)][ox-wiki], which attributes it to
  Davis and cites Lawrence Davis, "Handbook of Genetic Algorithms", Van
  Nostrand Reinhold, 1991.
- Canonical complexity: O(G P n) for G generations, population P and n cities
- Instance, random draws and tests:
  [shared notes](tsp_metaheuristics_shared_notes.md)

## Program

The stream is every gene of every child: 150 generations of 16 slots of 10
genes, `range(0, 24000)`. `map` decodes a number into the slot, the offset and
the child's two tournaments, two cuts and mutation. `filter` drops slot 0,
which holds the previous generation's best tour. `fold` breeds: the first gene
of a child picks the first parent and copies its segment, each gene considers
one city of the second parent, and the last gene mutates and measures the
child. The last child of a generation turns the children into the parents.

The first population is 16 shuffles of the city file. A child is mutated, by
swapping two cities, with probability 20 percent. Tournaments have two entrants
and the first wins a tie.

The seed is 987654322. With 987654321 the best tour after 150 generations has
length 86; the optimum is 84.

## What stays in functions

- Picking a parent and copying its segment, and measuring the child, once per
  child; promoting the children and finding the best parent, once per
  generation. Each needs the whole generation before it. That is a repetition
  of one pipeline, which
  [#502](https://github.com/DominicBurkart/marigold/issues/502) lists as not
  proposed. Its S10, a fold over each run of equal keys, starts every run
  afresh, so it cannot see the parents.
- Building the first population, because no stage can pass a stream into a
  fold's initial state.

No proposed extension covers the first
([#498](https://github.com/DominicBurkart/marigold/issues/498)). For the second,
the proposed
[#499](https://github.com/DominicBurkart/marigold/issues/499) E4 would bring the
city table into the stream: fold the file into one value, let `fold_each` hand
it to every item, and build the population in the fold from the first item it
sees. The building itself would stay in a function. E4 would also need the
arrays of E8. Neither is implemented.

The initial state also reads the city file in a function; see the
[shared notes](tsp_metaheuristics_shared_notes.md).

## Analyzer

See the shared notes. The canonical O(G P n) is not reported
([#415](https://github.com/DominicBurkart/marigold/issues/415),
[#416](https://github.com/DominicBurkart/marigold/issues/416)).

## Bench

`tsp_genetic/24000_genes`: one run pushes 24,000 numbers through the stream in
931 µs, 39 ns per number (2026-12-25, 1-minute load below 20), from
`examples/algorithms`.

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^tsp_genetic/'
```

## Mutants

Each mutant was applied to the program and run with
`cargo test -p algorithms --features tokio,io`, then removed.

Killed by the loop-based search: either tournament tie or comparison reversed;
a mutation rate of 21 or 0 percent; scanning the second parent from the wrong
position; no elite or the worst as elite; another seed. 149 generations fails
only the analyzer pin.

Survived: breeding slot 0 too, whose child is then overwritten by the elite;
and returning the first member instead of the best, which is the same tour once
the population has converged, as it had on every instance tried.

[ga-doi]: https://doi.org/10.7551/mitpress/1090.001.0001
[ga-wiki]: https://en.wikipedia.org/wiki/Genetic_algorithm
[ox-wiki]: https://en.wikipedia.org/wiki/Crossover_(evolutionary_algorithm)
