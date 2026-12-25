# tsp_simulated_annealing

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: Kirkpatrick, Gelatt and Vecchi, "Optimization by Simulated
  Annealing", Science 220(4598):671-680, 1983,
  [doi:10.1126/science.220.4598.671][sa-doi], and the Wikipedia article
  [Simulated annealing][sa-wiki]
- Canonical complexity: O(I n) for I proposals on n cities
- Instance, random draws and tests:
  [shared notes](tsp_metaheuristics_shared_notes.md)

## Program

The stream is every proposal. `range(0, 20000)` numbers them, `map` turns a
number into two positions from 1 to 9, a draw and the round, `filter` drops
the proposals whose two positions are equal, and `fold` accepts or rejects one
reversal of the current tour. The change in length comes from the four edges at
the ends of the segment, so no tour is measured after the start.

A proposal that does not lengthen the tour is accepted. A longer one is
accepted with probability `exp(-delta / T)`, where `T` falls linearly from 30
to a floor of 0.0625.

The seed is 12345.

## What stays in functions

Reversing the segment is a loop of at most four swaps, and keeping a new best
tour is a loop over the ten positions. Both work on the tour the fold carries.
No proposed extension covers them
([#498](https://github.com/DominicBurkart/marigold/issues/498)).

The initial state also reads the city file in a function; see the
[shared notes](tsp_metaheuristics_shared_notes.md).

## Analyzer

See the shared notes. The canonical O(I n) is not reported
([#415](https://github.com/DominicBurkart/marigold/issues/415),
[#416](https://github.com/DominicBurkart/marigold/issues/416)).

## Bench

`tsp_simulated_annealing/20000_proposals`: one run pushes 20,000 numbers
through the stream in 649 µs, 32 ns per number (2026-12-25, 1-minute load
below 20), from `examples/algorithms`.

```sh
cargo bench --bench algorithms_bench --features tokio,io -- \
  '^tsp_simulated_annealing/'
```

## Mutants

Each mutant was applied to the program and run with
`cargo test -p algorithms --features tokio,io`, then removed.

Killed by the loop-based search: accepting only improvements; accepting every
move; a start temperature of 3; another seed; reversing one pair too few;
never updating the best tour; 2,000 proposals. Two mutants are caught only by
the analyzer pins and by no run test: `range(0, 19999)`, and removing the
`filter` stage.

Survived: a temperature floor of 2, which left the best tour as it was on every
instance tried; and changing the filter's `<` to `<=`, which lets through
reversals of one city that change nothing.

[sa-doi]: https://doi.org/10.1126/science.220.4598.671
[sa-wiki]: https://en.wikipedia.org/wiki/Simulated_annealing
