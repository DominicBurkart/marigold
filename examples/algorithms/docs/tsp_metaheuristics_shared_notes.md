# TSP metaheuristics: shared notes

Simulated annealing, the genetic algorithm and the ant colony read the ten
cities from `data/tsp/cities.csv`. The coordinates are carried over from the
earlier versions of the TSP examples, where their origin was not recorded.
Distances are Manhattan distances. Each returns the best tour it saw and its
length, and `src/tsp.rs` asserts that the tour is optimal for the file.

The number of cities, ten, is written in all three programs, so the file must
have exactly ten rows with ids 0 to 9. The number of items in each `range` and
the seed are written in them too.

Numbers such as #499 E10 or #502 S10 name a stage or feature proposed in
[#499](https://github.com/DominicBurkart/marigold/issues/499) or
[#502](https://github.com/DominicBurkart/marigold/issues/502). None exists
yet.

## Random draws

A draw is a hash of a counter (the SplitMix64 finaliser over the counter plus
a seed), and the counter is computed from the item's index. No generator state
passes from one item to the next, so a `map` can build a complete proposal,
gene or candidate from a number.

## The city file

A fold's initial state comes from a function, and no stage can pass a stream
into it, so that function reads the file with `std::fs`. The analyzer does not
see this input, and the benches include the read.

The proposed
[#499](https://github.com/DominicBurkart/marigold/issues/499) E4 would cover it:
fold the file into one value and let `fold_each` hand it to every item, so that
the fold builds its starting state from the first item it sees. The cost
is one copy of the value in each item. It would also need the arrays of E8.
Neither is implemented.

## What the analyzer reports

Every size is a constant, so the time class is O(1)
([#415](https://github.com/DominicBurkart/marigold/issues/415)); #499 E10
would name the sizes. The work a fold step does over its state is not counted
([#416](https://github.com/DominicBurkart/marigold/issues/416)), and the state
has no size ([#501](https://github.com/DominicBurkart/marigold/issues/501)).

## Handing a tour, population or colony on

Each program improves state that one item leaves for the next, so a `fold`
carries it. The states hold lists. A Marigold `struct` is `Copy` and cannot,
so each state is a boxed tuple of vectors of named structs.

## Tests

Each program is compared with a loop-based version of the same search in its
`oracle` module, on the shared cities and on random ten-city instances. The
oracle holds whole tours, measures each in full and draws from the same hash,
so it is not an independent method.
Each result is also checked on its own: every city once, the reported length
equal to the tour's, and no shorter than the optimum found by enumeration.
That these searches reach the optimum on the shared cities is true of the
chosen seeds and is not a property of the algorithms.
