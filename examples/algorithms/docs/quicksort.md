# quicksort

- Issue: [#413](https://github.com/DominicBurkart/marigold/issues/413)
- Reference: Hoare, "Quicksort", The Computer Journal 5:1, 1962, pp. 10-16
  (doi 10.1093/comjnl/5.1.10), [Quicksort][quicksort]
- Canonical complexity: O(n log n) average, O(n^2) worst; O(n) space
- Needs `--features io`.

## Program

101 values are read from `data/quicksort/values.csv`, each with its row number
as `position`. `permutations_with_replacement(2)` turns them into 10,201 pairs,
and one `fold` uses that stream in two ways:

- The first 101 pairs hold the first row on the left and every row in order on
  the right, so the fold loads the values from them.
- Each later pair is one step of the sort and makes one comparison: a Lomuto
  partition with the last element as pivot. When a range is done, the same step
  places the pivot and takes the next range from the work list.

The stream is as long as the worst case needs: at most `n (n - 1) / 2`
comparisons in the `n^2 - n` pairs after loading. Once the work list is empty
the remaining pairs do nothing. The bench instance needs 630 comparisons, so
most of its items are such idle steps.

The state is boxed, so the fold moves a pointer for each item. It is a tuple of
the values, the current partition and the work list, because a Marigold
`struct` cannot hold a `Vec`. Array fields
([#499](https://github.com/DominicBurkart/marigold/issues/499) E8) need a
literal length, so they would allow a `struct` only with a fixed capacity in
place of each `Vec`.

For the work list, 64 entries would be enough if the program pushed the larger
part first and handled the smaller one next, which it does not do now. A fixed
array of 64 with a length could then hold it
([#499](https://github.com/DominicBurkart/marigold/issues/499) E8). E8 is
proposed, not implemented.

## What the analyzer reports

With the length named `n`, the time class is O(n^2), the worst case, and the
space class is O(n). It cannot report the average, because the steps that do
work depend on the data
([#429](https://github.com/DominicBurkart/marigold/issues/429)). Without a name
the class is O(?);
[#499](https://github.com/DominicBurkart/marigold/issues/499) E10 would let
the program name its size.

## What Marigold lacks

- `fold_while` ([#499](https://github.com/DominicBurkart/marigold/issues/499)
  E6) would stop when the work list is empty.
- `chain` ([#502](https://github.com/DominicBurkart/marigold/issues/502) S6)
  would load the values and then drive the steps without the pairs, once both
  inputs are mapped to a common `struct`.
- `enumerate` ([#499](https://github.com/DominicBurkart/marigold/issues/499)
  E7) would replace the `position` column.

A test compares the output with `slice::sort`, and a property test does the same
for random, sorted and reversed inputs.

## Bench

`quicksort/10201_element_pairs`: one run pushes 10,201 items through the stream
in 221.5 µs, 21.7 ns per item (2026-12-24, 1-minute load below 20), from
`examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^quicksort/'
```

The time includes reading and parsing the CSV file.

## Mutants

Each mutant was applied to the program, run with
`cargo test -p algorithms --features io`, and removed.

Killed by `slice::sort` and by the property test: `>` for `<`; the pivot
swapped to the start of its range; ranges of two values not sorted, on either
side; a work list that never ends; the first range one short; loading the wrong
element of the pair. `combinations(2)` was also killed by the analyzer pins.

`<=` for `<` survives: equal values may sit on either side of the pivot.
`segment.low <= segment.high` survives: ranges on the work list hold at least
two values.

[quicksort]: https://en.wikipedia.org/wiki/Quicksort
