# quicksort

- Issue: [#413](https://github.com/DominicBurkart/marigold/issues/413)
- Reference: Hoare, "Quicksort", The Computer Journal 5:1, 1962, pp. 10-16
  (doi 10.1093/comjnl/5.1.10), [Wikipedia][quicksort]
- Canonical complexity: O(k log k) average and O(k^2) worst per row of k values
- Needs `--features io`.

## Program

10,000 rows of eight values are read from `data/quicksort/rows.csv`, and a
`map` quicksorts each row: a Lomuto partition with the last element as pivot,
then a recursive call on each side of the pivot. Each value is its own field,
because a `struct` field cannot be an array. The file holds sorted and reversed
rows, a row of equal values, rows with duplicates and the `u32` extremes.

The rows were made up for this example. The first five are written by hand.
The other 9,995 hold values from 0 to 99, drawn with Python's
`random.Random(498)`. The generator is not kept in the repository.

## What the analyzer reports

With the row count named `n`, the time class is O(n). The comparisons and swaps
inside the function are not counted
([#416](https://github.com/DominicBurkart/marigold/issues/416)). Without a name
the class is O(?);
[#499](https://github.com/DominicBurkart/marigold/issues/499) E10 would let
the program name its size.

## What Marigold lacks

Each row's partition loop and recursion run inside a function, for a number of
steps that depends on the data
([#429](https://github.com/DominicBurkart/marigold/issues/429)). The stream has
one item per row, so every item sorts a row. A stream of partition steps would
need its length fixed before the run, and would carry items with nothing to do.
`fold_while` ([#499](https://github.com/DominicBurkart/marigold/issues/499) E6)
stops a fold over a whole stream, so it cannot loop separately for each row.

Two proposals would move the loop into the pipeline, and neither is
implemented:

- S11, `iterate(step, keep_going, max=k)`
  ([comment on #502](https://github.com/DominicBurkart/marigold/issues/502#issuecomment-8042729237)),
  would apply one step function to each row until no slice is left to sort. A
  work list of those slices would replace the recursion.
- [#499](https://github.com/DominicBurkart/marigold/issues/499) E8, array
  fields, would let the step's state hold the row and a fixed-capacity work
  list. As proposed, only `u8` array fields can be read from CSV, so the input
  would keep one field per value.

A test compares every row with `slice::sort`, and a property test does the same
for random rows, including duplicates, sorted and reversed rows.

## Bench

`quicksort/10000_rows`: one run pushes 10,000 items through the stream in
3.45 ms, 345 ns per item (2026-12-25, 1-minute load about 13), from
`examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^quicksort/'
```

The time includes reading and parsing the CSV file.

## Mutants

Each mutant was applied to the program, run with
`cargo test -p algorithms --features io`, and removed.

Killed by both the fixed-rows test and the property test: `>` for `<`; a store index
that does not advance; a partition scan that starts at 1 or ends one element
early; no final pivot swap, or a swap to the start; slices of two values left
unsorted; no recursion below the pivot, or none above it. Keeping the pivot in
the upper slice overflows the stack in both.

`<=` for `<` survives: equal values may sit on either side of the pivot.

[quicksort]: https://en.wikipedia.org/wiki/Quicksort
