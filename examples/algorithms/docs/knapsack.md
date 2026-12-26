# knapsack

- Issue: [#409](https://github.com/DominicBurkart/marigold/issues/409)
- Reference: [Knapsack problem](https://en.wikipedia.org/wiki/Knapsack_problem)
- Canonical complexity: O(n * W) time, O(W) space

## Program

The stream is the table of the dynamic program: one item per pair of an object
and a capacity, 20 objects by 501 capacities. Each stream item does one update
of the row of best values. Capacities are visited from 500 down to 0, so the
row is updated in place and each object is taken at most once. A final `map`
reads the best value at full capacity.

The objects and the capacity are in `data/knapsack/`. The program and the
tests include the same two files. Each `include!` is inside a function, so the
analyzer does not see the objects or the capacity. The proposed
[#499](https://github.com/DominicBurkart/marigold/issues/499) E4 could replace
both: read them from files, fold them into one value, and let `fold_each` hand
it to every cell. It would need fixed-length array fields (E8 there, also
proposed) and would copy the objects into each cell. The bound of the `range`
would still be written out. E4 and E8 are not implemented.

The instance was made up for this example by a one-off Python script that is
not kept in the repository. Each object has a weight from 23 to 97 and a value
1 to 40 above its weight, drawn with `random.Random(3)`. The capacity is 500.
The seed is the first for which each of these changes the best value: dropping
the first object, dropping the last, allowing repeats, and lowering the
capacity to 499.

## What Marigold lacks

- There is no stage that pairs two streams, so the two dimensions are decoded
  from one `range` index, and its bound `10020` is written out.
  [#502](https://github.com/DominicBurkart/marigold/issues/502) S9 `cross`
  would replace the decoding.
- The analyzer reports O(1) time because the size is a constant
  ([#415](https://github.com/DominicBurkart/marigold/issues/415)). Naming it is
  [#499](https://github.com/DominicBurkart/marigold/issues/499) E10.
- The row of 501 values held by the fold is reported with no size
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)).

The instance is compiled into the program, so the tests cannot vary it at run
time. A test compares the program with the best of all 2^20 subsets.

## Bench

`knapsack/10020_cells`: one run pushes 10,020 items through the stream in
105.9 µs, 10.6 ns per item (2026-12-24, 1-minute load below 20), from
`examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^knapsack/'
```

## Mutants

Each mutant was applied to the program, run with
`cargo test -p algorithms --features io`, and removed.

Killed by the subset oracle: 501 fewer cells; capacity decoded ascending;
`>` for `>=` in the fit test; the row value dropped from the candidate; a row
starting at 1; the answer read one short of the capacity; the last object never
taken.

`range(0, 10019)` fails only the analyzer pin. It drops the cell of the last
object at capacity 0, which no object fits, so the output is the same.
