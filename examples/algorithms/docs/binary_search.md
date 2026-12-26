# binary_search

- Issue: [#412](https://github.com/DominicBurkart/marigold/issues/412)
- Reference: [Binary search algorithm][binary-search]
- Canonical complexity: O(log t) per query over a table of t entries
- Needs `--features io`.

## Program

10,000 queries are read from `data/binary_search/queries.csv` and a `map` finds
the lower bound of each in a sorted table of 1,024 entries: the index of the
first entry that is not less than the target. The table is in
`data/binary_search/table.rs`, which the program and the tests both include.
The `include!` is inside a function, so the analyzer does not see the table. The
proposed
[#499](https://github.com/DominicBurkart/marigold/issues/499) E4 could replace
it: read the table from a file, fold it into one array, and let `fold_each` hand
that array to every query. It would need fixed-length array fields (E8 there,
also proposed) and would copy all 1,024 entries into each query. E4 and E8 are
not implemented.

The table and the queries were made up for this example by a one-off Python
script that is not kept in the repository, using `random.Random(412)`. The
table is 1,020 random values from 10 to 60,000, sorted, plus second copies of
four of them. Six queries are chosen boundary cases. Each of the others is a
table entry, with probability 0.3, or a value from 0 to 61,000.

## What the analyzer reports

With the query count named `n`, the time class is O(n). The halvings inside the
function are not counted
([#416](https://github.com/DominicBurkart/marigold/issues/416)). Without a name
the class is O(?);
[#499](https://github.com/DominicBurkart/marigold/issues/499) E10 would let
the program name its size.

## What Marigold lacks

The loop in `lower_bound` stops on a data-dependent condition
([#429](https://github.com/DominicBurkart/marigold/issues/429)) and runs once
per stream item. `fold_while`
([#499](https://github.com/DominicBurkart/marigold/issues/499) E6) stops a fold
over a whole stream, so it could express one query but not a loop for each of
10,000 queries. The proposed S11, `iterate(step, keep_going, max=k)`
([comment on #502](https://github.com/DominicBurkart/marigold/issues/502#issuecomment-8042729237)),
would express such a loop. It is not implemented.

A test compares every result with a linear count of the smaller entries, and a
property test does the same for random queries.

## Bench

`binary_search/10000_queries`: one run pushes 10,000 items through the stream in
1.95 ms, 195 ns per item (2026-12-24, 1-minute load below 20), from
`examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^binary_search/'
```

The time includes reading and parsing the CSV file.

## Mutants

Each mutant was applied to the program, run with
`cargo test -p algorithms --features io`, and removed.

Killed by the linear count: `<=` for `<`; `middle + 2`; `middle - 1`; a search
that starts at 1 or ends one entry early; stopping one halving early. The
property test also kills these, though not the start at 1 on every run: that
mutant changes the result only for a target at or below the first table entry,
12, which the test seldom draws. A reviewer saw it fail in 9 of 40 runs.

`(low + high) / 2` survives. It is equivalent for a table of this size.

[binary-search]: https://en.wikipedia.org/wiki/Binary_search_algorithm
