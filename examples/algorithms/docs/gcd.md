# gcd

- Issue: [#410](https://github.com/DominicBurkart/marigold/issues/410)
- Reference: [Euclidean algorithm](https://en.wikipedia.org/wiki/Euclidean_algorithm)
- Canonical complexity: O(log(min(a, b))) per pair
- Needs `--features io`.

## Program

10,000 pairs are read from `data/gcd/pairs.csv` and a `map` applies Euclid's
algorithm to each. The file holds the consecutive Fibonacci pair that takes the
most steps in `u32`, in both orders, and pairs with zero operands.

The pairs were made up for this example by a one-off Python script that is not
kept in the repository. The first seven are written by hand. Each of the other
9,993 is two random multiples of one random factor from 1 to 5,000, drawn with
`random.Random(410)`.

## What the analyzer reports

With the pair count named `n`, the time class is O(n). The Euclidean steps
inside the function are not counted
([#416](https://github.com/DominicBurkart/marigold/issues/416)). Without a name
the class is O(?);
[#499](https://github.com/DominicBurkart/marigold/issues/499) E10 would let
the program name its size.

## What Marigold lacks

The loop in `euclid` stops on a data-dependent condition
([#429](https://github.com/DominicBurkart/marigold/issues/429)) and runs once
per stream item. `fold_while`
([#499](https://github.com/DominicBurkart/marigold/issues/499) E6) stops a fold
over a whole stream, so it could express one pair but not a loop for each of
10,000 pairs. The proposed S11, `iterate(step, keep_going, max=k)`
([comment on #502](https://github.com/DominicBurkart/marigold/issues/502#issuecomment-8042729237)),
would express such a loop. It is not implemented.

A test compares every result with a binary GCD. A property test compares random
pairs with a search over all candidate divisors.

## Bench

`gcd/10000_pairs`: one run pushes 10,000 items through the stream in
2.19 ms, 219 ns per item (2026-12-24, 1-minute load below 20), from
`examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^gcd/'
```

The time includes reading and parsing the CSV file.

## Mutants

Each mutant was applied to the program, run with
`cargo test -p algorithms --features io`, and removed.

Killed by the binary GCD test: stopping at `b > 1`; `/` for `%` (some pairs
then never terminate, and the test was killed by hand); a result of at least 1;
the second operand replaced by the first; a `filter` that drops results of 1.
The property test also killed all of these except `/` for `%` and the result of
at least 1.
