# tsp_brute_force

- Issue: [#406](https://github.com/DominicBurkart/marigold/issues/406)
- Reference: [Travelling salesman problem, exact algorithms][tsp-exact]
- Canonical complexity: O(n!) ((n-1)! distinct tours from a fixed start)

## Program

The stream is every ordering of the cities:
`read_file(..).permutations(10)`. `map(tour_length)` measures the closed tour
of one ordering and `fold` keeps the shortest. All coordinates arrive in the
items.

The program visits 10! = 3,628,800 orderings, which is each distinct tour 20
times: ten starting cities and two directions. Fixing the start would need the
first city outside the stream, because `permutations` cannot hold one item in
place. No proposed extension covers that
([#498](https://github.com/DominicBurkart/marigold/issues/498)). The number of
cities is written in the program, in `permutations(10)` and `[City;10]`, so it
solves ten-city instances only.
[#499](https://github.com/DominicBurkart/marigold/issues/499) E2 `orderings`
would take the length from the input.

Any other number of rows stops the program with a panic. Without the check,
nine rows give no orderings and the fold's seed comes back as a length, and
eleven rows give the shortest tour of some ten of them. The check is in
`no_tour`, the fold's seed, which reads the file a second time and counts its
rows, because no stage can pass the count to it
([#498](https://github.com/DominicBurkart/marigold/issues/498)).

## Analyzer

With the number of cities named, the count after `permutations` is
`P($n, 10)`, the class is `n!/(n-10)!` and the exact time is
`O(3n!/(n-10)! + n)`. That is n! only at n = 10. The factorial class of the
algorithm cannot be expressed while the length is a literal
([#435](https://github.com/DominicBurkart/marigold/issues/435), #499 E2).
Space is O(n), the collected cities.

## Tests

A dynamic program over city subsets, in Rust, is the oracle: on the ten shared
cities and on random ten-city instances with shuffled rows and coordinates up
to 100,000,000. A separate test gives the program nine, ten and eleven rows and
expects an answer for ten only.

## Bench

`tsp_brute_force/3628800_tours`: one run pushes 3,628,800 orderings through the
stream in 237 ms, 65 ns per ordering
(2026-12-24, 1-minute load below 20), from `examples/algorithms`:

```sh
cargo bench --bench algorithms_bench --features tokio,io -- '^tsp_brute_force/'
```

## Mutants

Each mutant was applied, run with `cargo test -p algorithms --features io`
(the test targets of this program), and removed.

Killed by the dynamic program: distances to the second next city; the longest
tour; the closing edge dropped; y ignored; a fold seed of 90 in place of the
largest `u32`.

[tsp-exact]: https://en.wikipedia.org/wiki/Travelling_salesman_problem#Exact_algorithms
