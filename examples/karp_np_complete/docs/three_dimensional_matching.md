# three_dimensional_matching

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 17, 3-dimensional matching. Karp states it as: given a
  finite set T and a set U of triples over T, is there a subset W of U with
  |W| = |T| in which no two triples agree in any coordinate? Reference:
  Richard M. Karp, "Reducibility among combinatorial problems", in Complexity
  of Computer Computations, 1972, and [3-dimensional matching][wiki].
- Question decided: with T = {0, 1, 2, 3}, do the triples in
  `programs/three_dimensional_matching/triples.csv` contain 4 triples of
  which no two agree in any coordinate?
- Output: one item, the ids of such a matching, when the answer is yes; no
  item when it is no. Of all matchings the one with the lowest ids is
  returned.
- Canonical candidate count: C(n, k). Here n = 24 and k = 4, so 10,626.
- Analyzer, with the input bound to `n`: `C($n, 4)` items after
  `combinations(4)`, time class `O(C(n,4))`.

## Program

```text
read_file("triples.csv", csv, struct=Triple)
    .ok_or_panic()
    .combinations(4)
    .filter(is_matching)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every 4-subset of the triples is one item.
`is_matching` judges one candidate by testing its six pairs with
`share_a_coordinate`. `keep_first_n` keeps one witness; `lowest_ids` is a
total order, so the witness does not depend on the build.

The size of T is fixed at 4 in the program text, because `combinations`
takes a literal and the candidate type is `[Triple; 4]`.

## Instance

`triples.csv` has one row per triple: `id`, and the coordinates `x`, `y` and
`z`. Ids are the row numbers from 0. A candidate carries its own coordinates,
and `is_matching` needs no data from outside the stream.

The program does not check that a coordinate is below 4. Four such triples
use every element of T in each coordinate only when all coordinates are in
range, so `instance_is_a_set_of_triples_with_coordinates_in_range` checks
the range for the file, and that no triple appears twice.

The instance is a fixed set of 24 of the 64 possible triples. It contains
three matchings. The program and the oracle both read the file.

The instance was made up for this example and is not taken from a benchmark
library. A one-off Python script, not kept in the repository, drew 24 of the
64 triples with `random.Random(seed).sample`. It kept the first seed from 0
(seed 25) that gave exactly three matchings, the lowest of which does not
use row 0.

## Tests

`tests/three_dimensional_matching.rs`, built with the `io` feature.

- The oracle assigns a triple to each `x` from 0 to 3 in turn, skips triples
  whose `y` or `z` is taken, collects every complete matching and returns
  the one with the lowest sorted ids. It never compares two triples and
  never builds a 4-subset of the rows.
- `returns_the_lowest_matching_that_assignment_finds` compares the program
  with the oracle on the instance and asserts that the answer is yes.
- `witness_uses_every_element_of_each_set_once` checks the witness without
  the oracle: in each coordinate its triples take the values 0, 1, 2, 3.
- `matches_assignment_on_random_triples` writes random sets of 0 to 20
  distinct triples to a temporary directory and runs the program on each
  with `run_in`. These include sets with no matching and sets of fewer than
  4 triples.
- `candidate_count_is_n_choose_k` binds the input size to `n` and asserts
  that the analyzer reports `C($n, 4)` after `combinations(4)`, that it
  evaluates to C(24, 4) for the instance, and that the time class is
  `OCombinatorial(4)`.
- `pushes_at_least_ten_thousand_candidates` asserts that C(n, 4) for the
  instance is at least 10,000.

## Bench

`three_dimensional_matching` in `karp_np_complete_bench` pushes 10,626
candidates per run. Local Criterion median on 2026-12-24: 254 µs per run,
24 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The machine was running other jobs at a load average of about
17, so read this as an upper bound.

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --features io
--test three_dimensional_matching --no-fail-fast` and reverted.

Killed by `returns_the_lowest_matching_that_assignment_finds`,
`witness_uses_every_element_of_each_set_once` and the random-triples test:

- `a.x == b.x &&` in `share_a_coordinate`
- `a.y == b.y &&` in `share_a_coordinate`
- each of the three comparisons removed from `share_a_coordinate`
- `a.z == b.y` in `share_a_coordinate`
- `share_a_coordinate(a, b)` without the `!` in `is_matching`
- `candidate[i + 2..]` in `is_matching`
- either `all` in `is_matching` changed to `any`
- `triple.id + 1` in `ids`

Killed by `returns_the_lowest_matching_that_assignment_finds` and the
random-triples test:

- `a.cmp(b)` in `lowest_ids`

Killed by the three tests of the first group and by
`candidate_count_is_n_choose_k`:

- `filter(is_matching)` removed
- `keep_first_n(2, lowest_ids)`

Killed only by `candidate_count_is_n_choose_k`, because the witness is
unchanged:

- `permutations(4)` in place of `combinations(4)`
- `ok()` in place of `ok_or_panic()`

Killed by `instance_is_a_set_of_triples_with_coordinates_in_range`:

- `x` of triple 0 set to 4 in `triples.csv` (also killed by
  `returns_the_lowest_matching_that_assignment_finds` and
  `witness_uses_every_element_of_each_set_once`)
- triple 1 made a copy of triple 0 in `triples.csv`

No mutant survived.

## Missing abstractions

Extension numbers are from the design issue
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- E5 `take(k)`: the program needs one witness. `keep_first_n(1,
  lowest_ids)` stands in for `take(1)`, and reads all C(n, 4) candidates
  where `take(1)` would stop at the first.
- The check itself needs no extension: a candidate carries its coordinates,
  so `is_matching` sees everything it judges.
- The size of T is a literal, in `combinations(4)` and in `[Triple; 4]`. In
  Karp's form it comes from the instance. #499 gives that form as E1
  `subsets()`, E4 `fold_each` over the triples to read a candidate back, and
  E7.
- Nothing in the program ties a coordinate to T. A stream of the elements of
  T, checked with `all_of`, would replace the range test on the file.
- `read_file` takes a literal path, so a program cannot be pointed at another
  instance. `build.rs` resolves the path against a directory argument to make
  `run_in` possible.

[wiki]: https://en.wikipedia.org/wiki/3-dimensional_matching
