# subset_sum

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 18, Knapsack. Karp states it as: given integers `a_1` to
  `a_r` and `b`, is there a 0/1 vector `x` with `sum(a_j * x_j) = b`? That is
  the subset sum problem, and the program is named for it. It is not the 0/1
  knapsack optimisation in `examples/algorithms`. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Subset sum problem](https://en.wikipedia.org/wiki/Subset_sum_problem).
- Question decided: does a subset of the 16 integers returned by `numbers()`
  sum to `target()`? The empty subset counts and sums to 0.
- Output: one item, a `Subset` with a bit mask of the chosen positions, their
  count and their sum, when the answer is yes; no item when it is no. Of all
  solutions the one with the fewest members is returned, and among those the
  one with the lowest mask.
- Canonical candidate count: 2^n. Here n = 16, so 65,536.
- Analyzer: 65,536 items after `permutations_with_replacement(16)`, which
  equals 2^16. Time class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 2)
    .permutations_with_replacement(16)
    .map(weigh_instance)
    .filter(hits_target)
    .keep_first_n(1, fewer_members)
    .return
```

The search space is the stream: each item is one 0/1 vector of length 16,
which is Karp's `x`. `weigh` turns one vector into a `Subset`, `hits` judges
it, and `keep_first_n` keeps one witness. `fewer_members` is a total order,
so the witness does not depend on the build.

## Instance

The instance is a constant: `numbers()` and `target()` in the program. The
tests call those two functions, so the oracle reads the same definition and
no test parses the program text. The numbers are 16 integers between -47 and
84 and the target is 300.

The instance was made up for this example and is not taken from a benchmark
library. A one-off Python script, not kept in the repository, called
`random.seed(435)` and drew 16 values with `random.randint(-60, 90)`. The
target 300 was picked by hand from the sums that several subsets reach.

## Tests

`tests/subset_sum.rs`.

- The oracle is a table from each reachable sum to its best subset, extended
  one number at a time. It does not enumerate subsets.
- `returns_the_witness_that_the_sum_table_finds` compares the program with
  the oracle on the instance and asserts that the answer is yes.
- `witness_members_sum_to_the_target` adds up the numbers the witness names.
- `program_functions_match_the_sum_table_on_random_instances` is a proptest.
  The instance is a constant, so it cannot run the stream on other
  instances. It applies the program's own `weigh`, `hits` and
  `fewer_members` to every 0/1 vector of random instances of 0 to 10 numbers
  and compares the result with the oracle.
- `pushes_two_to_the_n_candidates_and_at_least_ten_thousand` asserts that the
  analyzer's count after `permutations_with_replacement(16)` equals
  `2^numbers().len()`.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports for the program: time class `O(1)`, exact `O(4)`, cardinality
  `min(≤2^16, 1)`.

## Bench

`subset_sum` in `karp_np_complete_bench` pushes 65,536 candidates per run.
Local Criterion median on 2026-12-24: 2.53 ms per run, 39 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350).

## Mutants

Each was applied to the program, run with
`cargo test -p karp_np_complete --features io --tests --no-fail-fast` and
reverted.

Killed by the instance tests and the proptest:

- `size: subset.size` in `weigh`
- `subset.total - number` in `weigh`
- `(2 << index)` in `weigh`
- `subset.total >= target` in `hits`

Killed by `returns_the_witness_that_the_sum_table_finds` and the proptest:

- `fewer_members` reversed
- `fewer_members` comparing only `size`

Killed only by the proptest:

- `fewer_members` comparing only `members`

Killed only by tests on the instance, because the proptest does not run the
stream:

- `weigh(&numbers()[1..], &picks)` in `weigh_instance`
- `hits(subset, target() + 1)` in `hits_target`
- `filter(hits_target)` removed (also the analyzer pin)
- `keep_first_n(2, fewer_members)` (also the analyzer pin)

Killed only by the two analyzer tests, because a pick of 2 is ignored and the
witness is unchanged:

- `range(0, 3)`

Survivors:

- `**pick == 0` in `weigh` is equivalent. It takes the complement of each
  vector, and the complements of all vectors are all vectors.
- Changing `target()` or a number is not caught, by design: the oracle reads
  the same definition.

## Missing abstractions

The extensions named E1, E4 and E7 are proposals in [#499][i499], not part of
the language.

- A function used in a stream cannot take data from another stream or from a
  file. The numbers therefore live in a function of the program, not in a
  CSV file, and the size of the instance is a literal in the program text.
  E4 `fold_each` would sum a second stream of numbers for each candidate,
  with E7 `enumerate` giving each number its position.
- There is no stream function for the subsets of a stream. With E1 `subsets`,
  the candidates could be `read_file(...).subsets()` and the analyzer could
  report `2^$n`.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

[i499]: https://github.com/DominicBurkart/marigold/issues/499
