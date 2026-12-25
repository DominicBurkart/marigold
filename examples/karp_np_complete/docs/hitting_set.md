# hitting_set

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 15, Hitting set. Karp states it as: given a family of
  subsets `U_i` of a set `S`, is there a set `W` such that `W` and `U_i`
  share exactly one element, for each `i`? Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972. This is the exact form. The better-known hitting set
  problem asks for at most `k` elements that meet every set at least once,
  and is a different problem.
- Question decided: is there a subset of the 14 ground elements, 0 to 13,
  that shares exactly one element with each of the 10 sets returned by
  `sets()`?
- Output: one item, a `Hitter` with a bit mask of the chosen elements and
  their count, when the answer is yes; no item when it is no. Of all
  solutions the one with the fewest elements is returned, and among those
  the one with the lowest mask.
- Canonical candidate count: 2^n for n ground elements. Here n = 14, so
  16,384.
- Analyzer: 16,384 items after `permutations_with_replacement(14)`, which
  equals 2^14. Time class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 2)
    .permutations_with_replacement(14)
    .map(choose_instance)
    .filter(is_hitting_set)
    .keep_first_n(1, fewer_elements)
    .return
```

The search space is the stream: each item is one 0/1 vector of length 14,
which picks a set of ground elements. `choose` turns one vector into a
`Hitter`, `hits_each_once` judges it against every set of the family, and
`keep_first_n` keeps one witness. `fewer_elements` is a total order, so the
witness does not depend on the build.

## Instance

The instance is a constant: `sets()` in the program. Each set is a `u32` bit
mask, where bit `i` stands for ground element `i`. The tests call `sets()`,
so the oracle reads the same definition and no test parses the program text.

There are 10 sets of 2 to 4 elements, and every ground element is in at
least one of them. Four sets of elements are solutions:

| Elements            | Count |
| ------------------- | ----: |
| 0, 6, 11, 13        |     4 |
| 2, 8, 12, 13        |     4 |
| 3, 4, 6, 7, 11      |     5 |
| 1, 4, 6, 7, 10, 11  |     6 |

The program returns the first row. Its mask, 10305, is neither the lowest
nor the highest of the four, so both parts of `fewer_elements` decide the
result. It uses elements 0 and 13, the first and last positions of the
vector, so a mutant that shifts the bit index or drops a position changes
the witness.

The instance was made up for this example and is not taken from a benchmark
library. A one-off Python script, not kept in the repository, called
`random.seed(499)`, chose three element sets to be solutions, and drew 10
different sets that each meet all three in exactly one element. It kept the
first family using all 14 elements with 3 to 8 solutions in which the
smallest has at least 4 elements, another ties with it, solution sizes
differ, and the expected witness contains elements 0 and 13 and has neither
the lowest nor the highest mask.

## Tests

`tests/hitting_set.rs`.

- The oracle is backtracking over the sets. It takes the first set that no
  chosen element is in, tries each of its elements that is still allowed,
  and then rules out every other element of the sets that contain the chosen
  one. It does not enumerate sets of elements.
- `returns_the_witness_that_backtracking_finds` compares the program with
  the oracle on the instance and asserts that the answer is yes.
- `witness_meets_every_set_in_exactly_one_element` checks the elements the
  witness names against the definition, and that there is more than one.
- `program_functions_find_no_witness_where_none_exists` applies the
  program's functions to `{0, 1}`, `{1, 2}`, `{0, 2}`, which has no solution.
- `program_functions_match_backtracking_on_random_families` is a proptest.
  The instance is a constant, so it cannot run the stream on other
  instances. It applies the program's own `choose`, `hits_each_once` and
  `fewer_elements` to every 0/1 vector of a random family and compares the
  result with the oracle. Half the families are 0 to 8 random sets over a
  ground set of 0 to 10 elements, empty sets included. The other half are
  built around a hidden solution over 10 elements. In one run of 259 cases,
  199 had a solution and 60 had none.
- `pushes_two_to_the_n_candidates_and_at_least_ten_thousand` asserts that the
  analyzer's count after `permutations_with_replacement(14)` equals 2^n,
  where n is one more than the highest element in any set of `sets()`.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports for the program: time class `O(1)`, exact `O(4)`, cardinality
  `min(≤2^14, 1)`.

## Bench

`hitting_set` in `karp_np_complete_bench` pushes 16,384 candidates per run.
Local Criterion median on 2026-12-24: 0.62 ms per run, 38 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The machine was running other jobs at a load average of about
17, so read this as an upper bound.

## Mutants

Each was applied to the program, run with
`cargo test -p karp_np_complete --features io --test hitting_set
--no-fail-fast` and reverted.

Killed by the two instance tests, the no-witness test and the proptest:

- `count_ones() >= 1` in `hits_each_once`
- `count_ones() <= 1` in `hits_each_once`
- `any` in place of `all` in `hits_each_once`

Killed by the two instance tests and the proptest:

- `size: hitter.size` in `choose`
- `(set | hitter.elements)` in `hits_each_once`

Killed by `returns_the_witness_that_backtracking_finds` and the proptest:

- `(2 << index)` in `choose`
- `fewer_elements` reversed
- `fewer_elements` comparing only `size`
- `fewer_elements` comparing only `elements`

Killed only by tests on the instance, because the proptest does not run the
stream:

- `choose(&picks[1..])` in `choose_instance`
- `hits_each_once(hitter, &sets()[1..])` in `is_hitting_set`
- `filter(is_hitting_set)` removed (also the analyzer pin)
- `keep_first_n(2, fewer_elements)` (also the analyzer pin)

Killed only by the two analyzer tests, because a pick of 2 is ignored and the
witness is unchanged:

- `range(0, 3)`

Survivors:

- `**pick == 0` in `choose` is equivalent. It takes the complement of each
  vector, and the complements of all vectors are all vectors.
- Changing a set is not caught, by design: the oracle reads the same
  definition.

## Missing abstractions

The extension numbers are those of the design issue
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- E1 `subsets()`. The candidates are the subsets of the ground set. Today
  they are `range(0, 2).permutations_with_replacement(14)`, so the size of
  the ground set is a literal in the program text and in the type
  `[i32; 14]`, and the analyzer counts a constant. The ground set is not
  data anywhere: it is the bit positions 0 to 13. With E1 the candidates
  would be `read_file("elements.csv", ...).subsets()` and the count would be
  `2^$n`.
- E4 `all_of`. A function used in a stream cannot read a second stream, so
  the family is a constant inside `sets()` and `hits_each_once` loops over
  that constant. With E4 the sets would be rows of a file and the check
  would be `all_of(sets, hits_once)`.
- E5 `take(1)`. `keep_first_n(1, fewer_elements)` reads all 16,384
  candidates to return one witness. `take(1)` would stop at the first
  solution, so the witness would be the first in stream order, not the
  smallest.
- E8, arrays as struct fields. A struct field cannot hold a set of
  elements, so each set is a `u32` mask and the ground set has at most 32
  elements. With the mask, "exactly one"
  is `(set & hitter.elements).count_ones() == 1`. If the family were rows of
  (set, element) pairs instead, `all_of` could not express "exactly one per
  set": that needs a count per set, which is `fold_each` into an array of
  counters, and an array in the accumulator needs E8.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
