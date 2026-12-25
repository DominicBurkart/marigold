# exact_cover

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 14, Exact cover. Karp states it as: given a family of sets
  `S_j` over elements `u_i`, is there a subfamily `T_h` whose sets are
  pairwise disjoint and whose union is the union of all `S_j`? Reference:
  Richard M. Karp, "Reducibility among combinatorial problems", in Complexity
  of Computer Computations, 1972, and
  [Exact cover](https://en.wikipedia.org/wiki/Exact_cover).
- Question decided: do some of the 14 sets returned by `sets()` contain every
  element of their union exactly once? The universe is the union of the 14
  sets; it is not given separately.
- Output: one item, a `Family` with a bit mask of the chosen sets, their
  count and the elements they cover, when the answer is yes; no item when it
  is no. Of all exact covers the one with the fewest sets is returned, and
  among those the one with the lowest mask.
- Canonical candidate count: 2^n for n sets. Here n = 14, so 16,384.
- Analyzer: 16,384 items after `permutations_with_replacement(14)`, which
  equals 2^14. Time class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 2)
    .permutations_with_replacement(14)
    .map(gather_instance)
    .filter(is_exact_cover)
    .keep_first_n(1, fewer_sets)
    .return
```

The search space is the stream: each item is one 0/1 vector of length 14,
which picks a subfamily. `gather` turns one vector into a `Family`: it ORs
the picked sets into `covered` and sets `overlaps` when a picked set shares
an element with the sets picked before it. `covers_exactly` judges the
family against the universe, and `keep_first_n` keeps one witness.
`fewer_sets` is a total order, so the witness does not depend on the build.

## Instance

The instance is a constant: `sets()` in the program. Each set is a `u64` bit
mask, where bit `i` stands for element `i`. The tests call `sets()`, so the
oracle reads the same definition and no test parses the program text.

There are 14 sets over the 16 elements 0 to 15, of 2 to 6 elements each. No
set is the universe. Three subfamilies are exact covers:

| Sets            | Count |
| --------------- | ----: |
| 3, 4, 10, 12    |     4 |
| 8, 9, 11, 13    |     4 |
| 0, 1, 5, 6, 7   |     5 |

The program returns the first row: sets 3 `{0, 3, 6, 7, 13, 14}`, 4 `{2, 4}`,
10 `{5, 11, 15}` and 12 `{1, 8, 9, 10, 12}`. Its mask, 5144, is neither the
lowest nor the highest of the three, so both parts of `fewer_sets` decide the
result.

The instance was made up for this example and is not taken from a benchmark
library. A one-off Python script, not kept in the repository, called
`random.seed(498)` and built candidate families from three random partitions
of the 16 elements, into 4, 4 and 5 blocks, plus one random set of 3
elements, in shuffled order. It kept the first family of 14 different sets
with 3 to 8 exact covers in which the smallest cover has at least 4 sets,
another cover ties with it, cover sizes differ, and the expected witness has
neither the lowest nor the highest mask.

## Tests

`tests/exact_cover.rs`.

- The oracle is backtracking in the style of Knuth's Algorithm X. It takes
  the lowest uncovered element, tries each set that contains it and is
  disjoint from the sets chosen so far, and recurses. It does not enumerate
  subfamilies.
- `returns_the_witness_that_backtracking_finds` compares the program with
  the oracle on the instance and asserts that the answer is yes.
- `witness_sets_are_pairwise_disjoint_and_cover_the_universe` checks the sets
  the witness names against the definition, and that there is more than one.
- `program_functions_find_no_witness_where_none_exists` applies the
  program's functions to `{0, 1}`, `{1, 2}`, `{0, 2}`, which has no exact
  cover.
- `program_functions_match_backtracking_on_random_families` is a proptest.
  The instance is a constant, so it cannot run the stream on other
  instances. It applies the program's own `gather`, `universe`,
  `covers_exactly` and `fewer_sets` to every 0/1 vector of a random family
  and compares the result with the oracle. Half the families are 0 to 10
  random sets over 8 elements. The other half hide a partition of up to 8
  elements among up to 6 other sets, so they have an exact cover. In one run
  of 260 cases, 176 had an exact cover and 84 had none.
- `pushes_two_to_the_n_candidates_and_at_least_ten_thousand` asserts that the
  analyzer's count after `permutations_with_replacement(14)` equals
  `2^sets().len()`.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports for the program: time class `O(1)`, exact `O(4)`, cardinality
  `min(≤2^14, 1)`.

## Bench

`exact_cover` in `karp_np_complete_bench` pushes 16,384 candidates per run.
Local Criterion median on 2026-12-24: 1.55 ms per run, 95 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The machine was running other jobs at a load average of about
17, so read this as an upper bound.

## Mutants

Each was applied to the program, run with
`cargo test -p karp_np_complete --features io --test exact_cover
--no-fail-fast` and reverted.

Killed by the two instance tests and the proptest:

- `(2 << index)` in `gather`
- `size: family.size` in `gather`
- `family.covered & set` for `covered` in `gather`

Killed by the two instance tests, the no-witness test and the proptest:

- `!family.overlaps` alone in `covers_exactly`
- `all & set` in `universe`

Killed by the no-witness test and the proptest. The instance tests miss
them because the only overlapping subfamily of 4 sets or fewer that covers
all 16 elements has 4 sets and a higher mask than the witness, so it loses
under `fewer_sets`:

- `overlaps: family.overlaps` in `gather`
- `family.covered == universe` alone in `covers_exactly`

Killed by `an_early_overlap_is_still_recorded_after_later_disjoint_sets` and
the proptest:

- `overlaps: family.covered & set != 0` in `gather`, which forgets an
  earlier overlap

Killed by `returns_the_witness_that_backtracking_finds` and the proptest:

- `fewer_sets` reversed
- `fewer_sets` comparing only `size`
- `fewer_sets` comparing only `chosen`

Killed only by tests on the instance, because the proptest does not run the
stream:

- `gather(&sets()[1..], &picks)` in `gather_instance`
- `universe(&sets()) >> 1` in `is_exact_cover`
- `filter(is_exact_cover)` removed (also the analyzer pin)
- `keep_first_n(2, fewer_sets)` (also the analyzer pin)

Killed only by the two analyzer tests, because a pick of 2 is ignored and the
witness is unchanged:

- `range(0, 3)`

Survivors:

- `family.covered ^ set` for `covered` in `gather` is equivalent. The two
  differ only when the sets overlap, and then `overlaps` rejects the family.
- `family.covered & universe == universe` in `covers_exactly` is equivalent:
  `covered` is a union of sets of the family, so it is inside the universe.
- `**pick == 0` in `gather` is equivalent. It takes the complement of each
  vector, and the complements of all vectors are all vectors.
- `universe(&sets()[1..])` in `is_exact_cover` is equivalent on this
  instance: both elements of set 0 are in other sets, so the union is the
  same. The `>> 1` mutant above covers the same call.
- Changing a set is not caught, by design: the oracle reads the same
  definition.

## Missing abstractions

The extension numbers are those of the design issue
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- E1 `subsets()`. The candidates are the subfamilies of the sets. Today they
  are `range(0, 2).permutations_with_replacement(14)`, so the size of the
  instance is a literal in the program text and in the type `[i32; 14]`, and
  the analyzer counts a constant. With E1 they would be
  `read_file("sets.csv", ...).subsets()` and the count would be `2^$n`.
- E4 `fold_each`. A function used in a stream cannot read a second stream,
  so the sets are a constant inside `sets()` and `gather` folds over that
  constant. With E4 the sets would be rows of a file and
  `fold_each(sets, none, add_set)`, where `none` is the empty `Family`,
  would build each `Family`.
- The proposed E11, `with`, would give a value computed once from the second
  stream; it is proposed in a comment on #499. E4 does not, since its fold
  runs per candidate. The universe is the union of
  all sets and is the same for every candidate. Today
  `is_exact_cover` calls `universe(&sets())` for each candidate. With
  `fold_each` the step function would have to rebuild the union for each
  candidate as well, in an extra field of the accumulator.
- E5 `take(1)`. `keep_first_n(1, fewer_sets)` reads all 16,384 candidates to
  return one witness. `take(1)` would stop at the first exact cover, so the
  witness would be the first in stream order, not the smallest.
- E8, arrays as struct fields. A struct field cannot hold a set of elements,
  so each set is a `u64` mask and an instance has at most 64 elements. E8
  would lift the limit; rows of (set, element) pairs read through E4 would
  too.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
