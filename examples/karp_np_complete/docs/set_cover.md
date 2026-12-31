# set_cover

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 6, Set covering. Reference: Richard M. Karp, "Reducibility
  among combinatorial problems", in Complexity of Computer Computations,
  1972, and
  [Set cover problem](https://en.wikipedia.org/wiki/Set_cover_problem).
- Question decided: does the family of sets in `programs/set_cover/sets.csv`
  contain 4 sets whose union is the union of the whole family? Karp asks for
  a cover of at most k sets. For a family of at least 4 sets that is the same
  question, because a smaller cover can be padded with any other sets. For a
  family of fewer than 4 sets Karp's answer is yes, since the family covers
  itself, but the program answers no: it has no 4-subset to test. The oracle
  does the same.
- Output: one item, the ids of such a cover, when the answer is yes; no item
  when it is no. Of all covers the one with the lowest ids is returned.
- Canonical candidate count: C(n, k). Here n = 24 and k = 4, so 10,626.
- Analyzer, with the input bound to `n`: `C($n, 4)` items after
  `combinations(4)`, time class `O(C(n,4))`.

## Program

```text
read_file("sets.csv", csv, struct=Set)
    .ok_or_panic()
    .combinations(4)
    .filter(is_cover)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every 4-subset of the family is one item.
`is_cover` judges one candidate: it takes the union of the four sets and
compares it with the `universe` field of each of them. `keep_first_n` keeps
one witness; `lowest_ids` is a total order, so the witness does not depend
on the build.

k is fixed at 4 in the program text, because `combinations` takes a literal
and the candidate type is `[Set; 4]`.

## Instance

`sets.csv` has one row per set: `id`; `members`, a bit mask in which bit `j`
is set when the set contains element `j`; and `universe`, the union of the
`members` of all rows. Ids are the row numbers from 0, and a mask holds at
most 64 elements.

A candidate holds four rows and cannot see the rest of the family, so it
cannot work out what has to be covered. The `universe` column repeats that
value on every row. `universe_column_is_the_union_of_all_rows` checks that
each row carries the union of all rows, and the oracle computes the union
itself and never reads the column.

The instance is a fixed family of 24 sets over 24 elements, each with 4 to 8
members. It contains three covers of size 4. The program and the oracle both
read the file.

The instance was made up for this example and is not taken from a benchmark
library. A one-off Python script, not kept in the repository, drew 24 sets
of 4 to 8 elements with `random.Random(seed)`, then overwrote 4 rows with
sets that together hold all 24 elements. It kept the first seed from 0 (seed
25) that gave 24 different sets with exactly three covers of size 4.

## Tests

`tests/set_cover.rs`, built with the `io` feature.

- The oracle is a depth-first search that adds one set at a time, keeps the
  elements still missing and stops at the first cover of size 4. It gives up
  on a branch when the sets that remain cannot supply a missing element. It
  computes the universe from the `members` column.
- `returns_the_first_cover_that_backtracking_finds` compares the program
  with the oracle on the instance and asserts that the answer is yes.
- `every_element_of_the_family_is_in_a_witness_set` checks the witness
  without the oracle, one element at a time.
- `matches_backtracking_on_random_families` writes random families of 0 to 9
  sets over 16 elements to a temporary directory, with a correct `universe`
  column, and runs the program on each with `run_in`. These include families
  with no cover of size 4 and families with fewer than 4 sets.
- `a_family_whose_only_near_cover_misses_element_zero_has_no_witness` runs
  the program on five sets of one element each and expects no item.
- `candidate_count_is_n_choose_k` binds the input size to `n` and asserts
  that the analyzer reports `C($n, 4)` after `combinations(4)`, that it
  evaluates to C(24, 4) for the instance, and that the time class is
  `OCombinatorial(4)`.
- `pushes_at_least_ten_thousand_candidates` asserts that C(n, 4) for the
  instance is at least 10,000.

## Bench

`set_cover` in `karp_np_complete_bench` pushes 10,626 candidates per run.
Local Criterion median on 2026-12-24: 280 µs per run, 26 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The machine was running other jobs at a load average of about
17, so read this as an upper bound.

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --features io --test set_cover
--no-fail-fast` and reverted.

Killed by `returns_the_first_cover_that_backtracking_finds`,
`every_element_of_the_family_is_in_a_witness_set` and the random-family
test:

- `covered & set.members` in `union`
- `union(&candidate[1..])` in `is_cover`
- `set.universe != covered` in `is_cover`
- `set.universe >= covered` in `is_cover`
- `set.id + 1` in `ids`

Killed by `returns_the_first_cover_that_backtracking_finds` and the
random-family test:

- `a.cmp(b)` in `lowest_ids`

Killed by `a_family_whose_only_near_cover_misses_element_zero_has_no_witness`
and the random-family test, because the mutant puts element 0 in
every union. The instance's universe contains element 0 and no candidate of
the instance misses only that element, so the witness is unchanged:

- `fold(1, ...)` in `union`

Killed by the three tests of the first group and by
`candidate_count_is_n_choose_k`:

- `filter(is_cover)` removed
- `keep_first_n(2, lowest_ids)`

Killed only by `candidate_count_is_n_choose_k`, because the witness is
unchanged:

- `permutations(4)` in place of `combinations(4)`
- `ok()` in place of `ok_or_panic()`

Killed by `universe_column_is_the_union_of_all_rows` and
`returns_the_first_cover_that_backtracking_finds`:

- element 0 removed from `universe` on row 0 of `sets.csv`
- element 0 removed from `universe` on every row (also killed by
  `every_element_of_the_family_is_in_a_witness_set`)

Survivors:

- `set.universe <= covered` in `is_cover` is equivalent on a valid instance.
  The union of a candidate is a subset of the universe, so as a number it is
  never greater, and `<=` holds only when the two are equal.
- `any` in place of `all` in `is_cover` is equivalent on a valid instance,
  where every row carries the same `universe`. The two differ only on a file
  that `universe_column_is_the_union_of_all_rows` rejects.

## Missing abstractions

Extension numbers are from the design issue
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- E4, the relation stage `fold_each`: a candidate cannot be checked against
  the rest of the family. The `universe` column, repeated on every row,
  stands in for
  `combinations(4).fold_each(sets, ...)`, which would give each candidate
  the union of all sets. The table in #499 gives set covering as
  `all_of(universe, covered)`, which also needs E4; this column supplies the
  universe with the instance instead.
- Folding the sets per candidate would cost n each time for a value that is
  the same for every candidate. E4 allows a relation that ends in `fold`,
  which has one row, so the union could be folded once, at a cost of n, and
  handed to each candidate by `fold_each`.
- E5 `take(k)`: the program needs one witness. `keep_first_n(1,
  lowest_ids)` stands in for `take(1)`, and reads all C(n, 4) candidates
  where `take(1)` would stop at the first.
- k is a literal, in `combinations(4)` and in `[Set; 4]`. Karp's form takes
  the cover size from the instance. #499 gives that form as E1 `subsets()`,
  E4 `fold_each` over the sets to read a candidate back, and E7.
- `read_file` takes a literal path, so a program cannot be pointed at another
  instance. `build.rs` resolves the path against a directory argument to make
  `run_in` possible.
