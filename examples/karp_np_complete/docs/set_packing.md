# set_packing

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 4, Set packing. Reference: Richard M. Karp, "Reducibility
  among combinatorial problems", in Complexity of Computer Computations,
  1972, and [Set packing](https://en.wikipedia.org/wiki/Set_packing).
- Question decided: does the family of sets in
  `programs/set_packing/sets.csv` contain 4 sets that are pairwise disjoint?
- Output: one item, the ids of such a packing, when the answer is yes; no
  item when it is no. Of all packings the one with the lowest ids is
  returned.
- Canonical candidate count: C(n, k). Here n = 24 and k = 4, so 10,626.
- Analyzer, with the input bound to `n`: `C($n, 4)` items after
  `combinations(4)`, time class `O(C(n,4))`.

## Program

```text
read_file("sets.csv", csv, struct=Set)
    .ok_or_panic()
    .combinations(4)
    .filter(is_packing)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every 4-subset of the family is one item.
`is_packing` judges one candidate by testing its six pairs with `disjoint`.
`keep_first_n` keeps one witness; `lowest_ids` is a total order, so the
witness does not depend on the build.

k is fixed at 4 in the program text, because `combinations` takes a literal
and the candidate type is `[Set; 4]`.

## Instance

`sets.csv` has one row per set: `id`, and `members`, a bit mask in which bit
`j` is set when the set contains element `j`. A candidate therefore carries
its own sets, and `is_packing` needs no data from outside the stream. Ids are
the row numbers from 0, and a mask holds at most 64 elements.

The instance is a fixed family of 24 sets over 24 elements, each with 4 to 7
members. It contains three packings of size 4. The program and the oracle
both read the file. `instance_is_a_family_of_distinct_nonempty_sets` checks
that no set is empty and no set appears twice.

The instance was made up for this example and is not taken from a benchmark
library. A one-off Python script, not kept in the repository, drew 24 sets
of 4 to 7 elements with `random.Random(seed)`, then overwrote 4 rows with
disjoint sets so that a packing exists. It kept the first seed from 0 (seed
0) that gave 24 different sets with exactly three packings of size 4.

## Tests

`tests/set_packing.rs`, built with the `io` feature.

- The oracle is a depth-first search that adds one set at a time, keeps the
  union of the sets chosen so far, and stops at the first packing of size 4.
  It never builds a 4-subset that contains two overlapping sets, and it
  compares a set with the union, not with each other set.
- `returns_the_first_packing_that_backtracking_finds` compares the program
  with the oracle on the instance and asserts that the answer is yes.
- `witness_sets_have_as_many_elements_as_their_union` checks the witness
  without the oracle: the sizes of its sets add up to the size of their
  union.
- `matches_backtracking_on_random_families` writes random families of 0 to 9
  sets over 16 elements to a temporary directory and runs the program on
  each with `run_in`. These include families with no packing, families with
  fewer than 4 sets and families with empty sets.
- `candidate_count_is_n_choose_k` binds the input size to `n` and asserts
  that the analyzer reports `C($n, 4)` after `combinations(4)`, that it
  evaluates to C(24, 4) for the instance, and that the time class is
  `OCombinatorial(4)`.
- `pushes_at_least_ten_thousand_candidates` asserts that C(n, 4) for the
  instance is at least 10,000.

## Bench

`set_packing` in `karp_np_complete_bench` pushes 10,626 candidates per run.
Local Criterion median on 2026-12-24: 253 µs per run, 24 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The machine was running other jobs at a load average of about
17, so read this as an upper bound.

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --features io --test set_packing
--no-fail-fast` and reverted.

Killed by `returns_the_first_packing_that_backtracking_finds`,
`witness_sets_have_as_many_elements_as_their_union` and the random-family
test:

- `!= 0` in `disjoint`
- `a.members | b.members` in `disjoint`
- `a.members & a.members` in `disjoint`
- `candidate[i + 2..]` in `is_packing`
- either `all` in `is_packing` changed to `any`
- `set.id + 1` in `ids`

Killed by `returns_the_first_packing_that_backtracking_finds` and the
random-family test:

- `a.cmp(b)` in `lowest_ids`

Killed by the three tests of the first group and by
`candidate_count_is_n_choose_k`:

- `filter(is_packing)` removed
- `keep_first_n(2, lowest_ids)`

Killed only by `candidate_count_is_n_choose_k`, because the witness is
unchanged:

- `permutations(4)` in place of `combinations(4)`
- `ok()` in place of `ok_or_panic()`

Killed by `instance_is_a_family_of_distinct_nonempty_sets`:

- set 0 made empty in `sets.csv`
- set 1 made a copy of set 0 in `sets.csv`

No mutant survived.

## Missing abstractions

Extension numbers are from the design issue
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- E5 `take(k)`: the program needs one witness. `keep_first_n(1,
  lowest_ids)` stands in for `take(1)`, and reads all C(n, 4) candidates
  where `take(1)` would stop at the first.
- The check itself needs no extension: a candidate carries its sets as bit
  masks, so `is_packing` sees everything it judges. The price is a universe
  of at most 64 elements.
- k is a literal, in `combinations(4)` and in `[Set; 4]`. Karp's form takes
  the packing size from the instance. #499 gives that form as E1 `subsets()`,
  E4 `fold_each` over the sets to read a candidate back, and E7.
- `read_file` takes a literal path, so a program cannot be pointed at another
  instance. `build.rs` resolves the path against a directory argument to make
  `run_in` possible.
