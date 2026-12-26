# partition

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 20, Partition. Reference: Richard M. Karp, "Reducibility
  among combinatorial problems", in Complexity of Computer Computations,
  1972, and
  [Partition problem](https://en.wikipedia.org/wiki/Partition_problem).
- Question decided: can the 16 integers returned by `numbers()` be divided
  into two groups with the same sum? Every number goes to exactly one group,
  and a group may be empty.
- Output: one item, a `Split`, when the answer is yes; no item when it is
  no. A `Split` holds a bit mask of the positions in the left group, the
  size of that group and the sum of each group. Of all balanced splits the
  one with the smallest left group is returned, and among those the one with
  the lowest mask.
- Canonical candidate count: 2^n. Here n = 16, so 65,536.
- Analyzer: 65,536 items after `permutations_with_replacement(16)`, which
  equals 2^16. Time class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 2)
    .permutations_with_replacement(16)
    .map(split_instance)
    .filter(balanced)
    .keep_first_n(1, smaller_left)
    .return
```

The search space is the stream: each item is one 0/1 vector of length 16
that sends number `i` to the left group when entry `i` is 1 and to the right
group otherwise. `split` turns one vector into a `Split` by calling `place`
once per number, `balanced` judges it, and `keep_first_n` keeps one witness.
`smaller_left` is a total order, so the witness does not depend on the
build.

Every balanced split appears twice in the stream, once for each choice of
which group is called left. The order above picks one of the two.

## Instance

The instance is a constant: `numbers()` in the program. The tests call that
function, so the oracle reads the same definition and no test parses the
program text. The numbers are 16 distinct integers between 14 and 94 with a
total of 950. 200 of the 65,536 vectors are balanced.

The numbers were generated for this example. A seeded pseudo-random search
drew 16 integers between 11 and 97 until it found a set that is distinct,
has an even total and has no balanced split with fewer than 5 numbers on a
side. That script is not in the repository. The instance comes from no
benchmark library, textbook or paper.

`split`, `place` and `balanced` accept negative numbers and zero as well.
The random test uses them.

## Tests

`tests/partition.rs`.

- The oracle is a table from each reachable difference between the two sums
  to the best left group that reaches it, extended one number at a time. A
  witness exists when the difference 0 is reachable after the last number.
  It does not enumerate vectors.
- `returns_the_witness_that_the_difference_table_finds` compares the program
  with the oracle on the instance and asserts that the answer is yes.
- `returns_the_pinned_witness` compares the output with a `Split` written
  out in the test: positions 0, 2, 5, 6, 9 and 11 on the left, 475 on each
  side. The test file keeps its own copies of that witness, of the number
  count and of the candidate count, so a change to the instance fails a
  test.
- `witness_sides_have_equal_sums` adds up both groups of the witness from
  `numbers()` and checks the two sums and the size against its fields.
- `split_puts_each_number_on_the_side_its_flag_names`,
  `an_odd_total_has_no_witness` and `no_numbers_split_into_two_empty_sides`
  are fixed small cases.
- `program_functions_match_the_difference_table_on_random_instances` runs
  256 cases from proptest's deterministic generator, so every run sees the
  same cases. The instance is a constant, so the test cannot run the stream
  on other instances. It applies the program's own `split`, `balanced` and
  `smaller_left` to every 0/1 vector of instances of 0 to 10 numbers between
  -30 and 30 and compares the result with the oracle.
- `pushes_two_to_the_n_candidates_and_at_least_ten_thousand` asserts that
  the analyzer's count after `permutations_with_replacement(16)` is 65,536.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports for the program: time class `O(1)`, exact `O(4)`, cardinality
  `min(≤2^16, 1)`.

## Bench

`partition` in `karp_np_complete_bench` pushes 65,536 candidates per run.
Local Criterion median on 2026-12-25: 3.58 ms per run, 55 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350). The 1-minute load average was below 20 during the run, between 9
and 14.

## Mutants

Each was applied to the program, run with
`cargo test -p karp_np_complete --all-features --test partition
--no-fail-fast` and reverted.

Killed by the fixed small cases, the instance tests and the random test:

- `left_size: split.left_size + 0` in `place`
- `split.left_total - number` in `place`
- `(2 << index)` in `place`
- `split.right_total + 0` in `place`
- `split.left_total >= split.right_total` in `balanced`

Killed only by `split_puts_each_number_on_the_side_its_flag_names`:

- `side == 0` in `place`. In the stream it swaps the two groups of every
  vector, and the swapped vectors are again all vectors, so the witness is
  unchanged.

Killed by the random test, `returns_the_pinned_witness` and
`returns_the_witness_that_the_difference_table_finds`:

- `smaller_left` reversed
- `smaller_left` comparing only `left`

Killed only by the random test, because the instance has one balanced split
with a left group of 6:

- `smaller_left` comparing only `left_size`

Killed only by tests on the instance, because the random test does not run
the stream:

- `split(&numbers()[1..], &sides)` in `split_instance`
- `filter(balanced)` removed (also both analyzer tests)
- `keep_first_n(2, smaller_left)` (also both analyzer tests)

Killed only by the two analyzer tests, because a flag of 2 sends a number to
the right group like a flag of 0, so the witness is unchanged:

- `range(0, 3)`

Changes to the instance:

- 87 changed to 88, which makes the total odd: killed by
  `instance_has_sixteen_positive_integers`, `returns_the_pinned_witness`,
  `returns_the_witness_that_the_difference_table_finds` and
  `witness_sides_have_equal_sums`
- 87 changed to 89: killed by `instance_has_sixteen_positive_integers` and
  `returns_the_pinned_witness`
- the first two numbers swapped: killed only by
  `returns_the_pinned_witness`

No mutant survived.

## Missing abstractions

Each entry names the extension proposed in
[#499](https://github.com/DominicBurkart/marigold/issues/499) that would
remove the workaround.

- The candidates are 0/1 vectors from
  `range(0, 2).permutations_with_replacement(16)`, with the number count as
  a literal. E1 (`subsets()`) would make them the subsets of a stream of
  numbers, with a count of `2^$n`.
- A function used in a stream sees one item and nothing else, so the numbers
  live in a function of the program and `split` loops over them. E4
  (`fold_each`) would sum both groups in the pipeline, one row of the
  numbers at a time, and E7 (`enumerate`) would give each row the position
  that a subset refers to.
- `keep_first_n(1, smaller_left)` reads all 65,536 candidates after the
  first balanced one. E5 (`take(1)`) would stop at the first witness.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
