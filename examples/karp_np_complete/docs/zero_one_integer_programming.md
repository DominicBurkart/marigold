# zero_one_integer_programming

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 2, 0-1 integer programming. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972.
- Question decided: for the integer matrix `C` returned by `matrix()` and the
  integer vector `d` returned by `bounds()`, is there a vector `x` of zeros and
  ones with `C x = d`? Karp's form asks for equality and has no objective to
  optimise.
- Output: one item, a `Vector` whose bit `j` is set when `x_j` is 1, when the
  answer is yes; no item when it is no. Of all solutions the one with the
  lowest mask is returned.
- Canonical candidate count: 2^n. Here n = 16, so 65,536.
- Analyzer: 65,536 items after `permutations_with_replacement(16)`, which
  equals 2^16. Time class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 2)
    .permutations_with_replacement(16)
    .map(assign)
    .filter(solves_instance)
    .keep_first_n(1, lowest_vector)
    .return
```

The search space is the stream: each item is one 0/1 vector of length 16.
`assign` turns it into a `Vector`, `solves` judges it against every row, and
`keep_first_n` keeps one witness. `lowest_vector` is a total order, so the
witness does not depend on the build.

## Instance

`matrix()` returns 4 rows of 16 coefficients between -9 and 9, and `bounds()`
returns the 4 values the rows must add up to. The program and the oracle both
call those two functions.

The instance was made up for this example and is not taken from a benchmark
library. A throwaway script, not kept in the repository, used Python's
`random.Random(seed)` to draw 64 coefficients uniformly from -9 to 9 and then a
16-bit vector, whose row totals are the bounds. It tried seeds from 0 and kept
the first, 114, with 2 to 5 solutions, a lowest solution with 6 to 10 ones and
at least one negative bound.

## Tests

`tests/zero_one_integer_programming.rs`.

- The oracle is a table from each reachable vector of row totals to the lowest
  mask that reaches it, extended one column at a time. It does not enumerate
  0/1 vectors.
- `returns_the_witness_that_the_total_table_finds` compares the program with
  the oracle on the instance and asserts that the answer is yes.
- `witness_columns_add_up_to_the_bounds` adds up the columns the witness names
  without calling the program's `solves`.
- Small fixed systems, including infeasible ones, pin what `solves` and
  `lowest_vector` must give.
- `program_functions_match_the_total_table_on_random_systems` is a proptest.
  The instance is a constant, so it applies `solves` and `lowest_vector` to
  every mask of random systems of up to 3 rows and 8 columns.
- `assign_sets_the_bit_of_each_picked_column` checks `assign` on one vector.
- `pushes_two_to_the_n_candidates_and_at_least_ten_thousand` asserts that the
  analyzer's count after `permutations_with_replacement(16)` is 2^16.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports: time class `O(1)`, exact `O(4)`, cardinality `min(≤2^16, 1)`.

## Bench

`zero_one_integer_programming` in `karp_np_complete_bench` pushes 65,536
candidates per run. Local Criterion median on 2026-12-24: 3.09 ms per run, 47 ns
per candidate (`cargo bench --bench karp_np_complete_bench --features tokio,io`,
AMD Ryzen AI 7 350), measured with a 1-minute load average between 18 and 20.

## Mutants

Each was applied to the program, run with `cargo test -p karp_np_complete
--features io --test zero_one_integer_programming --no-fail-fast` and reverted.
Every mutant is killed by at least one test with fixed inputs, so the result
does not depend on proptest, whose kills are not listed. None survived.

Killed by `assign_sets_the_bit_of_each_picked_column`:

- `**pick == 0` in assign
- `(2 << column)` in assign

Killed by `a_system_without_rows_is_solved_by_all_zeros`,
`returns_the_witness_that_the_total_table_finds`,
`the_lowest_of_several_solutions_is_kept`:

- lowest comparator reversed

Killed by `analyzer_has_no_exponential_class_gap_issue_435`,
`returns_the_witness_that_the_total_table_finds`,
`witness_columns_add_up_to_the_bounds`:

- `keep_first_n(2, ..)`
- `filter(solves_instance)` removed

Killed by `analyzer_has_no_exponential_class_gap_issue_435`,
`pushes_two_to_the_n_candidates_and_at_least_ten_thousand`:

- `range(0, 3)`

Killed by `a_total_above_the_bound_is_not_a_solution`,
`negative_coefficients_subtract`,
`returns_the_witness_that_the_total_table_finds`,
`witness_columns_add_up_to_the_bounds`:

- `== *bound` to `>= *bound`

Killed by `a_total_above_the_bound_is_not_a_solution`,
`a_total_beyond_reach_has_no_solution`, `every_row_has_to_be_met`,
`negative_coefficients_subtract`,
`returns_the_witness_that_the_total_table_finds`,
`the_lowest_of_several_solutions_is_kept`,
`witness_columns_add_up_to_the_bounds`:

- `== *bound` to `<= *bound`
- first row skipped in solves

Killed by `a_system_without_rows_is_solved_by_all_zeros`,
`every_row_has_to_be_met`, `returns_the_witness_that_the_total_table_finds`,
`witness_columns_add_up_to_the_bounds`:

- `all` to `any` in solves

Killed by `every_row_has_to_be_met`, `negative_coefficients_subtract`,
`returns_the_witness_that_the_total_table_finds`,
`witness_columns_add_up_to_the_bounds`:

- `== 0` in row_total

Killed by `every_row_has_to_be_met`, `negative_coefficients_subtract`,
`returns_the_witness_that_the_total_table_finds`,
`the_lowest_of_several_solutions_is_kept`,
`witness_columns_add_up_to_the_bounds`:

- `column + 1` in row_total

Killed by `returns_the_witness_that_the_total_table_finds`,
`witness_columns_add_up_to_the_bounds`:

- wrapper skips the first row
- wrapper negates

## Missing abstractions

Extension numbers are those of
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- E1, `subsets()`. The language has no stream of the subsets of a stream, so
  each candidate is a vector of 16 picks, `assign` loops over it to build a
  bit mask, and the size is a literal in the program text.
- E4, relation stages. A function in a stream sees one item and nothing else.
  The instance is therefore kept in a function of the program, not read from a
  file, and the pass over the rows is a loop inside a function, where the
  analyzer does not count it
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)).
- E5, `take`. `keep_first_n` reads all 65,536 candidates even after it has
  found a witness.
- E8, array fields. A struct field cannot be an array, so a row and its bound
  cannot be one struct. They are kept in two functions, `matrix()` and
  `bounds()`.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
