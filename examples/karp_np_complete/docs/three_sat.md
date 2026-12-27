# three_sat

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 11, Satisfiability with at most 3 literals per clause.
  Reference: Richard M. Karp, "Reducibility among
  combinatorial problems", in Complexity of Computer Computations, 1972.
- Question decided: is there a way to set each of 16 boolean variables to true
  or false so that every clause returned by `clauses()` has at least one true
  literal, where no clause has more than 3 literals?
- Output: one item, an `Assignment` whose bit `j` is set when variable `j + 1`
  is true, when the answer is yes; no item when it is no. Of all satisfying
  assignments the one with the lowest mask is returned.
- Canonical candidate count: 2^n. Here n = 16, so 65,536.
- Analyzer: 65,536 items after `permutations_with_replacement(16)`, which
  equals 2^16. Time class `O(1)`, exact `O(4)`: there is no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).

## Program

```text
range(0, 2)
    .permutations_with_replacement(16)
    .map(assign)
    .filter(satisfies_instance)
    .keep_first_n(1, lowest_values)
    .return
```

The search space is the stream: each item is one vector of 16 truth values.
`assign` turns a vector into an `Assignment`, `satisfies` judges it against the
clauses, and `keep_first_n` keeps one witness. `lowest_values` is a total
order, so the witness does not depend on the build.

## Instance

`clauses()` returns 70 clauses over 16 variables. A `Clause` has three fields,
`first`, `second` and `third`. Each holds a literal: `v` for variable `v`,
`-v` for its negation, with `v` from 1 to 16, and 0 for no literal. A clause
therefore cannot hold more than 3 literals. The program and the oracle both
call `clauses()`.

The instance was made up for this example and is not taken from a benchmark
library. A throwaway script, not kept in the repository, drew random clauses
with Python's `random.Random(seed)`: for each clause distinct variables, each
negated or not with equal probability. The clause sizes were 8 of 2 literals and
62 of 3. It tried seeds from 0 and kept the first, 1, whose formula uses all 16
variables, has 2 to 5 satisfying assignments and has a lowest one with 6 to 10
variables true. One clause whose removal changes that lowest assignment was then
moved to the front.

## Tests

`tests/three_sat.rs`.

- The oracle turns each clause into a list of literals and backtracks over the
  variables, highest first and false before true. It abandons a branch as soon
  as a clause has no literal left that can be true. It does not enumerate
  assignments.
- `returns_the_witness_that_backtracking_finds` compares the program with the
  oracle on the instance and asserts that the answer is yes.
- `witness_makes_a_literal_true_in_every_clause` checks the returned witness
  against the clauses without calling the program's `satisfies`.
- Small fixed formulas, including unsatisfiable ones, pin what `satisfies`
  and `lowest_values` must give.
- `program_functions_match_backtracking_on_random_formulas` is a proptest.
  The instance is a constant, so it applies `satisfies` and `lowest_values` to
  every mask of random formulas over 8 variables.
- `instance_uses_the_sixteen_variables_at_most_three_per_clause` checks that
  the clauses use all 16 variables and have 1 to 3 literals each.
- `assign_sets_the_bit_of_each_picked_variable` checks `assign` on one vector.
- `pushes_two_to_the_n_candidates_and_at_least_ten_thousand` asserts that the
  analyzer's count after `permutations_with_replacement(16)` is 2^16.
- `analyzer_has_no_exponential_class_gap_issue_435` pins what the analyzer
  reports: time class `O(1)`, exact `O(4)`, cardinality `min(≤2^16, 1)`.

## Bench

`three_sat` in `karp_np_complete_bench` pushes 65,536 candidates per run. Local
Criterion median on 2026-12-24: 3.15 ms per run, 48 ns per candidate (`cargo
bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen AI 7 350),
measured with a 1-minute load average between 18 and 20.

## Mutants

Each was applied to the program, run with `cargo test -p karp_np_complete
--features io --test three_sat --no-fail-fast` and reverted. Every mutant is
killed by at least one test with fixed inputs, so the result does not depend on
proptest, whose kills are not listed. None survived.

Killed by `assign_sets_the_bit_of_each_picked_variable`:

- `**pick == 0` in assign

Killed by `assign_sets_the_bit_of_each_picked_variable`,
`returns_the_witness_that_backtracking_finds`,
`witness_makes_a_literal_true_in_every_clause`:

- `(2 << variable)` in assign

Killed by `an_empty_formula_is_satisfied_by_all_false`,
`returns_the_witness_that_backtracking_finds`,
`the_lowest_of_several_witnesses_is_kept`:

- lowest comparator reversed

Killed by `analyzer_has_no_exponential_class_gap_issue_435`,
`returns_the_witness_that_backtracking_finds`,
`witness_makes_a_literal_true_in_every_clause`:

- `keep_first_n(2, ..)`
- `filter(satisfies_instance)` removed

Killed by `analyzer_has_no_exponential_class_gap_issue_435`,
`pushes_two_to_the_n_candidates_and_at_least_ten_thousand`:

- `range(0, 3)`

Killed by `returns_the_witness_that_backtracking_finds`,
`witness_makes_a_literal_true_in_every_clause`:

- wrapper skips the first clause
- wrapper negates

Killed by `a_negated_literal_holds_when_its_variable_is_false`,
`an_empty_formula_is_satisfied_by_all_false`,
`contradicting_unit_clauses_cannot_be_satisfied`, `every_clause_has_to_hold`,
`returns_the_witness_that_backtracking_finds`,
`witness_makes_a_literal_true_in_every_clause`:

- `all` to `any` in satisfies

Killed by `a_negated_literal_holds_when_its_variable_is_false`,
`each_of_the_three_positions_can_satisfy_a_clause`, `every_clause_has_to_hold`,
`returns_the_witness_that_backtracking_finds`,
`the_lowest_of_several_witnesses_is_kept`,
`witness_makes_a_literal_true_in_every_clause`:

- first literal ignored
- `||` to `&&` after the first literal
- `> 0` to `< 0` in holds
- variable offset dropped
- `== 1` to `== 0` in holds

Killed by `each_of_the_three_positions_can_satisfy_a_clause`,
`returns_the_witness_that_backtracking_finds`,
`witness_makes_a_literal_true_in_every_clause`:

- second literal ignored
- third literal ignored

Killed by `a_clause_without_literals_cannot_be_satisfied`,
`a_negated_literal_holds_when_its_variable_is_false`,
`contradicting_unit_clauses_cannot_be_satisfied`,
`each_of_the_three_positions_can_satisfy_a_clause`, `every_clause_has_to_hold`,
`the_lowest_of_several_witnesses_is_kept`:

- absent literal holds

## Missing abstractions

Extension numbers are those of
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- E1, `subsets()`. The language has no stream of the subsets of a stream, so
  each candidate is a vector of 16 picks, `assign` loops over it to build a
  bit mask, and the size is a literal in the program text.
- E4, relation stages. A function in a stream sees one item and nothing else.
  The instance is therefore kept in a function of the program, not read from a
  file, and the pass over the clauses is a loop inside a function, where the
  analyzer does not count it
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)).
- E5, `take`. `keep_first_n` reads all 65,536 candidates even after it has
  found a witness.
- E8, array fields. A struct field cannot be an array, so the three literals of
  a clause are three fields, `first`, `second` and `third`, with 0 for no
  literal. With E8 they could be one array of length 3.
- The candidate count is exact but the analyzer has no exponential class
  ([#435](https://github.com/DominicBurkart/marigold/issues/435)).
