# spectral_norm

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. The program gives the task's answer by the task's
  method, but every fold step copies the three vectors, so it costs
  O(k \* N^3) where the task costs O(k \* N^2).
  [#524](https://github.com/DominicBurkart/marigold/issues/524) records the
  cost of the copy and has not decided how to remove it: see "Gap".
- Source: the Benchmarks Game task
  [spectral-norm](https://benchmarksgame-team.pages.debian.net/benchmarksgame/description/spectralnorm.html),
  section "How to implement". Background named by that page: MathWorld,
  [Hundred-Dollar, Hundred-Digit Challenge Problems](https://mathworld.wolfram.com/Hundred-DollarHundred-DigitChallengeProblems.html)
  and [Spectral Norm](https://mathworld.wolfram.com/SpectralNorm.html). See
  also [Matrix norm](https://en.wikipedia.org/wiki/Matrix_norm) and
  [Power iteration](https://en.wikipedia.org/wiki/Power_iteration).
- Computes: an approximation of the spectral norm of the 100 by 100 corner
  of the infinite matrix A whose entries are 1, 1/2, 1/3 and so on, laid
  along its anti-diagonals. It runs ten rounds of the power method on A
  transposed times A, two multiplications by that product in each round.
- Output: one `f64`, the norm.
- Canonical: 40 products of a matrix and a vector, N \* N terms each, so
  O(k \* N^2) time for k products, and O(N) space for the vectors. Here
  k = 40 and N = 100.
- This program: the same k \* N^2 terms, each with a copy of 3N numbers, so
  O(k \* N^3) time. Measured: 87 ns per term at N = 100, 171 ns at N = 200
  and 283 ns at N = 400. See "Gap".
- Analyzer: 400,000 items into the fold and 1 out, as it should be. Time
  class `O(1)`, because the range is a literal
  ([#415](https://github.com/DominicBurkart/marigold/issues/415)). The copy
  is a cost of the fold step that the analyzer does not count
  ([#416](https://github.com/DominicBurkart/marigold/issues/416)). Space
  class `O(1)`, where the fold holds three vectors of N numbers
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)).

## Program

```text
range(0, 400000)
    .fold(start, accumulate)
    .map(norm)
    .return
```

One item is one term of one product: the entry at a row and a column,
times one element of a vector. `accumulate` is one fold step. It adds the
term to one element of the vector being built. It has no loop, but it
takes the three vectors by value and returns them by value.

The entry at row i and column j, both counted from 0, is 1 over
(i + j)(i + j + 1) / 2 + i + 1.

The method multiplies a vector of ones by A, the result by A transposed,
that result by A again, and so on, 40 times. Counting the products
from 0, those with an even number use A and those with an odd number use A
transposed, which is the same
entry with row and column exchanged. The norm is computed from the vector
after the last product, u, and the one two products earlier, v: the square
root of u.v over v.v.

The state is three vectors. Product p reads slot p modulo 3 and writes the
next slot, wrapping from 2 to 0, so the slot it writes last held the
vector from three
products ago, which nothing needs any more. `accumulate` starts each row's
sum afresh at column 0. After product 39 the newest vector is in slot 1 and
the one two products older in slot 2, and `norm` reads those.

The description page defines the matrix and names the method, and points
at one of the site's programs for the details. That program page was not
opened when this program was written. The entry formula follows from the
description's picture of the matrix, and the test checks it against a
table filled by counting along the anti-diagonals. The number of rounds,
ten, is checked against the oracle's vectors
(`fold_ends_with_the_vectors_of_the_tenth_round`), not by the published
value: see "Tests". The unpublished research notes for #503 name the page
as
[spectral-norm Java #1](https://benchmarksgame-team.pages.debian.net/benchmarksgame/program/spectralnorm-javavm-1.html),
contributed by Jarkko Miettinen and modified by Isaac Gouy; the address
and the credit are UNVERIFIED here.

N is written in three places that must agree: `size()`, the array type
`[[f64; 100]; 3]` and the term count 400,000, which is 40 \* N \* N. A type
and a `range` bound are literals, so the program cannot derive them from
`size()`. `norm` reads slots 1 and 2, which is right only because 40
leaves remainder 1 when divided by 3.
`size_type_and_term_count_agree` checks all of this.

## Gap

**The copy.** A fold step takes its state by value and returns a new
state, and the generated code moves that value into and out of the step
for every item. Here the state is 2,400 bytes and the step changes 8 of
them. Measured on 2026-12-25 with the generated stream, best of seven
runs, on a machine that was running other jobs:

| N | terms | state | by value | in a `Box` |
| --- | --- | --- | --- | --- |
| 100 | 400,000 | 2,400 bytes | 87 ns per term | 6.8 ns per term |
| 200 | 1,600,000 | 4,800 bytes | 171 ns per term | 8.6 ns per term |
| 400 | 6,400,000 | 9,600 bytes | 283 ns per term | 4.6 ns per term |

The by-value cost grows with N, so the cost per term is O(N) and the
program is O(k * N^3). At N = 100 about nine tenths of the bench is the
copy. This is the fault #498 lists as defect 3 for `tsp_held_karp`, and
[#524](https://github.com/DominicBurkart/marigold/issues/524) records it
with these figures.

The last column is the same program with `std::boxed::Box<[[f64; N]; 3]>`
as the state. Marigold 0.3.0 accepts it, because it does not check the
type of a fold state, and the fold then moves a pointer. It is not
shipped: invariant I5 of #499 says values are fixed-size and `Copy`, so a
later version need not keep accepting a boxed state. The column shows what the
stream costs without the copy.

No accepted proposal removes the copy:

- `cross` ([#502](https://github.com/DominicBurkart/marigold/issues/502),
  S9) removes the flat index, below. The state stays.
- Array fields
  ([#499](https://github.com/DominicBurkart/marigold/issues/499), E8) and
  `f64` fields
  ([#519](https://github.com/DominicBurkart/marigold/issues/519)) would
  make the state a `struct` with a field per vector. It would still be
  2,400 bytes passed by value.
- Without a fold state at all, each product would be a stream:
  `cross(rows, vector).fold_by(row, zero, add_term)` (#502, S9 and S2)
  yields the next vector as N items. Feeding it to the next product, 40
  times, is `repeat(k, body)`, which #502 lists under "Not proposed".
- A fold whose step updates its state in place would remove it. #524
  lists that as one of three options, beside generated code that keeps the
  state in one place and a documented boxed state, and chooses none.

**The flat index.** The items are the triples of a product number, a row
and a column: 40 by 100 by 100. No source yields the product of three
ranges, so the stream is a flat index and `accumulate` decodes it with
division and remainder. With `cross` (#502, S9) the source would be
`cross(range(0, 40), cross(range(0, 100), range(0, 100)))`, and the item
would carry the three numbers.

**The bare array.** The state is `[[f64; 100]; 3]`, addressed by slot
number, because a `struct` field cannot be an array (#499, E8) and a
`struct` cannot hold an `f64` (#519).

The 40 products are not 40 streams, because each needs the vector the one
before produced. #499 rejects a loop at stream level (its section
"Rejected"), so one fold runs over all terms.

## Departures from the task

The cost, above: O(k \* N^3) for O(k \* N^2). The method and the answer are
the task's. The task prints the norm; the program returns it.

## Instance

The terms are generated by the stream. There is no input file. N = 100 is
the size for which the site publishes an output.

## Tests

`tests/spectral_norm.rs`.

- `run_returns_the_published_norm` compares the run, to nine decimals, with
  the value the site publishes for N = 100, 1.274219991
  (<https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/spectralnorm-output.txt>).
- The oracle builds the matrix as a table by counting along the
  anti-diagonals, multiplies its transpose by it once, and runs the power
  method on that one matrix.
  `run_matches_the_power_method_on_an_explicit_gram_matrix` compares the
  norms.
- The norm stops changing well before the tenth round, so it cannot show
  how many products were done. `fold_ends_with_the_vectors_of_the_tenth_round`
  can: the vectors grow with every product, and the test compares the two
  the fold ends with against the oracle's.
- `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`
  folds the first one, two and three products and compares each vector
  with the oracle's table.
- `entries_count_along_the_anti_diagonals` checks the entry formula against
  the first six fractions, by hand, and against the whole table.
- `single_terms_worked_by_hand` and `a_term_adds_one_product_to_one_row`
  cover one fold step: which slot it reads and writes, that it starts a row
  afresh at column 0, and that it changes nothing else.
- `norm_divides_by_the_older_vector` pins which of the two vectors is the
  divisor.
- `term_count_is_exact_but_classes_are_constant_gap_issue_415` and
  `three_vectors_in_the_fold_are_reported_as_constant_space_gap_issue_501`
  pin the analyzer's report.
- `fold_state_copy_is_not_counted_gap_issue_416` pins the gap: the state
  is 2,400 bytes, and the analyzer's whole report for this program equals
  its report for a fold of the same length whose state is one `i32` and
  whose step does nothing.
- `size_type_and_term_count_agree` holds the three places N is written to
  each other.

Tolerances. Comparisons with the oracle use a relative 1e-12. The oracle
sums the same terms in another order, and 40 products of 100 terms leave
the two a few thousand rounding errors of 1.1e-16 apart at most. The
published value has nine decimals and is compared as text.

What the published value proves, by the mutants below: the size of the
entries, the reset of each row's sum, the slot order and the formula in
`norm`. It cannot tell A from its transpose, or a start vector of ones
from one of twos, because neither changes the norm, and it does not fix
the number of rounds, because the norm stops changing before the tenth.
Those three are checked against the oracle and by hand, not against the
site. The two mutants that shorten the range are killed by the published
value only because `norm` then reads the wrong slots.

## Bench

`spectral_norm` in `benchmarks_game_bench` pushes 400,000 terms per run.
Local Criterion median on 2026-12-25: 37.44 ms per run, 94 ns per term
(`cargo bench -p benchmarks_game --bench benchmarks_game_bench --features
tokio,io`, AMD Ryzen AI 7 350). The machine was running other jobs at a load
average of about 16, so read this as an upper bound. This is the slowest
bench of the collection, and about nine tenths of it is the copy described
under "Gap", so it reacts to changes in how a fold moves its state more than
to anything else. It is not a Benchmarks Game measurement: the site measures
N = 5,500 on its own machine.

## Mutants

Each of the 13 mutants was applied to the program, run with the command
below under `timeout 120` and restored by writing the file again. Every run
rebuilt the crate. Run on 2026-12-25. All were killed, on a suite whose
random tests have fixed seeds. After each killed mutant are the tests that
failed.

```sh
timeout 120 cargo test -p benchmarks_game --all-features --no-fail-fast \
    --test spectral_norm
```

- entry formula adds the column: `a_term_adds_one_product_to_one_row`,
  `entries_count_along_the_anti_diagonals`,
  `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`,
  `fold_ends_with_the_vectors_of_the_tenth_round`,
  `single_terms_worked_by_hand`
- transpose never used: `a_term_adds_one_product_to_one_row`,
  `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`,
  `fold_ends_with_the_vectors_of_the_tenth_round`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`, `single_terms_worked_by_hand`
- row sum not reset at column 0:
  `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`,
  `fold_ends_with_the_vectors_of_the_tenth_round`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`, `single_terms_worked_by_hand`
- product written two slots on: `a_term_adds_one_product_to_one_row`,
  `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`,
  `fold_ends_with_the_vectors_of_the_tenth_round`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`, `single_terms_worked_by_hand`
- norm divides by u.u: `norm_divides_by_the_older_vector`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`
- u and v swapped in `norm`: `norm_divides_by_the_older_vector`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`
- `range(0, 390000)`: `fold_state_copy_is_not_counted_gap_issue_416`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`, `size_type_and_term_count_agree`,
  `term_count_is_exact_but_classes_are_constant_gap_issue_415`
- square root dropped: `norm_divides_by_the_older_vector`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`
- entries doubled: `a_term_adds_one_product_to_one_row`,
  `entries_count_along_the_anti_diagonals`,
  `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`,
  `fold_ends_with_the_vectors_of_the_tenth_round`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`, `single_terms_worked_by_hand`
- start vector of twos:
  `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`,
  `fold_ends_with_the_vectors_of_the_tenth_round`,
  `single_terms_worked_by_hand`
- column decoded as the row: `a_term_adds_one_product_to_one_row`,
  `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`,
  `fold_ends_with_the_vectors_of_the_tenth_round`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`, `single_terms_worked_by_hand`
- A and its transpose exchanged:
  `a_term_adds_one_product_to_one_row`,
  `first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose`,
  `fold_ends_with_the_vectors_of_the_tenth_round`,
  `single_terms_worked_by_hand`
- `range(0, 360000)`:
  `fold_state_copy_is_not_counted_gap_issue_416`,
  `run_matches_the_power_method_on_an_explicit_gram_matrix`,
  `run_returns_the_published_norm`, `size_type_and_term_count_agree`,
  `term_count_is_exact_but_classes_are_constant_gap_issue_415`

## Missing abstractions

- A fold that does not move its whole state for every item
  ([#524](https://github.com/DominicBurkart/marigold/issues/524), which
  lists a step that updates its state in place as one option).
- `repeat` (#502, "Not proposed"), `cross` and `fold_by` (#502, S9 and
  S2), as above.
- Array fields and `f64` fields, as above (#499, E8, and #519).
- Space held in a fold
  ([#501](https://github.com/DominicBurkart/marigold/issues/501)): the
  analyzer has no way to say that this fold holds 3N numbers.
