# matmul

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: gap report. `cross`, [#502][i502] S9, with a `filter`, and
  `fold_by`, [#502][i502] S2, remove the stand-ins but still test 6,561
  pairs. The keyed join that would test only the canonical 729 is under
  "Not proposed" in [#502][i502].
- Recipe: `matmul`, under the heading "Matrix operations" of the
  [Itertools Recipes][recipes] code block.
- The recipe pairs every row of the first matrix with every column of the
  second, sums the products of each pair, and emits the result row by row.
- The nearest program that runs returns the same product, for the two
  matrices in `programs/matmul/entries.csv`, each at most 9 by 9, as one
  item. It tests 13,041 pairs of entries to find the 729 that join.
- Output: one `[[i64; 9]; 9]`. Cells outside the product are 0.
- Canonical: for r by c times c by p, r * c * p multiplications, time
  O(r * c * p), space O(r * p) for the result. Here 729 multiplications.
- Analyzer, with the input bound to `n`: `C($n, 2)` candidates, time
  `O(C(n,2))`, space `O(n)`. For the 162 entries of the instance that is
  13,041 candidates, 18 times the 729 that join.

## The gap

Three stages are missing, and each has a stand-in in the nearest program:

- A source over two streams. The recipe is a product of two inputs;
  `cross(a, b)` ([#502][i502] S9) is that source. Here both matrices share
  one file, with a `matrix` column that says which one an entry belongs
  to: 0 for the first matrix, 1 for the second. The rows may come in any
  order.
- A join. `cross` followed by a `filter` would test 81 * 81 = 6,561 pairs.
  [#502][i502] lists a keyed join with fan-out, which would produce only the
  729, under "Not proposed". Here `combinations(2)` pairs every two entries
  of the one file, `map(first_matrix_first)` puts the entry of the first
  matrix first in each pair, and `filter(joins)` keeps an entry of the
  first matrix with an entry of the second whose row is the first one's
  column.
- A fold per result cell. `fold_by` ([#502][i502] S2) keyed by row and
  column would emit one item per cell. Here a single fold adds every term
  into a 9 by 9 array, which is a bare array and not a struct because a
  struct field cannot be an array ([#499][i499] E8). The array's size fixes
  the largest product.

## Nearest program

```text
read_file("entries.csv", csv, struct=MatrixEntry)
    .ok_or_panic()
    .combinations(2)
    .map(first_matrix_first)
    .filter(joins)
    .map(to_term)
    .fold(zero, add_term)
    .return
```

`first_matrix_first` orders one pair, `joins` judges one pair, `to_term`
multiplies one pair and `add_term` is one fold step.

`combinations(2)` gives each pair once, in file order, so without
`first_matrix_first` a file that lists the second matrix first would join
nothing and the product would be all zeros, with no error.

Limits:

- An entry whose `matrix` is neither 0 nor 1 joins nothing and is ignored.
- A cell that the file leaves out counts as 0. A cell listed twice is
  added twice.
- A `row` of the first matrix or a `col` of the second above 8 panics in
  `add_term`, on the array index. The dimension the two share is not
  bounded.

Each limit has a test.

## Instance

`entries.csv` has the columns `matrix`, `row`, `col` and `value`, and 162
rows: two dense 9 by 9 matrices with values drawn from -99 to 99 with seed
12 by `generated_matrices` in `tests/matmul.rs`. The file lists the first
matrix before the second; the program does not need that.

## Tests

`tests/matmul.rs`, built with the `io` feature.

- The oracle is three nested loops over two dense arrays.
- `multiplies_the_matrices_of_the_instance` compares the program with the
  oracle on the instance.
- `example_quoted_from_the_python_documentation` runs the program on the
  example in the recipe's code block, `matmul([(7, 5), (3, 5)], [(2, 5),
  (7, 9)]) → (49, 80) (41, 60)` (quoted from the Python documentation).
- `second_matrix_listed_first_gives_the_same_product` runs the same
  example with the second matrix's rows first, and
  `multiplies_the_matrices_of_the_instance_listed_in_reverse` runs the
  instance with its rows reversed.
- `entries_of_a_third_matrix_take_no_part_in_the_product` adds entries
  with `matrix` 2 to the example and expects the same product.
- `product_of_an_empty_file_is_all_zeros` runs the program on a file that
  holds only the header.
- `a_cell_left_out_counts_as_zero_and_a_cell_listed_twice_is_added_twice`
  runs the example without one cell of the first matrix and with another
  listed twice, and expects the product of the matrix those rows amount to.
- `panics_on_row_9_of_the_first_matrix` and
  `panics_on_column_9_of_the_second_matrix` expect the index panic from
  `add_term`.
- `matches_three_loops_on_random_matrices` runs the program on random
  matrices of 1 to 4 rows and columns, square or not, with their rows
  shuffled, with `run_in`.
- `checks_every_pair_of_entries_to_find_the_729_products_gap_issue_502`
  pins what the analyzer reports, and counts with the program's
  `first_matrix_first` and `joins` that 729 of the instance's pairs join.

## Bench

`matmul` in `python_itertools_recipes_bench` pushes 13,041 candidates per run.
Local Criterion median on 2026-12-25: 0.34 ms per run, 26 ns per candidate
(`cargo bench -p python_itertools_recipes --bench python_itertools_recipes_bench
--features tokio,io`, AMD Ryzen AI 7 350, load average about 15 from other jobs,
so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test matmul --no-fail-fast` and
reverted. All were killed.

- `pair[0].col == pair[1].row` changed to `pair[0].row == pair[1].row`: killed
  by `entries_of_a_third_matrix_take_no_part_in_the_product`,
  `example_quoted_from_the_python_documentation`,
  `matches_three_loops_on_random_matrices`,
  `multiplies_the_matrices_of_the_instance`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`,
  `second_matrix_listed_first_gives_the_same_product`.
- `pair[0].matrix == 0 &&` removed: killed by
  `checks_every_pair_of_entries_to_find_the_729_products_gap_issue_502`,
  `entries_of_a_third_matrix_take_no_part_in_the_product`,
  `example_quoted_from_the_python_documentation`,
  `matches_three_loops_on_random_matrices`,
  `multiplies_the_matrices_of_the_instance`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`,
  `second_matrix_listed_first_gives_the_same_product`.
- `pair[0].value * pair[1].value` changed to `pair[0].value + pair[1].value`:
  killed by `entries_of_a_third_matrix_take_no_part_in_the_product`,
  `example_quoted_from_the_python_documentation`,
  `matches_three_loops_on_random_matrices`,
  `multiplies_the_matrices_of_the_instance`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`,
  `second_matrix_listed_first_gives_the_same_product`.
- `col: pair[1].col` changed to `col: pair[1].row`: killed by
  `entries_of_a_third_matrix_take_no_part_in_the_product`,
  `example_quoted_from_the_python_documentation`,
  `matches_three_loops_on_random_matrices`,
  `multiplies_the_matrices_of_the_instance`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`,
  `second_matrix_listed_first_gives_the_same_product`.
- `+= term.value` changed to `= term.value`: killed by
  `entries_of_a_third_matrix_take_no_part_in_the_product`,
  `example_quoted_from_the_python_documentation`,
  `matches_three_loops_on_random_matrices`,
  `multiplies_the_matrices_of_the_instance`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`,
  `second_matrix_listed_first_gives_the_same_product`.
- `combinations(2)` changed to `permutations(2)`: killed by
  `checks_every_pair_of_entries_to_find_the_729_products_gap_issue_502`,
  `entries_of_a_third_matrix_take_no_part_in_the_product`,
  `example_quoted_from_the_python_documentation`,
  `matches_three_loops_on_random_matrices`,
  `multiplies_the_matrices_of_the_instance`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`,
  `second_matrix_listed_first_gives_the_same_product`.
- `.map(first_matrix_first)` removed: killed by
  `checks_every_pair_of_entries_to_find_the_729_products_gap_issue_502`,
  `matches_three_loops_on_random_matrices`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`,
  `second_matrix_listed_first_gives_the_same_product`.
- `pair[0].matrix <= pair[1].matrix` changed to `pair[0].matrix >=
  pair[1].matrix`: killed by
  `checks_every_pair_of_entries_to_find_the_729_products_gap_issue_502`,
  `entries_of_a_third_matrix_take_no_part_in_the_product`,
  `example_quoted_from_the_python_documentation`,
  `matches_three_loops_on_random_matrices`,
  `multiplies_the_matrices_of_the_instance`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`,
  `second_matrix_listed_first_gives_the_same_product`.
- `pair[0].matrix == 0 && pair[1].matrix == 1` changed to `pair[0].matrix !=
  pair[1].matrix`: killed by
  `entries_of_a_third_matrix_take_no_part_in_the_product`.
- `pair[0].col == pair[1].row` changed to `pair[0].col == pair[1].row &&
  pair[1].col < 8`: killed by
  `checks_every_pair_of_entries_to_find_the_729_products_gap_issue_502`,
  `multiplies_the_matrices_of_the_instance`,
  `multiplies_the_matrices_of_the_instance_listed_in_reverse`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
