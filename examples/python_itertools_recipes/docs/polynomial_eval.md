# polynomial_eval

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. The program uses Horner's rule, which the recipe
  avoids, and works modulo a prime. `enumerate`, [#499][i499] E7, removes
  the first. The second stays: see "The workaround".
- Recipe: `polynomial_eval`, under the heading "Polynomial arithmetic" of
  the [Itertools Recipes][recipes] code block.
- Computes: the value at x = 5, modulo 1,000,000,007, of the polynomial
  whose coefficients are the rows of
  `programs/polynomial_eval/coefficients.csv`, highest degree first.
- Output: one `i64` in 0 to 1,000,000,006.
- Canonical: n items in, time O(n), space O(1).
- Analyzer, with the input bound to `n`: `$n` items in, 1 out, time
  `O(n)`, space `O(1)`. It matches.

## Program

```text
read_file("coefficients.csv", csv, struct=Coefficient)
    .ok_or_panic()
    .fold(0, horner_step)
    .return
```

## The workaround

- The recipe sums each coefficient times a power of x, and its docstring
  says that this is numerically more stable than Horner's method. The
  program uses Horner's rule all the same: one multiplication and one
  addition per coefficient is a fold step and needs no position, while
  the recipe's form needs each coefficient's degree. In this crate only
  the oracle has the recipe's form. Horner's rule relies on a fold
  receiving rows in file order.
- With `enumerate` ([#499][i499] E7) and the coefficients listed lowest
  degree first, a `map` could turn each coefficient into its term and a
  `fold` could add the terms. In integer
  arithmetic the two forms give the same value, so the tests cannot tell
  them apart; the recipe's point about stability concerns floating-point
  input, which the program does not take.
- The arithmetic is modulo a prime, a narrower scope. The exact value of
  a polynomial of 10,000 terms at 5 has about 7,000 digits, and a stream
  item has a fixed size. [#502][i502] lists arbitrary-precision integers
  under "Not proposed", so this stays.

Other differences from the recipe:

- The point is the constant in `point`, because a program has no scalar
  parameter. With [#499][i499] E4 (`fold_each`) the points would be a
  stream, each folded over the coefficients.

## Instance

`coefficients.csv` has one column, `value`, and 10,000 rows drawn from
-1000 to 1000 with seed 7 by `generated_values` in
`tests/polynomial_eval.rs`.

## Tests

`tests/polynomial_eval.rs`, built with the `io` feature.

- The oracle is the sum of each coefficient times x to its degree, with the
  power computed by repeated squaring.
- `evaluates_the_polynomial_of_the_instance` compares the program with the
  oracle on the instance.
- `example_quoted_from_the_python_documentation` runs the program on the
  example in the recipe's code block, `polynomial_eval([1, -4, -17, 60],
  x=5) → 0` (quoted from the Python documentation). The program's point is 5
  for this reason.
- `matches_the_sum_of_powers_on_random_files` runs the program on random
  files of 0 to 40 rows with `run_in`.
- `polynomial_without_coefficients_is_zero` runs it on a file that holds
  only the header.
- `panics_on_a_row_that_is_not_an_integer` runs it on a file with the row
  `x`. It is the crate's one test of a row that is not a number.
- `step_function_matches_the_sum_of_powers_at_random_points` folds the
  program's `horner` function at random points and moduli.
- `analyzer_reports_linear_time_and_constant_space` asserts the canonical
  figures above.

## Bench

`polynomial_eval` in `python_itertools_recipes_bench` pushes 10,000 coefficients
per run. Local Criterion median on 2026-12-24: 0.93 ms per run, 93 ns per
coefficient (`cargo bench -p python_itertools_recipes --bench
python_itertools_recipes_bench --features tokio,io`, AMD Ryzen AI 7 350, load
average about 20 from other jobs, so read it as an upper bound).

## Mutants

Each was applied to the program, run with `cargo test -p
python_itertools_recipes --all-features --test polynomial_eval --no-fail-fast`
and reverted. All were killed. The modulus mutant survived until the tests
stopped reading the point and the modulus from the program.

- `5` in `point` changed to `3`: killed by
  `evaluates_the_polynomial_of_the_instance`,
  `matches_the_sum_of_powers_on_random_files`.
- `total * x + coefficient` changed to `total + x * coefficient`: killed by
  `evaluates_the_polynomial_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_the_sum_of_powers_on_random_files`,
  `step_function_matches_the_sum_of_powers_at_random_points`.
- `(total * x + coefficient).rem_euclid(modulus)` changed to `(total * x +
  coefficient) % modulus`: killed by
  `matches_the_sum_of_powers_on_random_files`,
  `step_function_matches_the_sum_of_powers_at_random_points`.
- `1000000007` in `modulus` changed to `1000000009`: killed by
  `evaluates_the_polynomial_of_the_instance`,
  `matches_the_sum_of_powers_on_random_files`.
- `fold(0, horner_step)` changed to `fold(1, horner_step)`: killed by
  `evaluates_the_polynomial_of_the_instance`,
  `example_quoted_from_the_python_documentation`,
  `matches_the_sum_of_powers_on_random_files`,
  `polynomial_without_coefficients_is_zero`.
- `ok_or_panic()` changed to `ok()`: killed by
  `analyzer_reports_linear_time_and_constant_space`,
  `panics_on_a_row_that_is_not_an_integer`.
- `fold(0, horner_step)` changed to `fold(1000000007, horner_step)`: killed by
  `polynomial_without_coefficients_is_zero`.

[recipes]: https://docs.python.org/3.15/library/itertools.html#itertools-recipes
[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
