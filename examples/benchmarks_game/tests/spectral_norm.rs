mod common;

use benchmarks_game::block_on;
use benchmarks_game::spectral_norm::{accumulate, dot, entry, norm, run, size, start, SOURCE};
use proptest::prelude::*;

const N: usize = 100;
const PRODUCTS: usize = 40;
const TERMS: usize = PRODUCTS * N * N;
const PUBLISHED_NORM: &str = "1.274219991";
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/spectralnorm-output.txt";

type Matrix = Vec<Vec<f64>>;

fn anti_diagonal_matrix(n: usize) -> Matrix {
    let mut matrix = vec![vec![0.0; n]; n];
    let mut denominator = 0.0;
    for diagonal in 0..2 * n {
        for row in 0..=diagonal {
            denominator += 1.0;
            if row < n && diagonal - row < n {
                matrix[row][diagonal - row] = 1.0 / denominator;
            }
        }
    }
    matrix
}

fn transposed_times_itself(matrix: &Matrix) -> Matrix {
    let n = matrix.len();
    let mut product = vec![vec![0.0; n]; n];
    for (i, row) in product.iter_mut().enumerate() {
        for (j, cell) in row.iter_mut().enumerate() {
            *cell = (0..n).map(|k| matrix[k][i] * matrix[k][j]).sum();
        }
    }
    product
}

fn times(matrix: &Matrix, vector: &[f64]) -> Vec<f64> {
    matrix
        .iter()
        .map(|row| row.iter().zip(vector).map(|(a, x)| a * x).sum())
        .collect()
}

fn times_transposed(matrix: &Matrix, vector: &[f64]) -> Vec<f64> {
    (0..vector.len())
        .map(|column| {
            (0..vector.len())
                .map(|row| matrix[row][column] * vector[row])
                .sum()
        })
        .collect()
}

fn power_method_on_the_gram_matrix(n: usize, rounds: usize) -> (Vec<f64>, Vec<f64>) {
    let gram = transposed_times_itself(&anti_diagonal_matrix(n));
    let mut u = vec![1.0; n];
    let mut v = vec![0.0; n];
    for _ in 0..rounds {
        v = times(&gram, &u);
        u = times(&gram, &v);
    }
    (u, v)
}

fn norm_from(u: &[f64], v: &[f64]) -> f64 {
    let uv: f64 = u.iter().zip(v).map(|(a, b)| a * b).sum();
    let vv: f64 = v.iter().map(|b| b * b).sum();
    (uv / vv).sqrt()
}

fn vectors_after(terms: usize) -> [[f64; N]; 3] {
    (0..terms as i32).fold(start(), accumulate)
}

fn assert_close(found: &[f64], expected: &[f64]) {
    assert_eq!(found.len(), expected.len());
    for (a, b) in found.iter().zip(expected) {
        assert!((a - b).abs() <= 1e-12 * b.abs(), "{a} is not {b}");
    }
}

#[test]
fn size_is_the_documented_one() {
    assert_eq!(size(), N);
}

#[test]
fn entries_count_along_the_anti_diagonals() {
    assert_eq!(entry(0, 0), 1.0);
    assert_eq!(entry(0, 1), 1.0 / 2.0);
    assert_eq!(entry(1, 0), 1.0 / 3.0);
    assert_eq!(entry(0, 2), 1.0 / 4.0);
    assert_eq!(entry(1, 1), 1.0 / 5.0);
    assert_eq!(entry(2, 0), 1.0 / 6.0);
    let matrix = anti_diagonal_matrix(N);
    for (row, cells) in matrix.iter().enumerate() {
        for (column, cell) in cells.iter().enumerate() {
            assert_eq!(entry(row, column), *cell);
        }
    }
}

#[test]
fn run_returns_the_published_norm() {
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_eq!(
        format!("{:.9}", found[0]),
        PUBLISHED_NORM,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn run_matches_the_power_method_on_an_explicit_gram_matrix() {
    let found = block_on(run());
    let (u, v) = power_method_on_the_gram_matrix(N, PRODUCTS / 4);
    assert!((found[0] - norm_from(&u, &v)).abs() < 1e-12);
}

#[test]
fn fold_ends_with_the_vectors_of_the_tenth_round() {
    let (u, v) = power_method_on_the_gram_matrix(N, PRODUCTS / 4);
    let vectors = vectors_after(TERMS);
    for row in 0..N {
        assert!((vectors[1][row] - u[row]).abs() <= 1e-12 * u[row]);
        assert!((vectors[2][row] - v[row]).abs() <= 1e-12 * v[row]);
    }
    assert!(u[0] > 1.5 * v[0]);
}

#[test]
fn first_product_is_the_matrix_times_ones_and_the_second_uses_the_transpose() {
    let matrix = anti_diagonal_matrix(N);
    let ones = vec![1.0; N];
    let row_sums = times(&matrix, &ones);
    let first = vectors_after(N * N);
    assert_eq!(first[0], [1.0; N]);
    assert_close(&first[1], &row_sums);
    let second = vectors_after(2 * N * N);
    assert_close(&second[1], &row_sums);
    assert_close(&second[2], &times_transposed(&matrix, &row_sums));
    let third = vectors_after(3 * N * N);
    assert_close(&third[0], &times(&matrix, &second[2]));
    assert_close(&third[2], &second[2]);
}

#[test]
fn single_terms_worked_by_hand() {
    let first = accumulate(start(), 0);
    assert_eq!(first[1][0], 1.0);
    assert_eq!(first[1][1], 0.0);
    let second = accumulate(first, 1);
    assert_eq!(second[1][0], 1.0 + 1.0 / 2.0);
    let mut stale = start();
    stale[1][3] = 99.0;
    let row_three_starts = accumulate(stale, 300);
    assert_eq!(row_three_starts[1][3], 1.0 / 10.0);
    let mut from_second_slot = start();
    from_second_slot[1][1] = 6.0;
    let transposed = accumulate(from_second_slot, 10_001);
    assert_eq!(transposed[2][0], 6.0 / 3.0);
    assert_eq!(transposed[0], [1.0; N]);
}

#[test]
fn norm_divides_by_the_older_vector() {
    let twos = [2.0; N];
    let ones = [1.0; N];
    assert_eq!(norm([[0.0; N], twos, ones]), 2.0_f64.sqrt());
    assert_eq!(norm([[7.0; N], ones, twos]), 0.5_f64.sqrt());
    assert_eq!(dot(&[1.0, 2.0, 3.0], &[4.0, 5.0, 6.0]), 32.0);
}

#[test]
fn term_count_is_exact_but_classes_are_constant_gap_issue_415() {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(
        report.stages,
        ["input: 400000", "fold(...): 1", "map(...): 1"]
    );
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(2)");
}

#[test]
fn fold_state_copy_is_not_counted_gap_issue_416() {
    assert_eq!(std::mem::size_of_val(&start()), 3 * N * 8);
    let idle = "fn zero() -> i32 { 0 }
fn same(total: i32, _term: i32) -> i32 { total }
fn out(total: i32) -> i32 { total }
range(0, 400000).fold(zero, same).map(out).return";
    assert_eq!(common::analyze(SOURCE, 0), common::analyze(idle, 0));
}

#[test]
fn size_type_and_term_count_agree() {
    let vectors = start();
    assert_eq!(vectors.len(), 3);
    assert_eq!(vectors[0].len(), size());
    assert_eq!(TERMS, PRODUCTS * size() * size());
    assert_eq!(PRODUCTS % 3, 1);
    let report = common::analyze(SOURCE, 0);
    assert_eq!(report.stages[0], format!("input: {TERMS}"));
}

#[test]
fn three_vectors_in_the_fold_are_reported_as_constant_space_gap_issue_501() {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(64, 503))]

    #[test]
    fn a_term_adds_one_product_to_one_row(
        product in 0usize..PRODUCTS,
        row in 0usize..N,
        column in 1usize..N,
        values in proptest::array::uniform3(-4.0f64..4.0),
    ) {
        let mut vectors = start();
        let from = product % 3;
        let into = (product + 1) % 3;
        vectors[from][column] = values[0];
        vectors[into][row] = values[1];
        vectors[(product + 2) % 3][row] = values[2];
        let term = (product * N * N + row * N + column) as i32;
        let next = accumulate(vectors, term);
        let matrix = anti_diagonal_matrix(N);
        let coefficient = if product % 2 == 0 { matrix[row][column] } else { matrix[column][row] };
        prop_assert_eq!(next[into][row], values[1] + coefficient * values[0]);
        let mut unchanged = next;
        unchanged[into][row] = vectors[into][row];
        prop_assert_eq!(unchanged, vectors);
    }
}
