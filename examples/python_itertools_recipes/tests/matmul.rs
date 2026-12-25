#![cfg(feature = "io")]

mod common;

use std::fs;
use std::path::Path;

use common::{analyze, assert_committed, cases, choose, csv, instance, table, Generator};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::matmul::{
    first_matrix_first, joins, run, run_in, MatrixEntry, INSTANCE_DIR, SOURCE,
};

const SIDE: usize = 9;
const HEADER: &str = "matrix,row,col,value";

type Matrix = Vec<Vec<i64>>;
type Product = [[i64; SIDE]; SIDE];

fn random_matrix(generator: &mut Generator, rows: usize, cols: usize) -> Matrix {
    (0..rows)
        .map(|_| (0..cols).map(|_| generator.between(-99, 99)).collect())
        .collect()
}

fn generated_matrices() -> [Matrix; 2] {
    let mut generator = Generator::new(12);
    [
        random_matrix(&mut generator, SIDE, SIDE),
        random_matrix(&mut generator, SIDE, SIDE),
    ]
}

fn entry_lines(matrices: &[Matrix]) -> Vec<String> {
    let mut rows = Vec::new();
    for (matrix, cells) in matrices.iter().enumerate() {
        for (row, values) in cells.iter().enumerate() {
            for (col, value) in values.iter().enumerate() {
                rows.push(format!("{matrix},{row},{col},{value}"));
            }
        }
    }
    rows
}

fn entry_rows(matrices: &[Matrix]) -> String {
    csv(HEADER, entry_lines(matrices))
}

fn shuffled(mut rows: Vec<String>, generator: &mut Generator) -> Vec<String> {
    for last in (1..rows.len()).rev() {
        rows.swap(last, generator.between(0, last as i64) as usize);
    }
    rows
}

fn quoted_matrices() -> [Matrix; 2] {
    [vec![vec![7, 5], vec![3, 5]], vec![vec![2, 5], vec![7, 9]]]
}

fn quoted_product() -> Product {
    pad(&vec![vec![49, 80], vec![41, 60]])
}

fn read_entries(dir: &Path) -> Vec<MatrixEntry> {
    let text = fs::read_to_string(dir.join("entries.csv")).unwrap();
    table(&text, HEADER)
        .iter()
        .map(|row| MatrixEntry {
            matrix: row[0] as u32,
            row: row[1] as u32,
            col: row[2] as u32,
            value: row[3],
        })
        .collect()
}

fn dense(entries: &[MatrixEntry], matrix: u32) -> Product {
    let mut cells = [[0; SIDE]; SIDE];
    for entry in entries.iter().filter(|entry| entry.matrix == matrix) {
        cells[entry.row as usize][entry.col as usize] = entry.value;
    }
    cells
}

fn product_by_three_loops(a: &Product, b: &Product) -> Product {
    let mut product = [[0; SIDE]; SIDE];
    for row in 0..SIDE {
        for col in 0..SIDE {
            for inner in 0..SIDE {
                product[row][col] += a[row][inner] * b[inner][col];
            }
        }
    }
    product
}

fn pad(matrix: &Matrix) -> Product {
    let mut cells = [[0; SIDE]; SIDE];
    for (row, values) in matrix.iter().enumerate() {
        cells[row][..values.len()].copy_from_slice(values);
    }
    cells
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "entries.csv",
        &entry_rows(&generated_matrices()),
    );
}

#[test]
fn multiplies_the_matrices_of_the_instance_listed_in_reverse() {
    let text = fs::read_to_string(Path::new(INSTANCE_DIR).join("entries.csv")).unwrap();
    let mut rows: Vec<String> = text.lines().skip(1).map(str::to_string).collect();
    rows.reverse();
    let dir = instance(&[("entries.csv", csv(HEADER, rows))]);
    let entries = read_entries(dir.path());
    assert_eq!(entries[0].matrix, 1);
    assert_eq!(entries[entries.len() - 1].matrix, 0);
    let expected = product_by_three_loops(&dense(&entries, 0), &dense(&entries, 1));
    assert_eq!(block_on(run_in(dir.path())), [expected]);
}

#[test]
fn multiplies_the_matrices_of_the_instance() {
    let entries = read_entries(Path::new(INSTANCE_DIR));
    assert_eq!(entries.len(), 2 * SIDE * SIDE);
    let expected = product_by_three_loops(&dense(&entries, 0), &dense(&entries, 1));
    assert!(expected.iter().flatten().all(|cell| *cell != 0));
    assert_eq!(block_on(run()), [expected]);
}

#[test]
fn example_quoted_from_the_python_documentation() {
    let dir = instance(&[("entries.csv", entry_rows(&quoted_matrices()))]);
    assert_eq!(block_on(run_in(dir.path())), [quoted_product()]);
}

#[test]
fn second_matrix_listed_first_gives_the_same_product() {
    let mut rows = entry_lines(&quoted_matrices());
    rows.rotate_left(4);
    assert!(rows[0].starts_with("1,"));
    let dir = instance(&[("entries.csv", csv(HEADER, rows))]);
    assert_eq!(block_on(run_in(dir.path())), [quoted_product()]);
}

#[test]
fn entries_of_a_third_matrix_take_no_part_in_the_product() {
    let [first, second] = quoted_matrices();
    let third = vec![vec![11, 13], vec![17, 19]];
    let dir = instance(&[("entries.csv", entry_rows(&[first, second, third]))]);
    assert_eq!(block_on(run_in(dir.path())), [quoted_product()]);
}

#[test]
fn product_of_an_empty_file_is_all_zeros() {
    let dir = instance(&[("entries.csv", csv(HEADER, []))]);
    assert_eq!(block_on(run_in(dir.path())), [[[0; SIDE]; SIDE]]);
}

#[test]
fn a_cell_left_out_counts_as_zero_and_a_cell_listed_twice_is_added_twice() {
    let mut rows = entry_lines(&quoted_matrices());
    assert_eq!(rows.remove(1), "0,0,1,5");
    rows.push("0,1,0,3".to_string());
    let dir = instance(&[("entries.csv", csv(HEADER, rows))]);
    let expected = pad(&vec![vec![14, 35], vec![47, 75]]);
    assert_eq!(block_on(run_in(dir.path())), [expected]);
}

#[test]
#[should_panic(expected = "index out of bounds: the len is 9 but the index is 9")]
fn panics_on_row_9_of_the_first_matrix() {
    let rows = ["0,9,0,1", "1,0,0,1"].map(str::to_string);
    let dir = instance(&[("entries.csv", csv(HEADER, rows))]);
    block_on(run_in(dir.path()));
}

#[test]
#[should_panic(expected = "index out of bounds: the len is 9 but the index is 9")]
fn panics_on_column_9_of_the_second_matrix() {
    let rows = ["0,0,0,1", "1,0,9,1"].map(str::to_string);
    let dir = instance(&[("entries.csv", csv(HEADER, rows))]);
    block_on(run_in(dir.path()));
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let rows = read_entries(Path::new(INSTANCE_DIR)).len();
    assert_eq!(choose(rows as u64, 2), 13_041);
}

#[test]
fn checks_every_pair_of_entries_to_find_the_729_products_gap_issue_502() {
    let report = analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "combinations(2): C($n, 2)",
            "map(...): C($n, 2)",
            "filter(...): 0 to C($n, 2)",
            "map(...): 0 to C($n, 2)",
            "fold(...): 1"
        ]
    );
    assert_eq!(report.time, "O(C(n,2))");
    assert_eq!(report.exact_time, "O(5C(n,2) + n)");
    assert_eq!(report.space, "O(n)");
    assert_eq!(report.exact_space, "O(n)");

    let entries = read_entries(Path::new(INSTANCE_DIR));
    let joined = (0..entries.len())
        .flat_map(|first| (first + 1..entries.len()).map(move |second| (first, second)))
        .filter(|&(first, second)| joins(first_matrix_first([entries[first], entries[second]])))
        .count();
    assert_eq!(joined, SIDE * SIDE * SIDE);
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_three_loops_on_random_matrices(
        (rows, inner, cols) in (1usize..=4, 1usize..=4, 1usize..=4),
        seed in any::<u64>(),
    ) {
        let mut generator = Generator::new(seed);
        let matrices = [
            random_matrix(&mut generator, rows, inner),
            random_matrix(&mut generator, inner, cols),
        ];
        let rows = shuffled(entry_lines(&matrices), &mut generator);
        let dir = instance(&[("entries.csv", csv(HEADER, rows))]);
        let expected = product_by_three_loops(&pad(&matrices[0]), &pad(&matrices[1]));
        prop_assert_eq!(block_on(run_in(dir.path())), [expected]);
    }
}
