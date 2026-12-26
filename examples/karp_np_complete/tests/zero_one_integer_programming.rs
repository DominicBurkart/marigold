use std::collections::BTreeMap;
use std::str::FromStr;

use karp_np_complete::zero_one_integer_programming::{
    assign, bounds, lowest_vector, matrix, run, solves, Vector, SOURCE,
};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;

const VARIABLES: usize = 16;

fn witness_by_total_table(
    variables: usize,
    matrix: &[[i64; VARIABLES]],
    bounds: &[i64],
) -> Option<Vector> {
    let mut lowest_by_totals = BTreeMap::from([(vec![0; matrix.len()], 0u32)]);
    for column in 0..variables {
        for (totals, values) in lowest_by_totals.clone() {
            let with: Vec<i64> = totals
                .iter()
                .zip(matrix)
                .map(|(total, row)| total + row[column])
                .collect();
            lowest_by_totals
                .entry(with)
                .or_insert(values | (1 << column));
        }
    }
    lowest_by_totals
        .get(bounds)
        .map(|&values| Vector { values })
}

fn witness_by_program_functions(
    variables: usize,
    matrix: &[[i64; VARIABLES]],
    bounds: &[i64],
) -> Option<Vector> {
    (0u32..1 << variables)
        .filter(|&values| solves(values, matrix, bounds))
        .map(|values| Vector { values })
        .max_by(lowest_vector)
}

fn row(leading: &[i64]) -> [i64; VARIABLES] {
    let mut row = [0; VARIABLES];
    row[..leading.len()].copy_from_slice(leading);
    row
}

fn assert_witness(
    variables: usize,
    matrix: &[[i64; VARIABLES]],
    bounds: &[i64],
    expected: Option<u32>,
) {
    let expected = expected.map(|values| Vector { values });
    assert_eq!(
        witness_by_program_functions(variables, matrix, bounds),
        expected
    );
    assert_eq!(witness_by_total_table(variables, matrix, bounds), expected);
}

#[test]
fn returns_the_witness_that_the_total_table_finds() {
    let witness = witness_by_total_table(VARIABLES, &matrix(), &bounds());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn witness_columns_add_up_to_the_bounds() {
    let found = karp_np_complete::block_on(run());
    assert_eq!(found.len(), 1);
    let mut totals = [0; 4];
    for column in (0..VARIABLES).filter(|column| found[0].values & (1 << column) != 0) {
        for (total, row) in totals.iter_mut().zip(matrix()) {
            *total += row[column];
        }
    }
    assert_eq!(totals, bounds());
}

#[test]
fn assign_sets_the_bit_of_each_picked_column() {
    let mut picks = [0; VARIABLES];
    picks[0] = 1;
    picks[3] = 1;
    assert_eq!(assign(picks), Vector { values: 0b1001 });
}

#[test]
fn a_system_without_rows_is_solved_by_all_zeros() {
    assert_witness(2, &[], &[], Some(0));
}

#[test]
fn a_total_beyond_reach_has_no_solution() {
    assert_witness(2, &[row(&[1, 1])], &[3], None);
}

#[test]
fn a_total_above_the_bound_is_not_a_solution() {
    assert_witness(1, &[row(&[2])], &[1], None);
}

#[test]
fn the_lowest_of_several_solutions_is_kept() {
    assert_witness(2, &[row(&[1, 1])], &[1], Some(1));
}

#[test]
fn negative_coefficients_subtract() {
    assert_witness(2, &[row(&[2, -1])], &[1], Some(0b11));
}

#[test]
fn every_row_has_to_be_met() {
    assert_witness(2, &[row(&[1, 0]), row(&[0, 1])], &[1, 1], Some(0b11));
}

#[test]
fn pushes_two_to_the_n_candidates_and_at_least_ten_thousand() {
    let analysis = marigold_analyze_with_sizes(SOURCE, &InputSizes::new()).unwrap();
    let stages = &analysis.streams[0].stages;
    assert_eq!(stages[1].stage, "permutations_with_replacement(16)");
    let candidates = &stages[1].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Exact);
    let count = candidates.evaluate(&SizeBindings::new()).lo.unwrap();
    assert_eq!(count, BigUint::from(1u32) << VARIABLES);
    assert!(count >= BigUint::from(10_000u32));
}

#[test]
fn analyzer_has_no_exponential_class_gap_issue_435() {
    let analysis = marigold_analyze(SOURCE).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    let stream = &analysis.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(4)").unwrap()
    );
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(4)").unwrap()
    );
    assert_eq!(stream.cardinality.to_string(), "min(≤2^16, 1)");
    assert!(stream.collects_input);
}

proptest! {
    #[test]
    fn program_functions_match_the_total_table_on_random_systems(
        (rows, bounds) in (0usize..=3).prop_flat_map(|m| (
            proptest::collection::vec(proptest::collection::vec(-3i64..=3, 8), m),
            proptest::collection::vec(-6i64..=6, m),
        )),
    ) {
        let matrix: Vec<[i64; VARIABLES]> = rows.iter().map(|leading| row(leading)).collect();
        prop_assert_eq!(
            witness_by_program_functions(8, &matrix, &bounds),
            witness_by_total_table(8, &matrix, &bounds)
        );
    }
}
