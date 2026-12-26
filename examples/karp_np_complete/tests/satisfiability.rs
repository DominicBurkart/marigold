use karp_np_complete::satisfiability::{
    assign, clauses, lowest_values, run, satisfies, Assignment, Clause, SOURCE,
};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;
use std::str::FromStr;

const VARIABLES: usize = 16;

type Formula = Vec<Vec<(usize, bool)>>;

fn formula(clauses: &[Clause]) -> Formula {
    clauses
        .iter()
        .map(|clause| {
            (0..32)
                .flat_map(|variable| {
                    [(clause.positive, true), (clause.negative, false)]
                        .into_iter()
                        .filter(move |(mask, _)| mask & (1 << variable) != 0)
                        .map(move |(_, wanted)| (variable, wanted))
                })
                .collect()
        })
        .collect()
}

fn extend(formula: &Formula, values: u32, undecided: usize) -> Option<u32> {
    let falsified = formula.iter().any(|clause| {
        clause.iter().all(|&(variable, wanted)| {
            variable >= undecided && (values & (1 << variable) != 0) != wanted
        })
    });
    if falsified {
        return None;
    }
    if undecided == 0 {
        return Some(values);
    }
    let variable = undecided - 1;
    extend(formula, values, variable)
        .or_else(|| extend(formula, values | (1 << variable), variable))
}

fn witness_by_backtracking(variables: usize, clauses: &[Clause]) -> Option<Assignment> {
    extend(&formula(clauses), 0, variables).map(|values| Assignment { values })
}

fn witness_by_program_functions(variables: usize, clauses: &[Clause]) -> Option<Assignment> {
    (0u32..1 << variables)
        .filter(|&values| satisfies(values, clauses))
        .map(|values| Assignment { values })
        .max_by(lowest_values)
}

fn assert_witness(variables: usize, clauses: &[Clause], expected: Option<u32>) {
    let expected = expected.map(|values| Assignment { values });
    assert_eq!(witness_by_program_functions(variables, clauses), expected);
    assert_eq!(witness_by_backtracking(variables, clauses), expected);
}

#[test]
fn returns_the_witness_that_backtracking_finds() {
    let witness = witness_by_backtracking(VARIABLES, &clauses());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn witness_makes_a_literal_true_in_every_clause() {
    let found = karp_np_complete::block_on(run());
    assert_eq!(found.len(), 1);
    for clause in formula(&clauses()) {
        assert!(clause
            .iter()
            .any(|&(variable, wanted)| (found[0].values & (1 << variable) != 0) == wanted));
    }
}

#[test]
fn instance_uses_the_sixteen_variables_and_has_long_clauses() {
    let formula = formula(&clauses());
    let used: std::collections::BTreeSet<usize> = formula
        .iter()
        .flatten()
        .map(|&(variable, _)| variable)
        .collect();
    assert_eq!(used, (0..VARIABLES).collect());
    assert!(formula.iter().any(|clause| clause.len() > 3));
}

#[test]
fn assign_sets_the_bit_of_each_picked_variable() {
    let mut picks = [0; VARIABLES];
    picks[0] = 1;
    picks[3] = 1;
    assert_eq!(assign(picks), Assignment { values: 0b1001 });
}

fn clause(positive: u32, negative: u32) -> Clause {
    Clause { positive, negative }
}

#[test]
fn an_empty_formula_is_satisfied_by_all_false() {
    assert_witness(2, &[], Some(0));
}

#[test]
fn an_empty_clause_cannot_be_satisfied() {
    assert_witness(2, &[clause(0, 0)], None);
}

#[test]
fn contradicting_unit_clauses_cannot_be_satisfied() {
    assert_witness(1, &[clause(1, 0), clause(0, 1)], None);
}

#[test]
fn the_lowest_of_several_witnesses_is_kept() {
    assert_witness(2, &[clause(0b11, 0)], Some(1));
}

#[test]
fn a_negated_literal_holds_when_its_variable_is_false() {
    assert_witness(2, &[clause(0b10, 0), clause(0, 0b01)], Some(0b10));
}

#[test]
fn every_clause_has_to_hold() {
    assert_witness(2, &[clause(0b01, 0), clause(0b10, 0)], Some(0b11));
}

proptest! {
    #[test]
    fn program_functions_match_backtracking_on_random_formulas(
        masks in proptest::collection::vec((0u32..256, 0u32..256), 0..=20),
    ) {
        let clauses: Vec<Clause> = masks.into_iter().map(|(p, n)| clause(p, n)).collect();
        prop_assert_eq!(
            witness_by_program_functions(8, &clauses),
            witness_by_backtracking(8, &clauses)
        );
    }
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
