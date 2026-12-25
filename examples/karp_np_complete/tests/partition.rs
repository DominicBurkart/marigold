use std::collections::BTreeMap;
use std::str::FromStr;

use karp_np_complete::partition::{balanced, numbers, run, smaller_left, split, Split, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;
use proptest::test_runner::TestRunner;

const NUMBER_COUNT: usize = 16;
const CANDIDATES: u32 = 65_536;
const WITNESS_LEFT: u32 = 0b1010_0110_0101;
const WITNESS_LEFT_SIZE: u32 = 6;
const HALF_OF_TOTAL: i64 = 475;

fn witness_by_difference_table(numbers: &[i64]) -> Option<Split> {
    let mut best_by_difference: BTreeMap<i64, (u32, u32)> = BTreeMap::from([(0, (0, 0))]);
    for (index, &number) in numbers.iter().enumerate() {
        let mut next: BTreeMap<i64, (u32, u32)> = BTreeMap::new();
        for (difference, (size, left)) in best_by_difference {
            let moves = [
                (difference + number, (size + 1, left | (1 << index))),
                (difference - number, (size, left)),
            ];
            for (reached, label) in moves {
                let best = next.entry(reached).or_insert(label);
                *best = label.min(*best);
            }
        }
        best_by_difference = next;
    }
    let total: i64 = numbers.iter().sum();
    best_by_difference.get(&0).map(|&(left_size, left)| Split {
        left,
        left_size,
        left_total: total / 2,
        right_total: total / 2,
    })
}

fn witness_by_program_functions(numbers: &[i64]) -> Option<Split> {
    (0u32..1 << numbers.len())
        .map(|mask| {
            let sides: Vec<i32> = (0..numbers.len())
                .map(|i| ((mask >> i) & 1) as i32)
                .collect();
            split(numbers, &sides)
        })
        .filter(|&candidate| balanced(candidate))
        .max_by(smaller_left)
}

#[test]
fn instance_has_sixteen_positive_integers() {
    let numbers = numbers();
    assert_eq!(numbers.len(), NUMBER_COUNT);
    assert!(numbers.iter().all(|&number| number > 0));
    assert_eq!(numbers.iter().sum::<i64>(), 2 * HALF_OF_TOTAL);
}

#[test]
fn returns_the_witness_that_the_difference_table_finds() {
    let witness = witness_by_difference_table(&numbers());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn returns_the_pinned_witness() {
    let found = karp_np_complete::block_on(run());
    assert_eq!(
        found,
        [Split {
            left: WITNESS_LEFT,
            left_size: WITNESS_LEFT_SIZE,
            left_total: HALF_OF_TOTAL,
            right_total: HALF_OF_TOTAL,
        }]
    );
}

#[test]
fn witness_sides_have_equal_sums() {
    let numbers = numbers();
    let found = karp_np_complete::block_on(run());
    assert_eq!(found.len(), 1);
    let on_left = |i: &usize| (found[0].left >> i) & 1 == 1;
    let left: Vec<i64> = (0..numbers.len())
        .filter(on_left)
        .map(|i| numbers[i])
        .collect();
    let right: Vec<i64> = (0..numbers.len())
        .filter(|i| !on_left(i))
        .map(|i| numbers[i])
        .collect();
    assert_eq!(left.iter().sum::<i64>(), right.iter().sum::<i64>());
    assert_eq!(left.iter().sum::<i64>(), found[0].left_total);
    assert_eq!(right.iter().sum::<i64>(), found[0].right_total);
    assert_eq!(left.len() as u32, found[0].left_size);
    assert_eq!(left.len() + right.len(), NUMBER_COUNT);
}

#[test]
fn split_puts_each_number_on_the_side_its_flag_names() {
    let found = split(&[5, 7, 11], &[1, 0, 1]);
    assert_eq!(
        found,
        Split {
            left: 0b101,
            left_size: 2,
            left_total: 16,
            right_total: 7,
        }
    );
    assert!(!balanced(found));
    assert!(balanced(split(&[5, 7, 12], &[1, 1, 0])));
}

#[test]
fn an_odd_total_has_no_witness() {
    assert_eq!(witness_by_program_functions(&[3, 5, 9]), None);
    assert_eq!(witness_by_difference_table(&[3, 5, 9]), None);
}

#[test]
fn no_numbers_split_into_two_empty_sides() {
    let empty = Split {
        left: 0,
        left_size: 0,
        left_total: 0,
        right_total: 0,
    };
    assert_eq!(witness_by_program_functions(&[]), Some(empty));
}

#[test]
fn pushes_two_to_the_n_candidates_and_at_least_ten_thousand() {
    let sizes = InputSizes::new();
    let analysis = marigold_analyze_with_sizes(SOURCE, &sizes).unwrap();
    let stages = &analysis.streams[0].stages;
    let names: Vec<&str> = stages.iter().map(|s| s.stage.as_str()).collect();
    assert_eq!(
        names,
        [
            "input",
            "permutations_with_replacement(16)",
            "map(...)",
            "filter(...)",
            "keep_first_n(1, ...)"
        ]
    );
    let candidates = &stages[1].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Exact);
    let count = candidates.evaluate(&SizeBindings::new()).lo.unwrap();
    assert_eq!(count, BigUint::from(CANDIDATES));
    assert_eq!(count, BigUint::from(1u32) << NUMBER_COUNT);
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

#[test]
fn program_functions_match_the_difference_table_on_random_instances() {
    let mut runner = TestRunner::deterministic();
    let instances = proptest::collection::vec(-30i64..=30, 0..=10);
    runner
        .run(&instances, |numbers| {
            prop_assert_eq!(
                witness_by_program_functions(&numbers),
                witness_by_difference_table(&numbers)
            );
            Ok(())
        })
        .unwrap();
}
