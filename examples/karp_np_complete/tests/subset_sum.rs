use std::collections::BTreeMap;
use std::str::FromStr;

use karp_np_complete::subset_sum::{
    fewer_members, hits, numbers, run, target, weigh, Subset, SOURCE,
};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;

fn witness_by_sum_table(numbers: &[i64], target: i64) -> Option<Subset> {
    let mut best_by_sum: BTreeMap<i64, (u32, u32)> = BTreeMap::from([(0, (0, 0))]);
    for (index, &number) in numbers.iter().enumerate() {
        for (sum, (size, members)) in best_by_sum.clone() {
            let with = (size + 1, members | (1 << index));
            let best = best_by_sum.entry(sum + number).or_insert(with);
            *best = with.min(*best);
        }
    }
    best_by_sum.get(&target).map(|&(size, members)| Subset {
        members,
        size,
        total: target,
    })
}

fn witness_by_program_functions(numbers: &[i64], target: i64) -> Option<Subset> {
    (0u32..1 << numbers.len())
        .map(|mask| {
            let picks: Vec<i32> = (0..numbers.len())
                .map(|i| ((mask >> i) & 1) as i32)
                .collect();
            weigh(numbers, &picks)
        })
        .filter(|&subset| hits(subset, target))
        .max_by(fewer_members)
}

#[test]
fn returns_the_witness_that_the_sum_table_finds() {
    let witness = witness_by_sum_table(&numbers(), target());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn witness_members_sum_to_the_target() {
    let numbers = numbers();
    let found = karp_np_complete::block_on(run());
    let members: Vec<i64> = (0..numbers.len())
        .filter(|i| (found[0].members >> i) & 1 == 1)
        .map(|i| numbers[i])
        .collect();
    assert_eq!(members.iter().sum::<i64>(), target());
    assert_eq!(members.len() as u32, found[0].size);
}

#[test]
fn pushes_two_to_the_n_candidates_and_at_least_ten_thousand() {
    let sizes = InputSizes::new();
    let analysis = marigold_analyze_with_sizes(SOURCE, &sizes).unwrap();
    let stages = &analysis.streams[0].stages;
    assert_eq!(stages[1].stage, "permutations_with_replacement(16)");
    let candidates = &stages[1].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Exact);
    let count = candidates.evaluate(&SizeBindings::new()).lo.unwrap();
    assert_eq!(count, BigUint::from(1u32) << numbers().len());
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
    fn program_functions_match_the_sum_table_on_random_instances(
        numbers in proptest::collection::vec(-40i64..=40, 0..=10),
        target in -80i64..=80,
    ) {
        prop_assert_eq!(
            witness_by_program_functions(&numbers, target),
            witness_by_sum_table(&numbers, target)
        );
    }
}
