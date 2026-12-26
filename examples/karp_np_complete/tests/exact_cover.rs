use std::str::FromStr;

use karp_np_complete::exact_cover::{
    covers_exactly, fewer_sets, gather, run, sets, universe, Family, SOURCE,
};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;

fn union_of(sets: &[u64]) -> u64 {
    let mut all = 0;
    for set in sets {
        all |= set;
    }
    all
}

fn extend_covers(sets: &[u64], all: u64, partial: Family, found: &mut Vec<Family>) {
    if partial.covered == all {
        found.push(partial);
        return;
    }
    let lowest_uncovered = (all & !partial.covered).trailing_zeros();
    for (index, &set) in sets.iter().enumerate() {
        if (set >> lowest_uncovered) & 1 == 1 && set & partial.covered == 0 {
            let extended = Family {
                chosen: partial.chosen | (1 << index),
                size: partial.size + 1,
                covered: partial.covered | set,
                overlaps: false,
            };
            extend_covers(sets, all, extended, found);
        }
    }
}

fn witness_by_backtracking(sets: &[u64]) -> Option<Family> {
    let none = Family {
        chosen: 0,
        size: 0,
        covered: 0,
        overlaps: false,
    };
    let mut found = Vec::new();
    extend_covers(sets, union_of(sets), none, &mut found);
    found
        .into_iter()
        .min_by_key(|family| (family.size, family.chosen))
}

fn witness_by_program_functions(sets: &[u64]) -> Option<Family> {
    (0u32..1 << sets.len())
        .map(|mask| {
            let picks: Vec<i32> = (0..sets.len()).map(|i| ((mask >> i) & 1) as i32).collect();
            gather(sets, &picks)
        })
        .filter(|&family| covers_exactly(family, universe(sets)))
        .max_by(fewer_sets)
}

fn any_family() -> impl Strategy<Value = Vec<u64>> {
    proptest::collection::vec(0u64..256, 0..=10)
}

fn family_with_a_planted_cover() -> impl Strategy<Value = Vec<u64>> {
    (
        proptest::collection::vec(0usize..4, 1..=8),
        proptest::collection::vec(0u64..256, 0..=6),
    )
        .prop_map(|(block_of_element, others)| {
            let blocks: Vec<u64> = (0..4)
                .map(|block| {
                    block_of_element
                        .iter()
                        .enumerate()
                        .filter(|(_, &b)| b == block)
                        .fold(0, |set, (element, _)| set | (1 << element))
                })
                .filter(|&set| set != 0)
                .collect();
            let all = union_of(&blocks);
            let others = others.into_iter().map(|set| set & all);
            blocks.iter().copied().chain(others).collect::<Vec<u64>>()
        })
        .prop_shuffle()
}

#[test]
fn returns_the_witness_that_backtracking_finds() {
    let witness = witness_by_backtracking(&sets());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn witness_sets_are_pairwise_disjoint_and_cover_the_universe() {
    let sets = sets();
    let found = karp_np_complete::block_on(run());
    let chosen: Vec<u64> = (0..sets.len())
        .filter(|i| (found[0].chosen >> i) & 1 == 1)
        .map(|i| sets[i])
        .collect();
    for (i, a) in chosen.iter().enumerate() {
        for b in &chosen[i + 1..] {
            assert_eq!(a & b, 0);
        }
    }
    assert_eq!(union_of(&chosen), union_of(&sets));
    assert_eq!(chosen.len() as u32, found[0].size);
    assert!(chosen.len() > 1);
}

#[test]
fn program_functions_find_no_witness_where_none_exists() {
    let sets = [0b011, 0b110, 0b101];
    assert_eq!(witness_by_backtracking(&sets), None);
    assert_eq!(witness_by_program_functions(&sets), None);
}

#[test]
fn an_early_overlap_is_still_recorded_after_later_disjoint_sets() {
    let family = gather(&[0b0011, 0b0110, 0b1000], &[1, 1, 1]);
    assert!(family.overlaps);
}

#[test]
fn pushes_two_to_the_n_candidates_and_at_least_ten_thousand() {
    let sizes = InputSizes::new();
    let analysis = marigold_analyze_with_sizes(SOURCE, &sizes).unwrap();
    let stages = &analysis.streams[0].stages;
    assert_eq!(stages[1].stage, "permutations_with_replacement(14)");
    let candidates = &stages[1].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Exact);
    let count = candidates.evaluate(&SizeBindings::new()).lo.unwrap();
    assert_eq!(count, BigUint::from(1u32) << sets().len());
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
    assert_eq!(stream.cardinality.to_string(), "min(≤2^14, 1)");
    assert!(stream.collects_input);
}

proptest! {
    #[test]
    fn program_functions_match_backtracking_on_random_families(
        sets in prop_oneof![any_family(), family_with_a_planted_cover()],
    ) {
        prop_assert_eq!(
            witness_by_program_functions(&sets),
            witness_by_backtracking(&sets)
        );
    }
}
