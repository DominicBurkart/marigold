use std::str::FromStr;

use karp_np_complete::hitting_set::{
    choose, fewer_elements, hits_each_once, run, sets, Hitter, SOURCE,
};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;

fn ground_size(sets: &[u32]) -> u32 {
    let union = sets.iter().fold(0, |all, set| all | set);
    u32::BITS - union.leading_zeros()
}

fn extend_hitters(sets: &[u32], chosen: u32, excluded: u32, found: &mut Vec<Hitter>) {
    let Some(&unhit) = sets.iter().find(|&&set| set & chosen == 0) else {
        found.push(Hitter {
            elements: chosen,
            size: chosen.count_ones(),
        });
        return;
    };
    for element in 0..u32::BITS {
        let bit = 1 << element;
        if unhit & bit != 0 && excluded & bit == 0 {
            let now_excluded = sets
                .iter()
                .filter(|&&set| set & bit != 0)
                .fold(excluded, |all, set| all | set);
            extend_hitters(sets, chosen | bit, now_excluded, found);
        }
    }
}

fn witness_by_backtracking(sets: &[u32]) -> Option<Hitter> {
    let mut found = Vec::new();
    extend_hitters(sets, 0, 0, &mut found);
    found
        .into_iter()
        .min_by_key(|hitter| (hitter.size, hitter.elements))
}

fn witness_by_program_functions(ground: u32, sets: &[u32]) -> Option<Hitter> {
    (0u32..1 << ground)
        .map(|mask| {
            let picks: Vec<i32> = (0..ground).map(|i| ((mask >> i) & 1) as i32).collect();
            choose(&picks)
        })
        .filter(|&hitter| hits_each_once(hitter, sets))
        .max_by(fewer_elements)
}

fn any_family() -> impl Strategy<Value = (u32, Vec<u32>)> {
    (0u32..=10).prop_flat_map(|ground| {
        (
            Just(ground),
            proptest::collection::vec(0u32..1 << ground, 0..=8),
        )
    })
}

fn family_with_a_planted_hitter() -> impl Strategy<Value = (u32, Vec<u32>)> {
    (
        1u32..1024,
        proptest::collection::vec((any::<prop::sample::Index>(), 0u32..1024), 0..=8),
    )
        .prop_map(|(planted, draws)| {
            let members: Vec<u32> = (0..10).filter(|e| (planted >> e) & 1 == 1).collect();
            let sets = draws
                .into_iter()
                .map(|(member, others)| {
                    (1 << members[member.index(members.len())]) | (others & !planted)
                })
                .collect();
            (10, sets)
        })
}

#[test]
fn returns_the_witness_that_backtracking_finds() {
    let witness = witness_by_backtracking(&sets());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn witness_meets_every_set_in_exactly_one_element() {
    let found = karp_np_complete::block_on(run());
    let elements: Vec<u32> = (0..u32::BITS)
        .filter(|e| (found[0].elements >> e) & 1 == 1)
        .collect();
    for set in sets() {
        let shared = elements.iter().filter(|&&e| (set >> e) & 1 == 1).count();
        assert_eq!(shared, 1);
    }
    assert_eq!(elements.len() as u32, found[0].size);
    assert!(elements.len() > 1);
}

#[test]
fn program_functions_find_no_witness_where_none_exists() {
    let sets = [0b011, 0b110, 0b101];
    assert_eq!(witness_by_backtracking(&sets), None);
    assert_eq!(witness_by_program_functions(3, &sets), None);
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
    assert_eq!(count, BigUint::from(1u32) << ground_size(&sets()));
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
        (ground, sets) in prop_oneof![any_family(), family_with_a_planted_hitter()],
    ) {
        prop_assert_eq!(
            witness_by_program_functions(ground, &sets),
            witness_by_backtracking(&sets)
        );
    }
}
