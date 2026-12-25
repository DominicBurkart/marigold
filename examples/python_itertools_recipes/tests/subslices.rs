mod common;

use std::sync::OnceLock;

use common::{analyze, cases};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::subslices::{run, Subslice, SOURCE};

const LENGTH: u32 = 150;

fn subslices_by_nested_loops(length: u32) -> Vec<Subslice> {
    let mut found = Vec::new();
    for start in 0..length {
        for stop in start + 1..=length {
            found.push(Subslice { start, stop });
        }
    }
    found
}

fn slices_from_the_stream<T: Clone>(sequence: &[T]) -> Vec<Vec<T>> {
    static EMITTED: OnceLock<Vec<Subslice>> = OnceLock::new();
    EMITTED
        .get_or_init(|| block_on(run()))
        .iter()
        .filter(|bounds| bounds.stop as usize <= sequence.len())
        .map(|bounds| sequence[bounds.start as usize..bounds.stop as usize].to_vec())
        .collect()
}

#[test]
fn emits_every_subslice_of_a_sequence_of_150() {
    let expected = subslices_by_nested_loops(LENGTH);
    assert_eq!(expected.len(), 11_325);
    assert_eq!(block_on(run()), expected);
}

#[test]
fn example_quoted_from_the_python_documentation() {
    let letters: Vec<char> = "ABCD".chars().collect();
    let found: Vec<String> = slices_from_the_stream(&letters)
        .iter()
        .map(|slice| slice.iter().collect())
        .collect();
    assert_eq!(
        found,
        ["A", "AB", "ABC", "ABCD", "B", "BC", "BCD", "C", "CD", "D"]
    );
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    assert!(block_on(run()).len() >= 10_000);
}

#[test]
fn candidate_count_is_exact_but_classes_are_constant_gap_issue_415() {
    let report = analyze(SOURCE, 0);
    assert_eq!(
        report.stages,
        ["input: 151", "combinations(2): 11325", "map(...): 11325"]
    );
    assert_eq!(common::choose(u64::from(LENGTH) + 1, 2), 11_325);
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(2)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(256))]

    #[test]
    fn emitted_bounds_cut_the_windows_of_every_length(
        sequence in proptest::collection::vec(0u8..=3, 0..=12),
    ) {
        let mut expected: Vec<Vec<u8>> = (1..=sequence.len())
            .flat_map(|length| sequence.windows(length).map(<[u8]>::to_vec))
            .collect();
        let mut found = slices_from_the_stream(&sequence);
        expected.sort();
        found.sort();
        prop_assert_eq!(found, expected);
    }
}
