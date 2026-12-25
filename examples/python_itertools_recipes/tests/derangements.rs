mod common;

use common::{analyze, cases};
use proptest::prelude::*;
use python_itertools_recipes::block_on;
use python_itertools_recipes::derangements::{if_deranged, is_derangement, run, SOURCE};

const ITEMS: usize = 8;

fn place(arrangement: &mut Vec<i32>, items: usize, found: &mut Vec<Vec<i32>>) {
    if arrangement.len() == items {
        found.push(arrangement.clone());
        return;
    }
    for item in 0..items as i32 {
        if item != arrangement.len() as i32 && !arrangement.contains(&item) {
            arrangement.push(item);
            place(arrangement, items, found);
            arrangement.pop();
        }
    }
}

fn derangements_by_backtracking(items: usize) -> Vec<Vec<i32>> {
    let mut found = Vec::new();
    place(&mut Vec::new(), items, &mut found);
    found
}

fn count_by_recurrence(items: usize) -> usize {
    let mut counts = vec![1usize, 0];
    for n in 2..=items {
        counts.push((n - 1) * (counts[n - 1] + counts[n - 2]));
    }
    counts[items]
}

fn extend(arrangement: &mut Vec<i32>, items: usize, found: &mut Vec<Vec<i32>>) {
    if arrangement.len() == items {
        found.push(arrangement.clone());
        return;
    }
    for item in 0..items as i32 {
        if !arrangement.contains(&item) {
            arrangement.push(item);
            extend(arrangement, items, found);
            arrangement.pop();
        }
    }
}

fn arrangements(items: usize) -> Vec<Vec<i32>> {
    let mut found = Vec::new();
    extend(&mut Vec::new(), items, &mut found);
    found
}

#[test]
fn emits_the_derangements_of_eight_items() {
    let expected = derangements_by_backtracking(ITEMS);
    assert_eq!(expected.len(), 14_833);
    assert_eq!(expected.len(), count_by_recurrence(ITEMS));
    let found: Vec<Vec<i32>> = block_on(run()).iter().map(|a| a.to_vec()).collect();
    assert_eq!(found, expected);
}

#[test]
fn example_quoted_from_the_python_documentation() {
    let found: Vec<String> = arrangements(4)
        .iter()
        .filter(|arrangement| is_derangement(arrangement))
        .map(|arrangement| {
            arrangement
                .iter()
                .map(|item| char::from(b'A' + *item as u8))
                .collect()
        })
        .collect();
    assert_eq!(
        found,
        ["BADC", "BCDA", "BDAC", "CADB", "CDAB", "CDBA", "DABC", "DCAB", "DCBA"]
    );
}

#[test]
fn program_function_counts_match_the_recurrence_up_to_seven_items() {
    for items in 0..=7 {
        let kept: Vec<Vec<i32>> = arrangements(items)
            .into_iter()
            .filter(|arrangement| is_derangement(arrangement))
            .collect();
        assert_eq!(kept.len(), count_by_recurrence(items));
        assert_eq!(kept, derangements_by_backtracking(items));
    }
}

#[test]
fn factorial_candidate_count_is_exact_but_classes_are_constant_gap_issues_415_and_435() {
    let report = analyze(SOURCE, 0);
    assert_eq!(
        report.stages,
        [
            "input: 8",
            "permutations(8): 40320",
            "filter_map(...): 0 to 40320"
        ]
    );
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(2)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(256))]

    #[test]
    fn keeps_an_arrangement_only_when_no_item_is_in_its_place(
        arrangement in proptest::array::uniform8(0i32..8),
    ) {
        let fixed_points = (0..ITEMS).filter(|&i| arrangement[i] == i as i32).count();
        let expected = (fixed_points == 0).then_some(arrangement);
        prop_assert_eq!(if_deranged(arrangement), expected);
    }
}
