mod common;

use benchmarks_game::block_on;
use benchmarks_game::fannkuch_redux::{
    add, count_flips, empty, flips_at, permutation_at, run, Flips, Tally, SOURCE,
};
use proptest::prelude::*;

const PANCAKES: usize = 8;
const ORDERINGS: i32 = 40_320;
const ORDERINGS_OF_SEVEN: i32 = 5_040;
const PUBLISHED_CHECKSUM_FOR_SEVEN: i64 = 228;
const PUBLISHED_MAX_FLIPS_FOR_SEVEN: i32 = 16;
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/fannkuchredux-output.txt";

struct Rotations {
    stack: Vec<u8>,
    done: Vec<usize>,
    finished: bool,
}

impl Rotations {
    fn new(pancakes: usize) -> Rotations {
        Rotations {
            stack: (1..=pancakes as u8).collect(),
            done: vec![0; pancakes],
            finished: false,
        }
    }
}

impl Iterator for Rotations {
    type Item = Vec<u8>;

    fn next(&mut self) -> Option<Vec<u8>> {
        if self.finished {
            return None;
        }
        let current = self.stack.clone();
        let mut level = 1;
        loop {
            if level == self.stack.len() {
                self.finished = true;
                break;
            }
            self.stack[..=level].rotate_left(1);
            self.done[level] += 1;
            if self.done[level] <= level {
                break;
            }
            self.done[level] = 0;
            level += 1;
        }
        Some(current)
    }
}

fn flips_by_search_for_one(stack: &[u8]) -> i32 {
    let mut stack = stack.to_vec();
    let mut flips = 0;
    while let Some(top) = stack.first().copied().filter(|&top| top != 1) {
        let (flipped, rest) = stack.split_at(top as usize);
        stack = flipped.iter().rev().chain(rest).copied().collect();
        flips += 1;
    }
    flips
}

fn tally_by_rotations(pancakes: usize) -> (i64, i32) {
    let mut checksum = 0;
    let mut max_flips = 0;
    let mut sign = 1;
    for stack in Rotations::new(pancakes) {
        let flips = flips_by_search_for_one(&stack);
        checksum += sign * i64::from(flips);
        sign = -sign;
        max_flips = max_flips.max(flips);
    }
    (checksum, max_flips)
}

fn padded(stack: &[u8]) -> [u8; PANCAKES] {
    std::array::from_fn(|i| stack.get(i).copied().unwrap_or(i as u8 + 1))
}

#[test]
fn run_returns_the_tally_that_generating_by_rotations_gives() {
    let (checksum, max_flips) = tally_by_rotations(PANCAKES);
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_eq!(
        (found[0].checksum, found[0].max_flips),
        (checksum, max_flips)
    );
}

#[test]
fn first_orderings_of_eight_give_the_published_result_for_seven() {
    let tally = (0..ORDERINGS_OF_SEVEN).map(flips_at).fold(empty(), add);
    assert_eq!(
        (tally.checksum, tally.max_flips),
        (PUBLISHED_CHECKSUM_FOR_SEVEN, PUBLISHED_MAX_FLIPS_FOR_SEVEN),
        "{PUBLISHED_OUTPUT_URL}"
    );
    assert_eq!(
        tally_by_rotations(7),
        (PUBLISHED_CHECKSUM_FOR_SEVEN, PUBLISHED_MAX_FLIPS_FOR_SEVEN),
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn index_decodes_to_the_ordering_that_rotations_reach_at_that_index() {
    let mut count = 0;
    for (index, stack) in Rotations::new(PANCAKES).enumerate() {
        assert_eq!(
            permutation_at(index as i32).to_vec(),
            stack,
            "index {index}"
        );
        count += 1;
    }
    assert_eq!(count, ORDERINGS);
}

#[test]
fn first_indices_decode_as_worked_by_hand() {
    assert_eq!(permutation_at(0), [1, 2, 3, 4, 5, 6, 7, 8]);
    assert_eq!(permutation_at(1), [2, 1, 3, 4, 5, 6, 7, 8]);
    assert_eq!(permutation_at(2), [2, 3, 1, 4, 5, 6, 7, 8]);
    assert_eq!(permutation_at(3), [3, 2, 1, 4, 5, 6, 7, 8]);
    assert_eq!(permutation_at(6), [2, 3, 4, 1, 5, 6, 7, 8]);
    assert_eq!(permutation_at(5_040), [2, 3, 4, 5, 6, 7, 8, 1]);
    assert_eq!(permutation_at(40_319), [8, 4, 2, 6, 1, 3, 5, 7]);
}

#[test]
fn flips_of_stacks_worked_by_hand() {
    assert_eq!(count_flips([1, 2, 3, 4, 5, 6, 7, 8]), 0);
    assert_eq!(count_flips([2, 1, 3, 4, 5, 6, 7, 8]), 1);
    assert_eq!(count_flips([3, 1, 2, 4, 5, 6, 7, 8]), 2);
    assert_eq!(count_flips([8, 2, 3, 4, 5, 6, 7, 1]), 1);
    assert_eq!(count_flips([3, 4, 5, 1, 2, 6, 7, 8]), 3);
}

#[test]
fn even_indices_add_to_the_checksum_and_odd_indices_subtract() {
    let start = Tally {
        checksum: 10,
        max_flips: 4,
    };
    let even = add(start, Flips { index: 6, count: 3 });
    assert_eq!((even.checksum, even.max_flips), (13, 4));
    let odd = add(start, Flips { index: 7, count: 9 });
    assert_eq!((odd.checksum, odd.max_flips), (1, 9));
    let zero = empty();
    assert_eq!((zero.checksum, zero.max_flips), (0, 0));
}

#[test]
fn flips_at_keeps_its_index() {
    let flips = flips_at(1);
    assert_eq!((flips.index, flips.count), (1, 1));
    let flips = flips_at(3);
    assert_eq!((flips.index, flips.count), (3, 1));
}

#[test]
fn ordering_count_is_exact_but_classes_are_constant_and_flips_are_not_counted_gap_issues_415_416() {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(
        report.stages,
        ["input: 40320", "map(...): 40320", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(2)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(256, 503))]

    #[test]
    fn flips_match_the_search_on_random_stacks(
        stack in Just((1..=PANCAKES as u8).collect::<Vec<u8>>()).prop_shuffle(),
    ) {
        prop_assert_eq!(count_flips(padded(&stack)), flips_by_search_for_one(&stack));
    }

    #[test]
    fn a_random_index_decodes_to_an_ordering_of_all_eight(index in 0..ORDERINGS) {
        let mut sorted = permutation_at(index);
        sorted.sort_unstable();
        prop_assert_eq!(sorted, [1, 2, 3, 4, 5, 6, 7, 8]);
    }
}
