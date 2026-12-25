mod common;

use benchmarks_game::block_on;
use benchmarks_game::fasta::{
    ambiguity_code_probabilities, ambiguity_codes, base_at, first_seed, human_codes,
    human_probabilities, modulus, n, one_step, repeated, run, seed_after, select, then, Affine,
    Base, SOURCE,
};
use proptest::prelude::*;

const N: usize = 1000;
const MODULUS: u64 = 139_968;
const MULTIPLIER: u64 = 3877;
const INCREMENT: u64 = 29_573;
const FIRST_SEED: u64 = 42;
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/fasta-output.txt";
const PUBLISHED_OUTPUT_BYTES: usize = 10_245;
const PUBLISHED_OUTPUT_SHA256: &str =
    "62d1e8d0df7938d2aefda9a37887e0389231ea72c099c29a51afb6edca1bdc73";

fn sequences_of(bases: &[Base]) -> [Vec<u8>; 3] {
    let mut sequences = [Vec::new(), Vec::new(), Vec::new()];
    for base in bases {
        let sequence = &mut sequences[base.sequence as usize - 1];
        assert_eq!(base.position as usize, sequence.len());
        sequence.push(base.code);
    }
    sequences
}

fn seed_by_stepping(steps: i32) -> u64 {
    (0..steps).fold(FIRST_SEED, |seed, _| {
        (seed * MULTIPLIER + INCREMENT) % MODULUS
    })
}

#[test]
fn constants_are_the_documented_ones() {
    assert_eq!(n() as usize, N);
    assert_eq!(modulus(), MODULUS);
    assert_eq!(first_seed(), FIRST_SEED);
    assert_eq!(
        (one_step().scale, one_step().shift),
        (MULTIPLIER, INCREMENT)
    );
    assert_eq!(&repeated(), common::REPEATED);
    let ambiguity: Vec<(u8, f64)> = ambiguity_codes()
        .into_iter()
        .zip(ambiguity_code_probabilities())
        .collect();
    assert_eq!(ambiguity, common::AMBIGUITY_CODES);
    let human: Vec<(u8, f64)> = human_codes()
        .into_iter()
        .zip(human_probabilities())
        .collect();
    assert_eq!(human, common::HUMAN_FREQUENCIES);
}

#[test]
fn run_formatted_as_fasta_has_the_digest_of_the_published_file() {
    let bases = block_on(run());
    assert_eq!(bases.len(), 10 * N);
    let text = common::fasta_text(&sequences_of(&bases));
    assert_eq!(text.len(), PUBLISHED_OUTPUT_BYTES, "{PUBLISHED_OUTPUT_URL}");
    assert_eq!(
        common::sha256_hex(text.as_bytes()),
        PUBLISHED_OUTPUT_SHA256,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn run_matches_a_generator_stepped_once_per_base() {
    let sequences = sequences_of(&block_on(run()));
    assert_eq!(sequences, common::stepwise_sequences(N));
    assert_eq!(
        [sequences[0].len(), sequences[1].len(), sequences[2].len()],
        [2 * N, 3 * N, 5 * N]
    );
}

#[test]
fn jumping_ahead_gives_the_seed_that_stepping_gives() {
    assert_eq!(seed_after(0), FIRST_SEED);
    assert_eq!(seed_after(1), (42 * 3877 + 29_573) % 139_968);
    assert_eq!(seed_after(1), 52_439);
    let mut seed = FIRST_SEED;
    for steps in 0..=20_000 {
        assert_eq!(seed_after(steps), seed, "after {steps} steps");
        seed = (seed * MULTIPLIER + INCREMENT) % MODULUS;
    }
}

#[test]
fn composing_two_steps_applies_the_first_then_the_second() {
    let double = Affine { scale: 2, shift: 0 };
    let add_five = Affine { scale: 1, shift: 5 };
    let doubled_then_added = then(double, add_five);
    assert_eq!((doubled_then_added.scale, doubled_then_added.shift), (2, 5));
    let added_then_doubled = then(add_five, double);
    assert_eq!(
        (added_then_doubled.scale, added_then_doubled.shift),
        (2, 10)
    );
    let wrapped = then(
        Affine {
            scale: 139_967,
            shift: 139_967,
        },
        Affine {
            scale: 139_967,
            shift: 3,
        },
    );
    assert_eq!((wrapped.scale, wrapped.shift), (1, 4));
}

#[test]
fn selection_walks_the_cumulative_probabilities() {
    let codes = *b"xyz";
    let probabilities = [0.25, 0.5, 0.25];
    let seed_at = |fraction: f64| (fraction * MODULUS as f64) as u64;
    assert_eq!(select(0, &codes, &probabilities), b'x');
    assert_eq!(select(seed_at(0.25) - 1, &codes, &probabilities), b'x');
    assert_eq!(select(seed_at(0.25), &codes, &probabilities), b'y');
    assert_eq!(select(seed_at(0.75) - 1, &codes, &probabilities), b'y');
    assert_eq!(select(seed_at(0.75), &codes, &probabilities), b'z');
    assert_eq!(select(MODULUS - 1, &codes, &probabilities), b'z');
    assert_eq!(select(MODULUS - 1, b"pq", &[0.5, 0.25]), b'q');
}

#[test]
fn sequences_start_and_end_where_the_sizes_say() {
    let at = |index: i32| {
        let base = base_at(index);
        (base.sequence, base.position)
    };
    assert_eq!(at(0), (1, 0));
    assert_eq!(at(1_999), (1, 1_999));
    assert_eq!(at(2_000), (2, 0));
    assert_eq!(at(4_999), (2, 2_999));
    assert_eq!(at(5_000), (3, 0));
    assert_eq!(at(9_999), (3, 4_999));
    assert_eq!(base_at(0).code, b'G');
    assert_eq!(base_at(286).code, b'A');
    assert_eq!(base_at(287).code, b'G');
    assert_eq!(base_at(289).code, b'C');
}

#[test]
fn third_sequence_continues_the_generator_of_the_second() {
    let stepped = common::stepwise_sequences(N);
    assert_eq!(base_at(2_000).code, stepped[1][0]);
    assert_eq!(base_at(5_000).code, stepped[2][0]);
    let seed = seed_by_stepping(3_001);
    assert_eq!(
        base_at(5_000).code,
        select(seed, &human_codes(), &human_probabilities())
    );
}

fn ambiguity_table_with(index: usize, change: f64) -> [Vec<u8>; 3] {
    let mut table = common::AMBIGUITY_CODES;
    table[index].1 += change;
    common::stepwise_sequences_from(N, &table, &common::HUMAN_FREQUENCIES)
}

fn human_table_with(index: usize, change: f64) -> [Vec<u8>; 3] {
    let mut table = common::HUMAN_FREQUENCIES;
    table[index].1 += change;
    common::stepwise_sequences_from(N, &common::AMBIGUITY_CODES, &table)
}

#[test]
fn published_digest_fixes_the_ambiguity_table_to_its_last_digit() {
    let published = common::stepwise_sequences(N);
    assert_eq!(
        common::sha256_hex(common::fasta_text(&published).as_bytes()),
        PUBLISHED_OUTPUT_SHA256,
        "{PUBLISHED_OUTPUT_URL}"
    );
    for index in 0..14 {
        for change in [-0.01, 0.01] {
            assert!(
                ambiguity_table_with(index, change) != published,
                "entry {index} changed by {change}"
            );
        }
    }
    assert_eq!(ambiguity_table_with(14, 0.01), published);
    assert_eq!(ambiguity_table_with(14, -0.01), published);
}

#[test]
fn published_digest_fixes_three_digits_of_the_human_table_and_not_its_last_seven() {
    let published = common::stepwise_sequences(N);
    for index in 0..3 {
        for sign in [-1.0, 1.0] {
            assert!(
                human_table_with(index, sign * 1e-3) != published,
                "entry {index} changed by {sign}e-3"
            );
            for place in 6..=13 {
                assert_eq!(
                    human_table_with(index, sign * 0.1_f64.powi(place)),
                    published,
                    "entry {index} changed by {sign}e-{place}"
                );
            }
        }
    }
    assert_eq!(human_table_with(3, 0.1), published);
    assert_eq!(human_table_with(3, -0.1), published);
}

#[test]
fn base_count_is_exact_but_classes_are_constant_and_the_jump_and_table_search_are_not_counted_gap_issues_415_416(
) {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(report.stages, ["input: 10000", "map(...): 10000"]);
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(1)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(1)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(256, 503))]

    #[test]
    fn jump_matches_stepping_at_random_distances(steps in 0i32..200_000) {
        prop_assert_eq!(seed_after(steps), seed_by_stepping(steps));
    }
}
