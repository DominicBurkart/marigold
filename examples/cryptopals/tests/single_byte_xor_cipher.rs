#![cfg(feature = "io")]

mod common;

use cryptopals::single_byte_xor_cipher::{run, run_in, weight, Guess, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const SENTENCE: &[u8] = b"A grey heron stood on the breakwater and watched the late ferry come in.";
const KEY: u8 = 0x5d;

fn under(key: u8, bytes: &[u8]) -> Vec<u8> {
    bytes.iter().map(|byte| byte ^ key).collect()
}

fn csv(ciphertext: &[u8]) -> String {
    let hex = common::hex(ciphertext);
    let mut text = String::from("key,hex\n");
    for key in 0..=255u8 {
        text.push_str(&format!("{key},{hex}\n"));
    }
    text
}

fn guess_in(file: &str) -> Vec<Guess> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "candidates.csv", file);
    cryptopals::block_on(run_in(dir.path()))
}

fn key_found(ciphertext: &[u8]) -> u8 {
    let guesses = guess_in(&csv(ciphertext));
    assert_eq!(guesses.len(), 1);
    assert!(guesses[0].found);
    guesses[0].key
}

fn found(key: u8, score: i32) -> Guess {
    Guess {
        found: true,
        key,
        score,
    }
}

fn key_by_chi_squared(ciphertext: &[u8], sample: &[u8]) -> u8 {
    let expected = common::byte_frequencies(sample);
    let distance = |key: u8| common::chi_squared(&under(key, ciphertext), &expected);
    (0..=255u8)
        .min_by(|&a, &b| distance(a).total_cmp(&distance(b)))
        .unwrap()
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    assert_eq!(SENTENCE.len(), 72);
    common::assert_instance_is_generated(
        INSTANCE_DIR,
        "candidates.csv",
        &csv(&under(KEY, SENTENCE)),
    );
}

#[test]
fn recovers_the_key_and_the_sentence_of_the_instance() {
    let guesses = cryptopals::block_on(run());
    assert_eq!(guesses, [found(KEY, 214)]);
    assert_eq!(under(guesses[0].key, &under(KEY, SENTENCE)), SENTENCE);
}

#[test]
fn a_chi_squared_search_finds_the_same_key() {
    let sample = common::prose(3, 20_000);
    assert_eq!(key_by_chi_squared(&under(KEY, SENTENCE), &sample), KEY);
}

#[test]
fn recovers_twenty_four_seeded_texts_in_lower_and_upper_case() {
    let lower_sample = common::prose(3, 20_000);
    let upper_sample = lower_sample.to_ascii_uppercase();
    let mut random = common::Lcg::new(33);
    for seed in 0..12u64 {
        let length = 40 + random.below(81) as usize;
        let lower = common::prose(900 + seed, length);
        let upper = lower.to_ascii_uppercase();
        assert_ne!(lower, upper);
        for (text, sample) in [(lower, &lower_sample), (upper, &upper_sample)] {
            let key = if seed == 0 { 0 } else { random.byte() };
            let ciphertext = under(key, &text);
            let recovered = key_found(&ciphertext);
            assert_eq!(recovered, key, "seed {seed}");
            assert_eq!(under(recovered, &ciphertext), text, "seed {seed}");
            assert_eq!(key_by_chi_squared(&ciphertext, sample), key, "seed {seed}");
        }
    }
}

#[test]
fn text_of_letters_only_cannot_tell_a_key_from_its_case_swap() {
    let letters = b"MixedCaseLettersWithNoGapsJoinQuicklyAndZigzagBeyondFurtherHelpVex";
    assert_eq!(key_found(&under(0x71, letters)), 0x51);
    assert_eq!(key_found(&under(0x51, letters)), 0x51);
    let spaced = b"Mixed case letters with gaps join quickly and zigzag beyond further help";
    assert_eq!(key_found(&under(0x71, spaced)), 0x71);
    assert_eq!(key_found(&under(0x51, spaced)), 0x51);
}

#[test]
fn a_candidate_scores_the_weights_of_its_decrypted_bytes() {
    let hex = common::hex(b"Tea, 4 gulls\n");
    assert_eq!(guess_in(&format!("key,hex\n0,{hex}\n")), [found(0, 24)]);
    let shifted = common::hex(&under(0x91, b"Tea, 4 gulls\n")).to_uppercase();
    assert_eq!(
        guess_in(&format!("key,hex\n145,{shifted}\n")),
        [found(145, 24)]
    );
}

#[test]
fn weights_favour_letters_and_spaces_and_punish_control_bytes() {
    let weights = |bytes: &[u8]| bytes.iter().map(|&byte| weight(byte)).collect::<Vec<i32>>();
    assert_eq!(weights(b"azAZ "), [3, 3, 3, 3, 3]);
    assert_eq!(weights(b"09.,'"), [1, 1, 1, 1, 1]);
    assert_eq!(weights(b"!`{~@[/:-"), [0, 0, 0, 0, 0, 0, 0, 0, 0]);
    assert_eq!(weights(&[0, 9, 10, 31, 127, 128, 255]), [-8; 7]);
}

#[test]
fn the_higher_score_wins_wherever_it_is_and_the_lower_key_breaks_a_tie() {
    let low = common::hex(b"..");
    let high = common::hex(b"ab");
    assert_eq!(
        guess_in(&format!("key,hex\n9,{low}\n7,{high}\n8,{low}\n")),
        [found(7, 6)]
    );
    assert_eq!(
        guess_in(&format!("key,hex\n7,{high}\n9,{low}\n")),
        [found(7, 6)]
    );
    let same = common::hex(&under(5, b"ab"));
    let also = common::hex(&under(3, b"ab"));
    assert_eq!(
        guess_in(&format!("key,hex\n5,{same}\n3,{also}\n")),
        [found(3, 6)]
    );
    assert_eq!(
        guess_in(&format!("key,hex\n3,{also}\n5,{same}\n")),
        [found(3, 6)]
    );
}

#[test]
fn a_negative_score_still_beats_no_guess() {
    assert_eq!(guess_in("key,hex\n8,0808\n"), [found(8, -16)]);
}

#[test]
fn a_file_without_the_right_key_returns_the_best_of_the_keys_it_has() {
    let ciphertext = under(KEY, SENTENCE);
    let hex = common::hex(&ciphertext);
    let file: String = (0..=255u8)
        .filter(|&key| key != KEY)
        .map(|key| format!("{key},{hex}\n"))
        .collect();
    let guesses = guess_in(&format!("key,hex\n{file}"));
    assert_eq!(guesses.len(), 1);
    assert!(guesses[0].found);
    assert_ne!(guesses[0].key, KEY);
    assert!(guesses[0].score < 214);
    assert_ne!(under(guesses[0].key, &ciphertext), SENTENCE);
}

#[test]
fn an_empty_file_reports_that_nothing_was_found() {
    assert_eq!(
        guess_in("key,hex\n"),
        [Guess {
            found: false,
            key: 0,
            score: 0
        }]
    );
}

#[test]
#[should_panic(expected = "a ciphertext is a whole number of octets")]
fn half_an_octet_is_refused() {
    guess_in("key,hex\n0,abc\n");
}

#[test]
#[should_panic(expected = "not a hexadecimal digit")]
fn a_letter_past_f_is_refused() {
    guess_in("key,hex\n0,0g\n");
}

#[test]
fn the_key_space_is_256_items_below_the_ten_thousand_of_the_bench_rule() {
    assert_eq!(cryptopals::block_on(run()).len(), 1);
    assert_eq!(csv(&under(KEY, SENTENCE)).lines().count() - 1, 256);
}

#[test]
fn candidate_count_is_n_and_the_bytes_scored_per_key_are_not_counted_gap_issue_416() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "map(...): $n to $n",
            "fold(...): 1 to 1"
        ]
    );
    assert_eq!(report.cardinality, "1");
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(24, 3))]

    #[test]
    fn recovers_random_keys_as_chi_squared_does(
        seed in 0u64..1_000_000,
        length in 40usize..=120,
        key in any::<u8>(),
    ) {
        let ciphertext = under(key, &common::prose(seed, length));
        prop_assert_eq!(key_found(&ciphertext), key);
        prop_assert_eq!(key_by_chi_squared(&ciphertext, &common::prose(3, 20_000)), key);
    }
}
