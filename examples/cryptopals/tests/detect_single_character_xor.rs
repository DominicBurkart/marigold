#![cfg(feature = "io")]

mod common;

use cryptopals::detect_single_character_xor::{run, run_in, weight, Guess, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const LINES: u32 = 40;
const WIDTH: usize = 30;
const TEXT_LINE: u32 = 23;
const KEY: u8 = 0xb7;

fn generated_lines() -> Vec<Vec<u8>> {
    let mut random = common::Lcg::new(4);
    (0..LINES)
        .map(|line| {
            let noise = random.bytes(WIDTH);
            if line == TEXT_LINE {
                common::prose(40, WIDTH)
                    .iter()
                    .map(|byte| byte ^ KEY)
                    .collect()
            } else {
                noise
            }
        })
        .collect()
}

fn csv(lines: &[Vec<u8>]) -> String {
    let mut text = String::from("line,key,hex\n");
    for (line, bytes) in lines.iter().enumerate() {
        let hex = common::hex(bytes);
        for key in 0..=255u8 {
            text.push_str(&format!("{line},{key},{hex}\n"));
        }
    }
    text
}

fn guess_in(file: &str) -> Vec<Guess> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "candidates.csv", file);
    cryptopals::block_on(run_in(dir.path()))
}

fn found(line: u32, key: u8, score: i32) -> Guess {
    Guess {
        found: true,
        line,
        key,
        score,
    }
}

fn line_and_key_by_chi_squared(lines: &[Vec<u8>]) -> (u32, u8) {
    let expected = common::byte_frequencies(&common::prose(3, 20_000));
    let mut best = (f64::INFINITY, 0, 0);
    for (line, bytes) in lines.iter().enumerate() {
        for key in 0..=255u8 {
            let text: Vec<u8> = bytes.iter().map(|byte| byte ^ key).collect();
            let distance = common::chi_squared(&text, &expected);
            if distance < best.0 {
                best = (distance, line as u32, key);
            }
        }
    }
    (best.1, best.2)
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "candidates.csv", &csv(&generated_lines()));
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    assert_eq!(csv(&generated_lines()).lines().count() - 1, 10_240);
}

#[test]
fn finds_the_line_of_text_and_its_key() {
    let lines = generated_lines();
    let guesses = cryptopals::block_on(run());
    assert_eq!(guesses.len(), 1);
    let guess = guesses[0];
    assert!(guess.found);
    assert_eq!((guess.line, guess.key), (TEXT_LINE, KEY));
    let text: Vec<u8> = lines[TEXT_LINE as usize]
        .iter()
        .map(|byte| byte ^ guess.key)
        .collect();
    assert_eq!(text, common::prose(40, WIDTH));
}

#[test]
fn a_chi_squared_search_finds_the_same_line_and_key() {
    assert_eq!(
        line_and_key_by_chi_squared(&generated_lines()),
        (TEXT_LINE, KEY)
    );
}

#[test]
fn a_candidate_scores_the_weights_of_its_decrypted_bytes() {
    let hex = common::hex(b"Tea, 4 gulls\n");
    assert_eq!(
        guess_in(&format!("line,key,hex\n6,0,{hex}\n")),
        [found(6, 0, 24)]
    );
    let shifted: Vec<u8> = b"Tea, 4 gulls\n".iter().map(|byte| byte ^ 0x91).collect();
    assert_eq!(
        guess_in(&format!(
            "line,key,hex\n2,145,{}\n",
            common::hex(&shifted).to_uppercase()
        )),
        [found(2, 145, 24)]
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
fn the_higher_score_wins_wherever_it_is_in_the_file() {
    let low = common::hex(b"..");
    let high = common::hex(b"ab");
    assert_eq!(
        guess_in(&format!("line,key,hex\n0,0,{low}\n1,0,{high}\n2,0,{low}\n")),
        [found(1, 0, 6)]
    );
    assert_eq!(
        guess_in(&format!("line,key,hex\n0,0,{high}\n1,0,{low}\n")),
        [found(0, 0, 6)]
    );
    assert_eq!(
        guess_in(&format!("line,key,hex\n0,0,{low}\n1,0,{high}\n")),
        [found(1, 0, 6)]
    );
}

#[test]
fn equal_scores_go_to_the_lower_line_then_the_lower_key() {
    let text = common::hex(b"ab");
    assert_eq!(
        guess_in(&format!(
            "line,key,hex\n5,0,{text}\n3,0,{text}\n4,0,{text}\n"
        )),
        [found(3, 0, 6)]
    );
    let either_case = common::hex(&[b'a' ^ 9, b'b' ^ 9]);
    assert_eq!(
        guess_in(&format!(
            "line,key,hex\n3,9,{either_case}\n3,0,{text}\n3,4,{}\n",
            common::hex(&[b'a' ^ 4, b'b' ^ 4])
        )),
        [found(3, 0, 6)]
    );
}

#[test]
fn a_line_written_without_its_right_key_is_not_found_under_it() {
    let lines = generated_lines();
    let file: String = csv(&lines)
        .lines()
        .filter(|row| !row.starts_with(&format!("{TEXT_LINE},{KEY},")))
        .map(|row| format!("{row}\n"))
        .collect();
    assert_eq!(file.lines().count() - 1, 10_239);
    let guesses = guess_in(&file);
    assert_eq!(guesses.len(), 1);
    assert!(guesses[0].found);
    assert_ne!((guesses[0].line, guesses[0].key), (TEXT_LINE, KEY));
}

#[test]
fn an_upper_case_line_is_found_under_the_planted_key() {
    let mut lines = generated_lines();
    lines[TEXT_LINE as usize] = b"ALL BOATS RETURN TO HARBOUR NOW"[..WIDTH]
        .iter()
        .map(|byte| byte ^ 0x4c)
        .collect();
    let guesses = guess_in(&csv(&lines));
    assert_eq!((guesses[0].line, guesses[0].key), (TEXT_LINE, 0x4c));
}

#[test]
fn a_negative_score_still_beats_no_guess() {
    assert_eq!(guess_in("line,key,hex\n8,1,0000\n"), [found(8, 1, -16)]);
}

#[test]
fn an_empty_file_reports_that_nothing_was_found() {
    assert_eq!(
        guess_in("line,key,hex\n"),
        [Guess {
            found: false,
            line: 0,
            key: 0,
            score: 0
        }]
    );
}

#[test]
#[should_panic(expected = "a line is a whole number of octets")]
fn half_an_octet_is_refused() {
    guess_in("line,key,hex\n0,0,abc\n");
}

#[test]
#[should_panic(expected = "not a hexadecimal digit")]
fn a_letter_past_f_is_refused() {
    guess_in("line,key,hex\n0,0,0g\n");
}

#[test]
fn candidate_count_is_n_and_time_is_linear() {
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
    #![proptest_config(common::seeded(24, 4))]

    #[test]
    fn finds_a_line_of_text_planted_among_random_lines(
        seed in 0u64..1_000_000,
        width in 24usize..=30,
        count in 2usize..=5,
        planted in 0usize..5,
        key in any::<u8>(),
    ) {
        let planted = planted % count;
        let mut random = common::Lcg::new(seed);
        let lines: Vec<Vec<u8>> = (0..count)
            .map(|line| {
                let noise = random.bytes(width);
                if line == planted {
                    common::prose(seed, width).iter().map(|byte| byte ^ key).collect()
                } else {
                    noise
                }
            })
            .collect();
        let guesses = guess_in(&csv(&lines));
        prop_assert_eq!(guesses.len(), 1);
        prop_assert_eq!((guesses[0].line, guesses[0].key), (planted as u32, key));
        prop_assert_eq!(line_and_key_by_chi_squared(&lines), (planted as u32, key));
    }
}
