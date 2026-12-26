#![cfg(feature = "io")]

mod common;

use benchmarks_game::block_on;
use benchmarks_game::regex_redux::{
    after_match, differs_at, eight_mer, none, pattern_matched, reverse_complement, roll, run,
    run_in, three_bits, Base, Matches, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;
use regex::Regex;

const INSTANCE_N: usize = 1500;
const PUBLISHED_N: usize = 1000;
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/regexredux-output.txt";
const PUBLISHED_OUTPUT_BYTES: usize = 262;
const PUBLISHED_OUTPUT_SHA256: &str =
    "9f417691b946e86f2a86df4340c17f8b5c7bd5f977df525072c66c89b8a656f1";
const PUBLISHED_COUNTS: [u32; 9] = [1, 0, 0, 0, 1, 0, 0, 0, 2];
const PUBLISHED_SEQUENCE_LENGTH: u32 = 10_000;
const PATTERNS: [&str; 9] = [
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct",
];
const REPLACEMENTS: [(&str, &str); 5] = [
    ("tHa[Nt]", "<4>"),
    ("aND|caN|Ha[DS]|WaS", "<3>"),
    ("a[NSt]|BY", "<2>"),
    ("<[^>]*>", "|"),
    ("\\|[^|][^|]*\\|", "-"),
];

fn csv(bases: &[u8]) -> String {
    let mut text = String::from("code\n");
    for base in bases {
        text.push(*base as char);
        text.push('\n');
    }
    text
}

fn all_bases(n: usize) -> Vec<u8> {
    common::stepwise_sequences(n).concat()
}

fn matches_of(bases: &[u8]) -> Matches {
    let dir = common::instance("bases.csv", &csv(bases));
    let found = block_on(run_in(dir.path()));
    assert_eq!(found.len(), 1);
    found[0]
}

fn counts(matches: &Matches) -> [u32; 9] {
    [
        matches.exact,
        matches.wildcard_1,
        matches.wildcard_2,
        matches.wildcard_3,
        matches.wildcard_4,
        matches.wildcard_5,
        matches.wildcard_6,
        matches.wildcard_7,
        matches.wildcard_8,
    ]
}

fn counts_by_regex(sequence: &str) -> [u32; 9] {
    PATTERNS.map(|pattern| Regex::new(pattern).unwrap().find_iter(sequence).count() as u32)
}

fn whole_task_by_regex(fasta: &str) -> String {
    let sequence = Regex::new(">[^\n]*\n|\n")
        .unwrap()
        .replace_all(fasta, "")
        .into_owned();
    let mut report = String::new();
    for (pattern, count) in PATTERNS.iter().zip(counts_by_regex(&sequence)) {
        report.push_str(&format!("{pattern} {count}\n"));
    }
    let mut replaced = sequence.clone();
    for (pattern, replacement) in REPLACEMENTS {
        replaced = Regex::new(pattern)
            .unwrap()
            .replace_all(&replaced, replacement)
            .into_owned();
    }
    report.push_str(&format!(
        "\n{}\n{}\n{}\n",
        fasta.len(),
        sequence.len(),
        replaced.len()
    ));
    report
}

fn window_of(text: &str) -> u32 {
    text.chars()
        .fold(0, |window, code| window << 3 | three_bits(code))
}

fn rolled(text: &str) -> Matches {
    text.chars()
        .fold(none(), |matches, code| roll(matches, Base { code }))
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "bases.csv", &csv(&all_bases(INSTANCE_N)));
}

#[test]
fn oracle_reproduces_the_published_output_from_the_published_input() {
    let fasta = common::fasta_text(&common::stepwise_sequences(PUBLISHED_N));
    let text = whole_task_by_regex(&fasta);
    assert_eq!(text.len(), PUBLISHED_OUTPUT_BYTES, "{PUBLISHED_OUTPUT_URL}");
    assert_eq!(
        common::sha256_hex(text.as_bytes()),
        PUBLISHED_OUTPUT_SHA256,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn counts_for_the_published_input_are_the_published_ones() {
    let found = matches_of(&all_bases(PUBLISHED_N));
    assert_eq!(counts(&found), PUBLISHED_COUNTS, "{PUBLISHED_OUTPUT_URL}");
    assert_eq!(
        found.seen, PUBLISHED_SEQUENCE_LENGTH,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn counts_of_the_instance_are_those_a_regex_engine_finds() {
    let bases = all_bases(INSTANCE_N);
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_eq!(found[0].seen as usize, 10 * INSTANCE_N);
    let expected = counts_by_regex(std::str::from_utf8(&bases).unwrap());
    assert_eq!(counts(&found[0]), expected);
    assert!(expected.iter().sum::<u32>() >= 4);
}

#[test]
fn each_pattern_counts_its_own_two_alternatives() {
    let cases = [
        ("agggtaaa", 0),
        ("tttaccct", 0),
        ("cgggtaaa", 1),
        ("tttacccg", 1),
        ("atggtaaa", 2),
        ("tttaccat", 2),
        ("agcgtaaa", 3),
        ("tttacgct", 3),
        ("aggataaa", 4),
        ("tttatcct", 4),
        ("agggcaaa", 5),
        ("tttgccct", 5),
        ("agggtcaa", 6),
        ("ttcaccct", 6),
        ("agggtaga", 7),
        ("tgtaccct", 7),
        ("agggtaat", 8),
        ("cttaccct", 8),
    ];
    for (text, pattern) in cases {
        let mut expected = [0; 9];
        expected[pattern] = 1;
        assert_eq!(counts(&rolled(text)), expected, "{text}");
        assert_eq!(counts_by_regex(text), expected, "{text}");
        assert_eq!(pattern_matched(window_of(text)), Some(pattern), "{text}");
    }
}

#[test]
fn near_misses_match_nothing() {
    for text in [
        "agggtaa",
        "aggctaat",
        "tgtaccca",
        "agggtaaN",
        "Ngggtaaa",
        "tttacccN",
        "AGGGTAAA",
        "aaaaaaaa",
        "ttaccctt",
        "agggtaa\u{e9}",
    ] {
        assert_eq!(counts(&rolled(text)), [0; 9], "{text}");
    }
    for text in ["agggtaa", "aggctaat", "tgtaccca", "agggtaaN", "AGGGTAAA"] {
        assert_eq!(counts_by_regex(text), [0; 9], "{text}");
    }
    assert_eq!(pattern_matched(window_of("aggctaat")), None);
    assert_eq!(pattern_matched(window_of("Ngggtaaa")), None);
}

#[test]
fn a_match_that_overlaps_the_one_before_is_not_counted() {
    let overlapping = "agggtaaagggtaaa";
    assert_eq!(counts(&rolled(overlapping))[0], 1);
    assert_eq!(counts_by_regex(overlapping)[0], 1);
    let touching = "agggtaaaagggtaaa";
    assert_eq!(counts(&rolled(touching))[0], 2);
    assert_eq!(counts_by_regex(touching)[0], 2);
    let third_is_free = "agggtaaagggtaaagggtaaa";
    assert_eq!(counts(&rolled(third_is_free))[0], 2);
    assert_eq!(counts_by_regex(third_is_free)[0], 2);
    let two_patterns = "agggtaatttaccct";
    assert_eq!(counts(&rolled(two_patterns)), [1, 0, 0, 0, 0, 0, 0, 0, 1]);
    assert_eq!(counts_by_regex(two_patterns), [1, 0, 0, 0, 0, 0, 0, 0, 1]);
    let wildcard_overlap = "cttaccctttaccct";
    assert_eq!(
        counts(&rolled(wildcard_overlap)),
        [1, 0, 0, 0, 0, 0, 0, 0, 1]
    );
    assert_eq!(
        counts_by_regex(wildcard_overlap),
        [1, 0, 0, 0, 0, 0, 0, 0, 1]
    );
    let same_wildcard_overlap = "agggtaatagggtaat";
    assert_eq!(counts(&rolled(same_wildcard_overlap))[8], 2);
    let same_wildcard_overlapping = "tgtaccctgtaccct";
    assert_eq!(counts(&rolled(same_wildcard_overlapping))[7], 1);
    assert_eq!(counts_by_regex(same_wildcard_overlapping)[7], 1);
}

#[test]
fn a_match_is_counted_when_eight_bases_have_passed_since_the_last() {
    assert_eq!(after_match(0, 0, 8), [1, 8]);
    assert_eq!(after_match(1, 8, 15), [1, 8]);
    assert_eq!(after_match(1, 8, 16), [2, 16]);
    assert_eq!(after_match(4, 100, 300), [5, 300]);
    assert_eq!(after_match(0, 0, 3), [1, 3]);
}

#[test]
fn one_difference_names_its_place_and_two_name_none() {
    assert_eq!(eight_mer(), ['a', 'g', 'g', 'g', 't', 'a', 'a', 'a']);
    assert_eq!(
        reverse_complement(),
        ['t', 't', 't', 'a', 'c', 'c', 'c', 't']
    );
    assert_eq!(differs_at(window_of("agggtaaa"), eight_mer()), Some(0));
    assert_eq!(differs_at(window_of("tgggtaaa"), eight_mer()), Some(1));
    assert_eq!(differs_at(window_of("agggtaac"), eight_mer()), Some(8));
    assert_eq!(differs_at(window_of("tgggtaac"), eight_mer()), None);
    assert_eq!(differs_at(window_of("agggtaaN"), eight_mer()), None);
    assert_eq!(differs_at(window_of("agtgNaaa"), eight_mer()), None);
    assert_eq!(
        differs_at(window_of("tttaccct"), reverse_complement()),
        Some(0)
    );
    assert_eq!(
        differs_at(window_of("tttaccca"), reverse_complement()),
        Some(8)
    );
    assert_eq!(
        [
            three_bits('a'),
            three_bits('c'),
            three_bits('g'),
            three_bits('t')
        ],
        [0, 1, 2, 3]
    );
    assert_eq!(
        [three_bits('A'), three_bits('N'), three_bits('\n')],
        [4, 4, 4]
    );
}

#[test]
fn short_inputs_and_the_window_edge() {
    let empty = matches_of(b"");
    assert_eq!((empty.seen, counts(&empty)), (0, [0; 9]));
    let seven = rolled("aaaaaaa");
    assert_eq!((seven.seen, counts(&seven)), (7, [0; 9]));
    let padded_by_the_empty_window = rolled("gggtaaa");
    assert_eq!(counts(&padded_by_the_empty_window), [0; 9]);
    let nine = rolled("tagggtaaa");
    assert_eq!(counts(&nine), [1, 0, 0, 0, 0, 0, 0, 0, 0]);
    assert_eq!(nine.exact_ended, 9);
    assert_eq!(nine.window, window_of("agggtaaa"));
}

#[test]
fn reads_n_bases_and_returns_one_record_in_linear_time() {
    let report = common::analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.exact_time, "O(2n)");
}

#[test]
fn text_cannot_be_held_or_rewritten_so_space_is_constant_gap_issue_502_not_proposed() {
    let report = common::analyze(SOURCE, 1);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(96, 503))]

    #[test]
    fn matches_a_regex_engine_on_random_sequences(
        pieces in proptest::collection::vec(
            prop_oneof![
                6 => proptest::sample::select(vec!["a", "c", "g", "t", "N", "B"]),
                3 => proptest::sample::select(vec![
                    "agggtaaa", "tttaccct", "agggtaa", "ttaccct", "gggtaaa", "tttaccc",
                    "agggt", "accct",
                ]),
            ],
            0..=60,
        ),
    ) {
        let text = pieces.concat();
        let found = matches_of(text.as_bytes());
        prop_assert_eq!(found.seen as usize, text.len());
        prop_assert_eq!(counts(&found), counts_by_regex(&text));
    }
}
