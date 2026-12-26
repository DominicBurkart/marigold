#![cfg(feature = "io")]

mod common;

use std::collections::HashMap;

use benchmarks_game::block_on;
use benchmarks_game::k_nucleotide::{
    empty, ends_with, roll, run, run_in, Base, Counts, Nucleotide, INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;

const INSTANCE_N: usize = 5000;
const PUBLISHED_N: usize = 1000;
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/knucleotide-output.txt";
const PUBLISHED_OUTPUT_BYTES: usize = 242;
const PUBLISHED_OUTPUT_SHA256: &str =
    "baa63c46addb89c63e68ea0055952847fbccf450e89997b2b62234c90e66f500";
const TARGETS: [&str; 5] = [
    "ggt",
    "ggta",
    "ggtatt",
    "ggtattttaatt",
    "ggtattttaatttatagt",
];

fn csv(bases: &[u8]) -> String {
    let mut text = String::from("code\n");
    for base in bases {
        text.push(*base as char);
        text.push('\n');
    }
    text
}

fn third_sequence(n: usize) -> Vec<u8> {
    let [_, _, three] = common::stepwise_sequences(n);
    three
}

fn counts_of(bases: &[u8]) -> Counts {
    let dir = common::instance("three.csv", &csv(bases));
    let found = block_on(run_in(dir.path()));
    assert_eq!(found.len(), 1);
    found[0]
}

fn named(counts: &Counts) -> Vec<(&'static str, u32)> {
    vec![
        ("a", counts.a),
        ("c", counts.c),
        ("g", counts.g),
        ("t", counts.t),
        ("aa", counts.aa),
        ("ac", counts.ac),
        ("ag", counts.ag),
        ("at", counts.at),
        ("ca", counts.ca),
        ("cc", counts.cc),
        ("cg", counts.cg),
        ("ct", counts.ct),
        ("ga", counts.ga),
        ("gc", counts.gc),
        ("gg", counts.gg),
        ("gt", counts.gt),
        ("ta", counts.ta),
        ("tc", counts.tc),
        ("tg", counts.tg),
        ("tt", counts.tt),
        ("ggt", counts.ggt),
        ("ggta", counts.ggta),
        ("ggtatt", counts.ggtatt),
        ("ggtattttaatt", counts.ggtattttaatt),
        ("ggtattttaatttatagt", counts.ggtattttaatttatagt),
    ]
}

fn substring_table(bases: &[u8], k: usize) -> HashMap<String, u32> {
    let text = std::str::from_utf8(bases).unwrap();
    let mut table = HashMap::new();
    for start in 0..(text.len() + 1).saturating_sub(k) {
        *table.entry(text[start..start + k].to_string()).or_insert(0) += 1;
    }
    table
}

fn assert_matches_substring_tables(counts: &Counts, bases: &[u8]) {
    assert_eq!(counts.seen as usize, bases.len());
    for (name, count) in named(counts) {
        let table = substring_table(bases, name.len());
        assert_eq!(count, table.get(name).copied().unwrap_or(0), "{name}");
    }
}

fn frequency_lines(counts: &Counts, k: usize) -> String {
    let mut rows: Vec<(&str, u32)> = named(counts)
        .into_iter()
        .filter(|(name, _)| name.len() == k)
        .take(1 << (2 * k))
        .collect();
    let total: u32 = rows.iter().map(|(_, count)| count).sum();
    rows.sort_by(|a, b| b.1.cmp(&a.1).then(a.0.cmp(b.0)));
    rows.iter()
        .map(|(name, count)| {
            let percent = 100.0 * f64::from(*count) / f64::from(total);
            format!("{} {percent:.3}\n", name.to_uppercase())
        })
        .collect()
}

fn report(counts: &Counts) -> String {
    let mut text = format!(
        "{}\n{}\n",
        frequency_lines(counts, 1),
        frequency_lines(counts, 2)
    );
    for (name, count) in named(counts)
        .into_iter()
        .filter(|(name, _)| TARGETS.contains(name))
    {
        text.push_str(&format!("{count}\t{}\n", name.to_uppercase()));
    }
    text
}

fn base(letter: u8) -> Base {
    Base {
        code: match letter {
            b'a' => Nucleotide::A,
            b'c' => Nucleotide::C,
            b'g' => Nucleotide::G,
            b't' => Nucleotide::T,
            other => panic!("{other} is not one of a, c, g, t"),
        },
    }
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(
        INSTANCE_DIR,
        "three.csv",
        &csv(&third_sequence(INSTANCE_N)),
    );
}

#[test]
fn counts_of_the_instance_match_tables_of_every_substring() {
    let bases = third_sequence(INSTANCE_N);
    assert_eq!(bases.len(), 5 * INSTANCE_N);
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_matches_substring_tables(&found[0], &bases);
    assert!(found[0].ggtatt > 0);
}

#[test]
fn report_for_the_published_input_has_the_digest_of_the_published_output() {
    let counts = counts_of(&third_sequence(PUBLISHED_N));
    let text = report(&counts);
    assert_eq!(text.len(), PUBLISHED_OUTPUT_BYTES, "{PUBLISHED_OUTPUT_URL}");
    assert_eq!(
        common::sha256_hex(text.as_bytes()),
        PUBLISHED_OUTPUT_SHA256,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn a_sequence_that_is_the_longest_target_counts_each_target_once() {
    let counts = counts_of(b"ggtattttaatttatagt");
    assert_eq!(
        [
            counts.ggt,
            counts.ggta,
            counts.ggtatt,
            counts.ggtattttaatt,
            counts.ggtattttaatttatagt
        ],
        [1; 5]
    );
    assert_eq!((counts.a, counts.c, counts.g, counts.t), (5, 0, 3, 10));
    assert_eq!((counts.tt, counts.ta, counts.at, counts.gg), (5, 4, 3, 1));
    assert_matches_substring_tables(&counts, b"ggtattttaatttatagt");
}

#[test]
fn a_target_one_base_short_or_one_base_wrong_is_not_counted() {
    let short = counts_of(b"ggtattttaatttatag");
    assert_eq!((short.ggtattttaatt, short.ggtattttaatttatagt), (1, 0));
    let wrong_first = counts_of(b"cgtattttaatttatagt");
    assert_eq!(wrong_first.ggtattttaatttatagt, 0);
    assert_eq!((wrong_first.ggt, wrong_first.ggtattttaatt), (0, 0));
    let wrong_last = counts_of(b"ggtattttaatttataga");
    assert_eq!(
        (wrong_last.ggtattttaatt, wrong_last.ggtattttaatttatagt),
        (1, 0)
    );
    let nineteen = counts_of(b"tggtattttaatttatagt");
    assert_eq!(nineteen.ggtattttaatttatagt, 1);
}

#[test]
fn overlapping_occurrences_are_all_counted() {
    let counts = counts_of(b"aaaa");
    assert_eq!((counts.a, counts.aa), (4, 3));
    let counts = counts_of(b"ggtggtggt");
    assert_eq!((counts.ggt, counts.gg, counts.tg), (3, 3, 2));
}

#[test]
fn short_inputs_count_no_window_they_cannot_fill() {
    let none = counts_of(b"");
    assert_eq!(none.seen, 0);
    assert!(named(&none).iter().all(|(_, count)| *count == 0));
    let one = counts_of(b"a");
    assert_eq!((one.seen, one.a, one.aa), (1, 1, 0));
    let two = counts_of(b"gg");
    assert_eq!((two.g, two.gg, two.ggt), (2, 1, 0));
}

#[test]
fn a_window_matches_only_once_enough_bases_were_seen() {
    use Nucleotide::{A, C};
    let unseen = empty();
    assert_eq!(ends_with(&unseen, &[A]), 0);
    let one = roll(unseen, base(b'a'));
    assert_eq!(ends_with(&one, &[A]), 1);
    assert_eq!(ends_with(&one, &[A, A]), 0);
    assert_eq!(ends_with(&one, &[C]), 0);
    let two = roll(one, base(b'a'));
    assert_eq!(ends_with(&two, &[A, A]), 1);
    assert_eq!(ends_with(&two, &[A, A, A]), 0);
    let three = roll(two, base(b'a'));
    assert_eq!(ends_with(&three, &[A, A, A]), 1);
    assert_eq!(ends_with(&three, &[A, A, A, A]), 0);
    assert_eq!(ends_with(&roll(three, base(b'a')), &[A, A, A, A]), 1);
    assert_eq!(ends_with(&roll(two, base(b'c')), &[A, A, C]), 1);
}

#[test]
fn window_keeps_the_last_thirty_two_bases() {
    use Nucleotide::{A, C, G, T};
    let mut counts = empty();
    for letter in b"ggtattttaatttatagtacgtacgtacgtacgc" {
        counts = roll(counts, base(*letter));
    }
    assert_eq!(counts.seen, 34);
    assert_eq!(counts.ggtattttaatttatagt, 1);
    assert_eq!(ends_with(&counts, &[T, A, C, G, C]), 1);
    assert_eq!(counts.window >> 62, 3);
    let pushed_out = roll(roll(counts, base(b'a')), base(b'a'));
    assert_eq!(pushed_out.window >> 60, 0b1111);
    assert_eq!(ends_with(&pushed_out, &[C, A, A]), 1);
    assert_eq!(ends_with(&pushed_out, &[G, A, A]), 0);
}

#[test]
fn reads_n_bases_and_returns_one_record_in_linear_time() {
    let report = common::analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.space, "O(1)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(48, 503))]

    #[test]
    fn matches_substring_tables_on_random_sequences(
        pieces in proptest::collection::vec(
            prop_oneof![
                4 => proptest::sample::select(vec!["a", "c", "g", "t"]),
                1 => proptest::sample::select(vec![
                    "ggt",
                    "ggtatt",
                    "ggtattttaatt",
                    "ggtattttaatttatagt",
                    "ggtattttaatttatag",
                ]),
            ],
            0..=60,
        ),
    ) {
        let bases = pieces.concat().into_bytes();
        assert_matches_substring_tables(&counts_of(&bases), &bases);
    }
}
