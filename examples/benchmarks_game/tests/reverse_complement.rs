#![cfg(feature = "io")]

mod common;

use benchmarks_game::block_on;
use benchmarks_game::reverse_complement::{
    complement, complemented, last_base_first, longest_sequence, most_sequences, run, run_in, Base,
    INSTANCE_DIR, SOURCE,
};
use proptest::prelude::*;
use std::cmp::Ordering;

const INSTANCE_N: usize = 1500;
const PUBLISHED_N: usize = 1000;
const MOST_SEQUENCES: usize = 3;
const LONGEST_SEQUENCE: usize = 10_000;
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/revcomp-output.txt";
const PUBLISHED_OUTPUT_BYTES: usize = 10_245;
const PUBLISHED_OUTPUT_SHA256: &str =
    "549dcdcc7df2685145e6cbdfd682469bd9c12ff1beec93c270f8ba447acd4855";
const PAIRS: [(u8, u8); 15] = [
    (b'A', b'T'),
    (b'C', b'G'),
    (b'G', b'C'),
    (b'T', b'A'),
    (b'M', b'K'),
    (b'R', b'Y'),
    (b'W', b'W'),
    (b'S', b'S'),
    (b'Y', b'R'),
    (b'K', b'M'),
    (b'V', b'B'),
    (b'H', b'D'),
    (b'D', b'H'),
    (b'B', b'V'),
    (b'N', b'N'),
];

fn rows(sequences: &[Vec<u8>]) -> Vec<String> {
    let mut rows = Vec::new();
    for (sequence, bases) in sequences.iter().enumerate() {
        for (position, code) in bases.iter().enumerate() {
            rows.push(format!("{},{position},{}\n", sequence + 1, *code as char));
        }
    }
    rows
}

fn csv_of(rows: &[String]) -> String {
    format!("sequence,position,code\n{}", rows.concat())
}

fn csv(sequences: &[Vec<u8>]) -> String {
    csv_of(&rows(sequences))
}

fn in_stream_order(emitted: &[Base], sequences: usize) -> Vec<Vec<u8>> {
    let mut found = vec![Vec::new(); sequences];
    for base in emitted {
        found[base.sequence as usize - 1].push(base.code as u8);
    }
    found
}

fn run_on(text: &str) -> Vec<Base> {
    let dir = common::instance("bases.csv", text);
    block_on(run_in(dir.path()))
}

fn reverse_complement_of(sequences: &[Vec<u8>]) -> Vec<Vec<u8>> {
    let emitted = run_on(&csv(sequences));
    assert_leaves_last_base_first(&emitted);
    in_stream_order(&emitted, sequences.len())
}

fn assert_leaves_last_base_first(emitted: &[Base]) {
    for pair in emitted.windows(2) {
        let (earlier, later) = (pair[0], pair[1]);
        if earlier.sequence == later.sequence {
            assert_eq!(earlier.position, later.position + 1);
        } else {
            assert!(earlier.sequence < later.sequence);
            assert_eq!(earlier.position, 0);
        }
    }
    if let Some(last) = emitted.last() {
        assert_eq!(last.position, 0);
    }
}

fn complement_table() -> [u8; 256] {
    let mut table = [0; 256];
    for (code, complement) in PAIRS {
        table[code as usize] = complement;
        table[code.to_ascii_lowercase() as usize] = complement;
    }
    table[b'U' as usize] = b'A';
    table[b'u' as usize] = b'A';
    table
}

fn by_reversing_in_place(sequence: &[u8]) -> Vec<u8> {
    let table = complement_table();
    let mut bytes = sequence.to_vec();
    bytes.reverse();
    for byte in &mut bytes {
        *byte = table[*byte as usize];
    }
    bytes
}

fn base(sequence: u8, position: u32, code: char) -> Base {
    Base {
        sequence,
        position,
        code,
    }
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    let sequences = common::stepwise_sequences(INSTANCE_N);
    common::assert_instance_is_generated(INSTANCE_DIR, "bases.csv", &csv(&sequences));
}

#[test]
fn limits_are_the_documented_ones() {
    assert_eq!(most_sequences() as usize, MOST_SEQUENCES);
    assert_eq!(longest_sequence() as usize, LONGEST_SEQUENCE);
}

#[test]
fn run_emits_each_sequence_reversed_and_complemented() {
    let sequences = common::stepwise_sequences(INSTANCE_N);
    let emitted = block_on(run());
    assert_eq!(emitted.len(), 10 * INSTANCE_N);
    assert_leaves_last_base_first(&emitted);
    let found = in_stream_order(&emitted, 3);
    for (found, sequence) in found.iter().zip(&sequences) {
        assert_eq!(found, &by_reversing_in_place(sequence));
    }
}

#[test]
fn output_for_the_published_input_has_the_digest_of_the_published_output() {
    let sequences = common::stepwise_sequences(PUBLISHED_N);
    let [one, two, three]: [Vec<u8>; 3] = reverse_complement_of(&sequences).try_into().unwrap();
    let text = common::fasta_text(&[one, two, three]);
    assert_eq!(text.len(), PUBLISHED_OUTPUT_BYTES, "{PUBLISHED_OUTPUT_URL}");
    assert_eq!(
        common::sha256_hex(text.as_bytes()),
        PUBLISHED_OUTPUT_SHA256,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn each_code_maps_to_its_documented_complement_in_either_case() {
    for (code, expected) in PAIRS {
        assert_eq!(complement(code as char), expected as char);
        assert_eq!(
            complement(code.to_ascii_lowercase() as char),
            expected as char
        );
    }
    assert_eq!(complement('U'), 'A');
    assert_eq!(complement('u'), 'A');
}

#[test]
fn a_short_sequence_worked_by_hand() {
    let emitted =
        run_on("sequence,position,code\n1,0,A\n1,1,A\n1,2,C\n1,3,G\n1,4,T\n1,5,n\n2,0,u\n");
    let found: Vec<(u8, u32, char)> = emitted
        .iter()
        .map(|base| (base.sequence, base.position, base.code))
        .collect();
    assert_eq!(
        found,
        [
            (1, 5, 'N'),
            (1, 4, 'A'),
            (1, 3, 'C'),
            (1, 2, 'G'),
            (1, 1, 'T'),
            (1, 0, 'T'),
            (2, 0, 'A'),
        ]
    );
}

#[test]
fn rows_in_any_order_leave_in_the_same_order() {
    let sequences = [
        b"GATTACA".to_vec(),
        b"ccgn".to_vec(),
        b"TTTTTTTTTTTTK".to_vec(),
    ];
    let mut shuffled = rows(&sequences);
    let expected = run_on(&csv_of(&shuffled));
    shuffled.reverse();
    assert_eq!(run_on(&csv_of(&shuffled)), expected);
    shuffled.swap(0, 11);
    shuffled.swap(3, 17);
    shuffled.rotate_left(5);
    assert_eq!(run_on(&csv_of(&shuffled)), expected);
    assert_eq!(
        in_stream_order(&expected, 3),
        [
            b"TGTAATC".to_vec(),
            b"NCGG".to_vec(),
            b"MAAAAAAAAAAAA".to_vec()
        ]
    );
}

#[test]
fn comparison_ranks_an_earlier_sequence_and_then_a_later_position_higher() {
    let early_sequence = base(1, 0, 'A');
    let late_sequence = base(2, 9, 'A');
    assert_eq!(
        last_base_first(&early_sequence, &late_sequence),
        Ordering::Greater
    );
    assert_eq!(
        last_base_first(&late_sequence, &early_sequence),
        Ordering::Less
    );
    assert_eq!(
        last_base_first(&base(2, 5, 'A'), &base(2, 4, 'C')),
        Ordering::Greater
    );
    assert_eq!(
        last_base_first(&base(2, 4, 'A'), &base(2, 5, 'C')),
        Ordering::Less
    );
    assert_eq!(
        last_base_first(&base(3, 7, 'A'), &base(3, 7, 'C')),
        Ordering::Equal
    );
}

#[test]
fn one_item_keeps_its_place_and_takes_the_complement() {
    assert_eq!(complemented([base(2, 41, 'g')]), base(2, 41, 'C'));
    assert_eq!(complemented([base(1, 0, 'A')]), base(1, 0, 'T'));
    assert_eq!(complemented([base(3, 9_999, 'N')]), base(3, 9_999, 'N'));
}

#[test]
fn the_largest_input_the_limits_allow_loses_no_base() {
    let sequences = vec![vec![b'A'; LONGEST_SEQUENCE]; MOST_SEQUENCES];
    let found = reverse_complement_of(&sequences);
    assert_eq!(found, vec![vec![b'T'; LONGEST_SEQUENCE]; MOST_SEQUENCES]);
}

#[test]
fn a_repeated_row_pushes_out_the_first_base_of_the_last_sequence() {
    let sequences = vec![vec![b'A'; LONGEST_SEQUENCE]; MOST_SEQUENCES];
    let mut repeated = rows(&sequences);
    repeated.push("1,0,A\n".to_string());
    let emitted = run_on(&csv_of(&repeated));
    assert_eq!(emitted.len(), MOST_SEQUENCES * LONGEST_SEQUENCE);
    let first_of_first = emitted
        .iter()
        .filter(|base| base.sequence == 1 && base.position == 0)
        .count();
    assert_eq!(first_of_first, 2);
    assert!(!emitted
        .iter()
        .any(|base| base.sequence == 3 && base.position == 0));
}

#[test]
fn a_wrong_position_gives_a_wrong_order_without_an_error() {
    let emitted = run_on("sequence,position,code\n1,0,A\n1,2,C\n1,1,G\n");
    let codes: String = emitted.iter().map(|base| base.code).collect();
    assert_eq!(codes, "GCT");
    assert_ne!(codes.as_bytes(), by_reversing_in_place(b"ACG"));
}

#[test]
#[should_panic(expected = "position 10000 is beyond the 10000 bases a sequence may have")]
fn a_position_beyond_the_limit_panics() {
    complemented([base(1, 10_000, 'A')]);
}

#[test]
#[should_panic(expected = "sequence 4 is outside 1 to 3")]
fn a_fourth_sequence_panics() {
    complemented([base(4, 0, 'A')]);
}

#[test]
#[should_panic(expected = "sequence 0 is outside 1 to 3")]
fn sequence_zero_panics() {
    complemented([base(0, 0, 'A')]);
}

#[test]
#[should_panic(expected = "sequence 4 is outside 1 to 3")]
fn a_row_of_a_fourth_sequence_panics() {
    run_on("sequence,position,code\n1,0,A\n4,0,C\n");
}

#[test]
#[should_panic(expected = "'X' is not a nucleotide code")]
fn a_letter_outside_the_table_panics() {
    complement('X');
}

#[test]
#[should_panic(expected = "'e' is not a nucleotide code")]
fn a_row_with_a_letter_outside_the_table_panics() {
    reverse_complement_of(&[b"ACeG".to_vec()]);
}

#[test]
fn sort_that_reverses_is_reported_as_linear_time_gap_issue_500() {
    let report = common::analyze(SOURCE, 1);
    assert_eq!(
        report.stages,
        [
            "input: $n",
            "ok_or_panic(): $n",
            "combinations(1): C($n, 1)",
            "map(...): C($n, 1)",
            "keep_first_n(30000, ...): min(C($n, 1), 30000)"
        ]
    );
    assert_eq!(report.time, "O(C(n,1))");
    assert_eq!(report.exact_time, "O(3C(n,1) + n)");
}

#[test]
fn held_rows_are_charged_to_the_stage_that_only_reshapes_them_gap_issue_504() {
    let report = common::analyze(SOURCE, 1);
    assert_eq!(report.space, "O(n)");
    assert_eq!(report.exact_space, "O(n)");
    assert!(report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(48, 503))]

    #[test]
    fn matches_reversal_in_place_and_undoes_itself_on_random_sequences(
        sequences in proptest::collection::vec(
            proptest::collection::vec(
                proptest::sample::select(b"ACGTMRWSYKVHDBNacgtmrwsykvhdbn".to_vec()),
                0..=80,
            ),
            1..=3,
        ),
    ) {
        let found = reverse_complement_of(&sequences);
        let expected: Vec<Vec<u8>> =
            sequences.iter().map(|bases| by_reversing_in_place(bases)).collect();
        prop_assert_eq!(&found, &expected);
        let upper: Vec<Vec<u8>> =
            sequences.iter().map(|bases| bases.to_ascii_uppercase()).collect();
        prop_assert_eq!(reverse_complement_of(&found), upper);
    }
}
