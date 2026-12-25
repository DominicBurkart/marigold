#![cfg(feature = "io")]

mod common;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::incremental_checksum_update::{run, run_in, update, Rewrite, INSTANCE_DIR, SOURCE};

const REWRITES: usize = 10_000;
const HEADER_WORDS: usize = 9;
const VERSION_AND_LENGTH: u16 = 0x4500;

#[derive(Debug)]
struct Change {
    header: [u16; HEADER_WORDS],
    field: usize,
    new_field: u16,
}

fn checksum_from_scratch(words: &[u16]) -> u16 {
    let total: u64 = words.iter().map(|&word| u64::from(word)).sum();
    if total == 0 {
        0xffff
    } else {
        !(((total - 1) % 65_535 + 1) as u16)
    }
}

fn rewritten(change: &Change) -> [u16; HEADER_WORDS] {
    let mut header = change.header;
    header[change.field] = change.new_field;
    header
}

fn generated_changes() -> Vec<Change> {
    let mut random = common::Lcg::new(1624);
    (0..REWRITES)
        .map(|_| {
            let mut header = [0u16; HEADER_WORDS];
            header[0] = VERSION_AND_LENGTH;
            for word in header.iter_mut().skip(1) {
                *word = random.below(65_536) as u16;
            }
            if random.below(16) == 0 {
                header[HEADER_WORDS - 1] = 0;
                header[HEADER_WORDS - 1] = checksum_from_scratch(&header);
            }
            let field = 1 + random.below(HEADER_WORDS as u32 - 1) as usize;
            let new_field = match random.below(8) {
                0 => header[field],
                1 => {
                    let others = Change {
                        header,
                        field,
                        new_field: 0,
                    };
                    checksum_from_scratch(&rewritten(&others))
                }
                2 => 0,
                3 => 0xffff,
                _ => random.below(65_536) as u16,
            };
            Change {
                header,
                field,
                new_field,
            }
        })
        .collect()
}

fn csv(changes: &[Change]) -> String {
    let mut text = String::from("checksum,old_field,new_field\n");
    for change in changes {
        text.push_str(&format!(
            "{},{},{}\n",
            checksum_from_scratch(&change.header),
            change.header[change.field],
            change.new_field
        ));
    }
    text
}

fn recomputed(changes: &[Change]) -> Vec<u16> {
    changes
        .iter()
        .map(|change| checksum_from_scratch(&rewritten(change)))
        .collect()
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "rewrites.csv", &csv(&generated_changes()));
}

#[test]
fn every_update_equals_the_checksum_recomputed_from_scratch() {
    let changes = generated_changes();
    assert_eq!(rfc_series::block_on(run()), recomputed(&changes));
}

#[test]
fn instance_covers_unchanged_fields_and_zero_checksums() {
    let changes = generated_changes();
    let new_checksums = recomputed(&changes);
    assert!(changes
        .iter()
        .any(|change| change.header[change.field] == change.new_field));
    assert!(new_checksums.contains(&0));
    assert!(changes
        .iter()
        .any(|change| checksum_from_scratch(&change.header) == 0));
}

#[test]
fn rfc_1624_section_4_example_gives_zero_not_ffff() {
    let example = Rewrite {
        checksum: 0xdd2f,
        old_field: 0x5555,
        new_field: 0x3285,
    };
    assert_eq!(update(example), 0x0000);
}

#[test]
fn an_unchanged_field_under_a_zero_checksum_matches_the_checksum_from_scratch() {
    let header = [VERSION_AND_LENGTH, 0x1c46, 0xffff - 0x4500 - 0x1c46];
    let unchanged = Rewrite {
        checksum: checksum_from_scratch(&header),
        old_field: header[1],
        new_field: header[1],
    };
    assert_eq!(unchanged.checksum, 0);
    assert_eq!(update(unchanged), checksum_from_scratch(&header));
}

#[test]
fn an_update_with_a_carry_in_both_additions_matches_the_checksum_from_scratch() {
    let before = [VERSION_AND_LENGTH, 0x1c46, 0xffff - 0x4500 - 0x1c46];
    let after = [before[0], 0x9a3c, before[2]];
    let rewrite = Rewrite {
        checksum: checksum_from_scratch(&before),
        old_field: before[1],
        new_field: after[1],
    };
    let first = u32::from(!rewrite.checksum) + u32::from(!rewrite.old_field);
    assert!(first > 0xffff);
    let second = (first - 0xffff) + u32::from(rewrite.new_field);
    assert!(second > 0xffff);
    assert_eq!(update(rewrite), checksum_from_scratch(&after));
}

#[test]
fn updates_n_rewrites_in_linear_time() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "map(...): $n to $n"
        ]
    );
    assert_eq!(report.cardinality, "$n");
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
}

fn change() -> impl Strategy<Value = Change> {
    (
        proptest::array::uniform8(any::<u16>()),
        1..HEADER_WORDS,
        any::<u16>(),
        any::<bool>(),
    )
        .prop_map(|(rest, field, new_field, unchanged)| {
            let mut header = [VERSION_AND_LENGTH; HEADER_WORDS];
            header[1..].copy_from_slice(&rest);
            Change {
                header,
                field,
                new_field: if unchanged { header[field] } else { new_field },
            }
        })
}

proptest! {
    #![proptest_config(common::seeded(64, 1624))]

    #[test]
    fn matches_recomputation_on_random_headers(
        changes in proptest::collection::vec(change(), 0..=24),
    ) {
        let dir = tempfile::tempdir().unwrap();
        common::write(dir.path(), "rewrites.csv", &csv(&changes));
        prop_assert_eq!(rfc_series::block_on(run_in(dir.path())), recomputed(&changes));
    }
}
