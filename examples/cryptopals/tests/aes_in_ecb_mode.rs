#![cfg(feature = "io")]

#[macro_use]
mod common;

use cryptopals::aes_in_ecb_mode::{inverse_cipher, round_keys, run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const BLOCKS: usize = 10_000;
const KEY: [u8; 16] = [
    0x2b, 0x7e, 0x15, 0x16, 0x28, 0xae, 0xd2, 0xa6, 0xab, 0xf7, 0x15, 0x88, 0x09, 0xcf, 0x4f, 0x3c,
];

fn generated_plaintext() -> Vec<[u8; 16]> {
    common::blocks_of(&common::prose(197, 16 * BLOCKS))
}

fn csv(ciphertext: &[[u8; 16]]) -> String {
    let mut text = String::from("hex\n");
    for block in ciphertext {
        text.push_str(&common::hex(block));
        text.push('\n');
    }
    text
}

fn decrypted(file: &str) -> Vec<[u8; 16]> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "ciphertext.csv", file);
    cryptopals::block_on(run_in(dir.path()))
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    let ciphertext = common::Cipher::new(KEY).ecb_encrypt(&generated_plaintext());
    common::assert_instance_is_generated(INSTANCE_DIR, "ciphertext.csv", &csv(&ciphertext));
}

#[test]
fn decrypts_the_instance_to_the_generated_plaintext() {
    let plaintext = generated_plaintext();
    assert_eq!(plaintext.len(), BLOCKS);
    let found = cryptopals::block_on(run());
    assert_eq!(found.len(), BLOCKS);
    assert!(found == plaintext);
    assert!(found.concat().starts_with(&common::prose(197, 64)));
}

#[test]
fn decrypts_the_four_blocks_of_sp_800_38a_appendix_f_1_2() {
    let ciphertext = common::SP_800_38A_F_1_ECB_CIPHERTEXT.map(common::block);
    let plaintext = common::SP_800_38A_PLAINTEXT.map(common::block);
    assert_eq!(
        decrypted(&csv(&ciphertext)),
        plaintext,
        "{}",
        common::sp_800_38a("F.1.2")
    );
}

aes_function_tests!(cryptopals::aes_in_ecb_mode);

#[test]
#[should_panic(expected = "a block is 32 hexadecimal digits")]
fn a_short_block_is_refused() {
    decrypted("hex\n3ad77bb40d7a3660a89ecaf32466ef\n");
}

#[test]
fn an_empty_file_decrypts_to_nothing() {
    assert!(decrypted("hex\n").is_empty());
}

#[test]
fn block_count_is_n_and_the_work_per_block_is_not_counted_gap_issue_416() {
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
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(64, 197))]

    #[test]
    fn inverse_cipher_undoes_the_test_cipher_under_random_keys(
        key in any::<[u8; 16]>(),
        block in any::<[u8; 16]>(),
    ) {
        let encrypted = common::Cipher::new(key).encrypt_block(block);
        prop_assert_eq!(inverse_cipher(encrypted, &round_keys(key)), block);
    }

    #[test]
    fn decrypts_random_files_block_by_block(
        plaintext in proptest::collection::vec(any::<[u8; 16]>(), 0..=12),
    ) {
        let ciphertext = common::Cipher::new(KEY).ecb_encrypt(&plaintext);
        prop_assert_eq!(decrypted(&csv(&ciphertext)), plaintext);
    }
}
