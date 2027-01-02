#![cfg(feature = "io")]

#[macro_use]
mod common;

use cryptopals::cbc_mode::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const BLOCKS: usize = 10_000;
const KEY: [u8; 16] = [
    0x2b, 0x7e, 0x15, 0x16, 0x28, 0xae, 0xd2, 0xa6, 0xab, 0xf7, 0x15, 0x88, 0x09, 0xcf, 0x4f, 0x3c,
];

fn generated_plaintext() -> Vec<[u8; 16]> {
    common::blocks_of(&common::prose(3810, 16 * BLOCKS))
}

fn generated_iv() -> [u8; 16] {
    common::Lcg::new(62).block()
}

fn csv(iv: [u8; 16], ciphertext: &[[u8; 16]]) -> String {
    let mut text = String::from("previous,block\n");
    let mut previous = iv;
    for block in ciphertext {
        text.push_str(&format!(
            "{},{}\n",
            common::hex(&previous),
            common::hex(block)
        ));
        previous = *block;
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
    let iv = generated_iv();
    let ciphertext = common::Cipher::new(KEY).cbc_encrypt(iv, &generated_plaintext());
    common::assert_instance_is_generated(INSTANCE_DIR, "ciphertext.csv", &csv(iv, &ciphertext));
}

#[test]
fn decrypts_the_instance_to_the_generated_plaintext() {
    let plaintext = generated_plaintext();
    assert_eq!(plaintext.len(), BLOCKS);
    let found = cryptopals::block_on(run());
    assert_eq!(found.len(), BLOCKS);
    assert!(found == plaintext);
    assert!(found.concat().starts_with(&common::prose(3810, 64)));
}

#[test]
fn decrypts_the_four_blocks_of_sp_800_38a_appendix_f_2_2() {
    let iv = common::block(common::SP_800_38A_F_2_IV);
    let ciphertext = common::SP_800_38A_F_2_CBC_CIPHERTEXT.map(common::block);
    let plaintext = common::SP_800_38A_PLAINTEXT.map(common::block);
    assert_eq!(
        decrypted(&csv(iv, &ciphertext)),
        plaintext,
        "{}",
        common::sp_800_38a("F.2.2")
    );
}

#[test]
fn the_test_cipher_reproduces_sp_800_38a_appendix_f_2_1() {
    let iv = common::block(common::SP_800_38A_F_2_IV);
    let plaintext = common::SP_800_38A_PLAINTEXT.map(common::block);
    assert_eq!(
        common::Cipher::new(KEY).cbc_encrypt(iv, &plaintext),
        common::SP_800_38A_F_2_CBC_CIPHERTEXT.map(common::block),
        "{}",
        common::sp_800_38a("F.2.1")
    );
}

#[test]
fn a_zero_previous_block_leaves_the_inverse_cipher_output_of_appendix_f_1_2() {
    let ciphertext = common::SP_800_38A_F_1_ECB_CIPHERTEXT.map(common::block);
    let file: String = ciphertext
        .iter()
        .map(|block| format!("{},{}\n", "0".repeat(32), common::hex(block)))
        .collect();
    assert_eq!(
        decrypted(&format!("previous,block\n{file}")),
        common::SP_800_38A_PLAINTEXT.map(common::block),
        "{}",
        common::sp_800_38a("F.1.2")
    );
}

#[test]
fn a_bit_flipped_in_the_previous_block_flips_the_same_plaintext_bit() {
    let iv = common::block(common::SP_800_38A_F_2_IV);
    let first = common::block(common::SP_800_38A_F_2_CBC_CIPHERTEXT[0]);
    let mut flipped = iv;
    flipped[5] ^= 0x10;
    let mut expected = common::block(common::SP_800_38A_PLAINTEXT[0]);
    expected[5] ^= 0x10;
    assert_eq!(decrypted(&csv(flipped, &[first])), [expected]);
}

#[test]
fn a_previous_block_that_is_not_the_row_above_is_used_as_written() {
    let iv = common::block(common::SP_800_38A_F_2_IV);
    let ciphertext = common::SP_800_38A_F_2_CBC_CIPHERTEXT.map(common::block);
    let rows = format!(
        "previous,block\n{},{}\n{},{}\n",
        common::hex(&iv),
        common::hex(&ciphertext[0]),
        common::hex(&iv),
        common::hex(&ciphertext[1])
    );
    let found = decrypted(&rows);
    assert_eq!(found[0], common::block(common::SP_800_38A_PLAINTEXT[0]));
    assert_ne!(found[1], common::block(common::SP_800_38A_PLAINTEXT[1]));
    assert_eq!(
        common::xor_blocks(common::xor_blocks(found[1], iv), ciphertext[0]),
        common::block(common::SP_800_38A_PLAINTEXT[1])
    );
}

aes_function_tests!(cryptopals::cbc_mode);

#[test]
#[should_panic(expected = "a block is 32 hexadecimal digits")]
fn a_short_previous_block_is_refused() {
    decrypted("previous,block\n0001,7649abac8119b246cee98e9b12e9197d\n");
}

#[test]
#[should_panic(expected = "a block is 32 hexadecimal digits")]
fn a_short_block_is_refused() {
    decrypted("previous,block\n000102030405060708090a0b0c0d0e0f,7649\n");
}

#[test]
fn an_empty_file_decrypts_to_nothing() {
    assert!(decrypted("previous,block\n").is_empty());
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
    #![proptest_config(common::seeded(64, 3810))]

    #[test]
    fn decrypts_random_chains(
        iv in any::<[u8; 16]>(),
        plaintext in proptest::collection::vec(any::<[u8; 16]>(), 0..=12),
    ) {
        let ciphertext = common::Cipher::new(KEY).cbc_encrypt(iv, &plaintext);
        prop_assert_eq!(decrypted(&csv(iv, &ciphertext)), plaintext);
    }
}
