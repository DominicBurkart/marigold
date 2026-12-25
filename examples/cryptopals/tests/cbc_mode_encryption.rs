#![cfg(feature = "io")]

mod common;

use cryptopals::cbc_mode_encryption::{
    add_round_key, cipher, initialization_vector, key, mix_columns, round_keys, run, run_in, s_box,
    shift_rows, sub_bytes, INSTANCE_DIR, SOURCE,
};
use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;

const BLOCKS: usize = 10_000;
const KEY: [u8; 16] = [
    0x2b, 0x7e, 0x15, 0x16, 0x28, 0xae, 0xd2, 0xa6, 0xab, 0xf7, 0x15, 0x88, 0x09, 0xcf, 0x4f, 0x3c,
];
const IV: [u8; 16] = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15];

fn generated_plaintext() -> Vec<[u8; 16]> {
    common::blocks_of(&common::prose(3811, 16 * BLOCKS))
}

fn csv(plaintext: &[[u8; 16]]) -> String {
    let mut text = String::from("hex\n");
    for block in plaintext {
        text.push_str(&common::hex(block));
        text.push('\n');
    }
    text
}

fn returned(file: &str) -> Vec<[u8; 16]> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "plaintext.csv", file);
    cryptopals::block_on(run_in(dir.path()))
}

fn last_block_by_the_test_cipher(plaintext: &[[u8; 16]]) -> [u8; 16] {
    common::Cipher::new(KEY)
        .cbc_encrypt(IV, plaintext)
        .last()
        .copied()
        .unwrap_or(IV)
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(
        INSTANCE_DIR,
        "plaintext.csv",
        &csv(&generated_plaintext()),
    );
}

#[test]
fn returns_the_last_ciphertext_block_of_the_instance() {
    let plaintext = generated_plaintext();
    assert_eq!(plaintext.len(), BLOCKS);
    assert_eq!(
        cryptopals::block_on(run()),
        [last_block_by_the_test_cipher(&plaintext)]
    );
}

#[test]
fn each_prefix_of_sp_800_38a_appendix_f_2_1_ends_in_its_published_block() {
    let plaintext = common::SP_800_38A_PLAINTEXT.map(common::block);
    for blocks in 1..=4 {
        assert_eq!(
            returned(&csv(&plaintext[..blocks])),
            [common::block(
                common::SP_800_38A_F_2_CBC_CIPHERTEXT[blocks - 1]
            )],
            "{}",
            common::sp_800_38a("F.2.1")
        );
    }
}

#[test]
fn the_test_cipher_reproduces_sp_800_38a_appendix_f_2_1() {
    let plaintext = common::SP_800_38A_PLAINTEXT.map(common::block);
    assert_eq!(
        common::Cipher::new(KEY).cbc_encrypt(IV, &plaintext),
        common::SP_800_38A_F_2_CBC_CIPHERTEXT.map(common::block),
        "{}",
        common::sp_800_38a("F.2.1")
    );
}

#[test]
fn key_and_initialization_vector_are_the_sp_800_38a_examples() {
    assert_eq!(KEY.to_vec(), common::unhex(common::SP_800_38A_KEY));
    assert_eq!(IV.to_vec(), common::unhex(common::SP_800_38A_F_2_IV));
    assert_eq!(key(), KEY, "{}", common::sp_800_38a("F.2.1"));
    assert_eq!(
        initialization_vector(),
        IV,
        "{}",
        common::sp_800_38a("F.2.1")
    );
}

#[test]
fn an_empty_file_returns_the_initialization_vector() {
    assert_eq!(returned("hex\n"), [IV]);
}

#[test]
fn encrypts_the_cipher_example_of_fips_197_appendix_b() {
    assert_eq!(
        cipher(
            common::block(common::FIPS_197_APPENDIX_B_INPUT),
            &round_keys(KEY)
        ),
        common::block(common::FIPS_197_APPENDIX_B_OUTPUT),
        "{}",
        common::fips_197("B")
    );
}

#[test]
fn round_1_passes_through_the_states_of_fips_197_appendix_b() {
    let start = common::block("193de3bea0f4e22b9ac68d2ae9f84808");
    let after_sub_bytes = common::block("d42711aee0bf98f1b8b45de51e415230");
    let after_shift_rows = common::block("d4bf5d30e0b452aeb84111f11e2798e5");
    let after_mix_columns = common::block("046681e5e0cb199a48f8d37a2806264c");
    let credit = common::fips_197("B");
    assert_eq!(
        add_round_key(common::block(common::FIPS_197_APPENDIX_B_INPUT), KEY),
        start,
        "{credit}"
    );
    assert_eq!(sub_bytes(start, &s_box()), after_sub_bytes, "{credit}");
    assert_eq!(shift_rows(after_sub_bytes), after_shift_rows, "{credit}");
    assert_eq!(mix_columns(after_shift_rows), after_mix_columns, "{credit}");
}

#[test]
fn expands_the_key_of_fips_197_appendix_a_1() {
    let keys = round_keys(KEY);
    assert_eq!(keys[0], KEY);
    assert_eq!(
        keys[1],
        common::block(common::FIPS_197_APPENDIX_A_1_ROUND_1),
        "{}",
        common::fips_197("A.1")
    );
    assert_eq!(
        keys[10],
        common::block(common::FIPS_197_APPENDIX_A_1_ROUND_10),
        "{}",
        common::fips_197("A.1")
    );
}

#[test]
fn substitution_table_follows_the_definition_in_fips_197_section_5_1_1() {
    let table = s_box();
    for byte in 0..=255u8 {
        assert_eq!(table[byte as usize], common::substitution(byte), "{byte}");
    }
}

#[test]
fn shift_rows_moves_row_r_left_by_r_columns() {
    let numbered: [u8; 16] = std::array::from_fn(|i| i as u8);
    assert_eq!(
        shift_rows(numbered),
        [0, 5, 10, 15, 4, 9, 14, 3, 8, 13, 2, 7, 12, 1, 6, 11]
    );
}

#[test]
fn mix_columns_multiplies_by_two_three_one_one() {
    let mut random = common::Lcg::new(51);
    for _ in 0..50 {
        let state = random.block();
        let mixed = mix_columns(state);
        for i in 0..16 {
            let column = 4 * (i / 4);
            let at = |offset: usize| state[column + (i % 4 + offset) % 4];
            let expected =
                common::field_product(2, at(0)) ^ common::field_product(3, at(1)) ^ at(2) ^ at(3);
            assert_eq!(mixed[i], expected);
        }
    }
}

#[test]
fn hexadecimal_digits_are_read_in_either_case() {
    let lower = csv(&common::SP_800_38A_PLAINTEXT.map(common::block));
    let upper = lower.to_uppercase().replacen("HEX", "hex", 1);
    assert_ne!(upper, lower);
    assert_eq!(returned(&upper), returned(&lower));
}

#[test]
#[should_panic(expected = "a block is 32 hexadecimal digits")]
fn a_short_block_is_refused() {
    returned("hex\n6bc1bee22e409f96\n");
}

#[test]
#[should_panic(expected = "not a hexadecimal digit")]
fn a_block_with_a_letter_past_f_is_refused() {
    returned("hex\ng bc1bee22e409f96e93d7e117393172\n");
}

#[test]
fn only_the_last_block_is_returned_where_encryption_emits_n_gap_issue_502() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "fold(...): 1 to 1"
        ]
    );
    assert_eq!(report.cardinality, "1");
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(64, 3811))]

    #[test]
    fn cipher_matches_the_test_cipher_under_random_keys(
        key in any::<[u8; 16]>(),
        block in any::<[u8; 16]>(),
    ) {
        let cipher_of_test = common::Cipher::new(key);
        let flat: Vec<u8> = cipher_of_test
            .key_schedule()
            .iter()
            .flat_map(|word| word.to_be_bytes())
            .collect();
        prop_assert_eq!(round_keys(key).concat(), flat);
        prop_assert_eq!(cipher(block, &round_keys(key)), cipher_of_test.encrypt_block(block));
    }

    #[test]
    fn returns_the_last_block_of_random_chains(
        plaintext in proptest::collection::vec(any::<[u8; 16]>(), 0..=12),
    ) {
        prop_assert_eq!(
            returned(&csv(&plaintext)),
            [last_block_by_the_test_cipher(&plaintext)]
        );
    }
}
