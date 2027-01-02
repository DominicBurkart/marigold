#![allow(dead_code, unused_macros)]

use std::fs;
use std::path::Path;

use marigold_grammar::complexity::ComplexityClass;
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::InputSizes;
use proptest::test_runner::{Config, RngSeed};

pub const NIST_CREDIT: &str =
    "Republished courtesy of the National Institute of Standards and Technology.";

pub const SP_800_38A_KEY: &str = "2b7e151628aed2a6abf7158809cf4f3c";
pub const SP_800_38A_PLAINTEXT: [&str; 4] = [
    "6bc1bee22e409f96e93d7e117393172a",
    "ae2d8a571e03ac9c9eb76fac45af8e51",
    "30c81c46a35ce411e5fbc1191a0a52ef",
    "f69f2445df4f9b17ad2b417be66c3710",
];
pub const SP_800_38A_F_1_ECB_CIPHERTEXT: [&str; 4] = [
    "3ad77bb40d7a3660a89ecaf32466ef97",
    "f5d3d58503b9699de785895a96fdbaaf",
    "43b1cd7f598ece23881b00e3ed030688",
    "7b0c785e27e8ad3f8223207104725dd4",
];
pub const SP_800_38A_F_2_IV: &str = "000102030405060708090a0b0c0d0e0f";
pub const SP_800_38A_F_2_CBC_CIPHERTEXT: [&str; 4] = [
    "7649abac8119b246cee98e9b12e9197d",
    "5086cb9b507219ee95db113a917678b2",
    "73bed6b8e3c1743b7116e69e22229516",
    "3ff1caa1681fac09120eca307586e1a7",
];

pub const FIPS_197_APPENDIX_B_INPUT: &str = "3243f6a8885a308d313198a2e0370734";
pub const FIPS_197_APPENDIX_B_OUTPUT: &str = "3925841d02dc09fbdc118597196a0b32";
pub const FIPS_197_APPENDIX_A_1_ROUND_1: &str = "a0fafe1788542cb123a339392a6c7605";
pub const FIPS_197_APPENDIX_A_1_ROUND_10: &str = "d014f9a8c9ee2589e13f0cc8b6630ca6";

pub fn sp_800_38a(appendix: &str) -> String {
    format!("NIST SP 800-38A (2001), Appendix {appendix}. {NIST_CREDIT}")
}

pub fn fips_197(appendix: &str) -> String {
    format!("FIPS 197 (2001, updated 2023), Appendix {appendix}. {NIST_CREDIT}")
}

pub struct Lcg(u64);

impl Lcg {
    pub fn new(seed: u64) -> Lcg {
        Lcg(seed)
    }

    pub fn next_u32(&mut self) -> u32 {
        self.0 = self
            .0
            .wrapping_mul(6_364_136_223_846_793_005)
            .wrapping_add(1_442_695_040_888_963_407);
        (self.0 >> 32) as u32
    }

    pub fn below(&mut self, bound: u32) -> u32 {
        ((u64::from(self.next_u32()) * u64::from(bound)) >> 32) as u32
    }

    pub fn byte(&mut self) -> u8 {
        self.below(256) as u8
    }

    pub fn bytes(&mut self, count: usize) -> Vec<u8> {
        (0..count).map(|_| self.byte()).collect()
    }

    pub fn block(&mut self) -> [u8; 16] {
        std::array::from_fn(|_| self.byte())
    }
}

pub fn seeded(cases: u32, seed: u64) -> Config {
    Config {
        cases,
        rng_seed: RngSeed::Fixed(seed),
        failure_persistence: None,
        ..Config::default()
    }
}

pub fn assert_instance_is_generated(instance_dir: &str, file: &str, generated: &str) {
    let path = Path::new(instance_dir).join(file);
    if std::env::var_os("CRYPTOPALS_WRITE_INSTANCES").is_some() {
        fs::create_dir_all(instance_dir).unwrap();
        fs::write(&path, generated).unwrap();
    }
    let committed = fs::read_to_string(&path).unwrap();
    assert!(
        committed == generated,
        "{} differs from what its generator writes",
        path.display()
    );
}

pub fn write(dir: &Path, file: &str, text: &str) {
    fs::write(dir.join(file), text).unwrap();
}

pub fn hex(bytes: &[u8]) -> String {
    bytes.iter().map(|byte| format!("{byte:02x}")).collect()
}

pub fn unhex(text: &str) -> Vec<u8> {
    assert!(text.len().is_multiple_of(2), "{text}");
    (0..text.len() / 2)
        .map(|i| u8::from_str_radix(&text[2 * i..2 * i + 2], 16).unwrap())
        .collect()
}

pub fn block(text: &str) -> [u8; 16] {
    unhex(text).try_into().unwrap()
}

const WORDS: [&str; 96] = [
    "the", "tide", "lamp", "keeper", "writes", "ledger", "harbour", "rope", "morning", "and", "a",
    "gull", "storm", "kettle", "window", "salt", "ladder", "counts", "boats", "of", "in",
    "evening", "signal", "north", "wind", "glass", "brass", "oil", "stairs", "seven", "with",
    "letter", "from", "town", "bread", "winter", "is", "quiet", "bell", "rings", "twice", "at",
    "night", "fog", "rolls", "over", "stone", "pier", "she", "mends", "nets", "he", "paints",
    "door", "green", "to", "waves", "break", "on", "rocks", "below", "light", "turns", "slow",
    "ships", "pass", "far", "out", "rain", "falls", "roof", "tea", "goes", "cold", "an", "old",
    "map", "hangs", "near", "clock", "that", "runs", "late", "every", "day", "it", "was", "they",
    "share", "one", "small", "table", "by", "fire", "there", "again",
];

pub fn prose(seed: u64, length: usize) -> Vec<u8> {
    let mut random = Lcg::new(seed);
    let mut text = String::new();
    while text.len() < length {
        let words = 4 + random.below(6);
        for position in 0..words {
            let word = WORDS[random.below(WORDS.len() as u32) as usize];
            if position == 0 {
                text.push_str(&word[..1].to_uppercase());
                text.push_str(&word[1..]);
            } else {
                text.push(' ');
                text.push_str(word);
            }
        }
        text.push_str(". ");
    }
    text.into_bytes()[..length].to_vec()
}

pub fn byte_frequencies(sample: &[u8]) -> [f64; 256] {
    let mut counts = [0f64; 256];
    for &byte in sample {
        counts[byte as usize] += 1.0;
    }
    counts.map(|count| count / sample.len() as f64)
}

pub fn chi_squared(text: &[u8], expected: &[f64; 256]) -> f64 {
    let mut observed = [0f64; 256];
    for &byte in text {
        observed[byte as usize] += 1.0;
    }
    let floor = 1.0 / 1_000_000.0;
    (0..256)
        .map(|byte| {
            let wanted = expected[byte].max(floor) * text.len() as f64;
            (observed[byte] - wanted).powi(2) / wanted
        })
        .sum()
}

pub fn field_product(a: u8, b: u8) -> u8 {
    let mut product: u16 = 0;
    for bit in 0..8 {
        if (b >> bit) & 1 == 1 {
            product ^= u16::from(a) << bit;
        }
    }
    for bit in (8..15).rev() {
        if (product >> bit) & 1 == 1 {
            product ^= 0x11b << (bit - 8);
        }
    }
    product as u8
}

pub fn field_inverse(a: u8) -> u8 {
    (0..254).fold(1, |power, _| field_product(power, a))
}

pub fn substitution(byte: u8) -> u8 {
    let inverse = field_inverse(byte);
    inverse
        ^ inverse.rotate_left(1)
        ^ inverse.rotate_left(2)
        ^ inverse.rotate_left(3)
        ^ inverse.rotate_left(4)
        ^ 0x63
}

pub struct Cipher {
    table: [u8; 256],
    words: [u32; 44],
}

type State = [[u8; 4]; 4];

fn add_round_key(state: &mut State, words: &[u32]) {
    for (column, word) in words.iter().enumerate() {
        for (row, byte) in word.to_be_bytes().into_iter().enumerate() {
            state[row][column] ^= byte;
        }
    }
}

impl Cipher {
    pub fn new(key: [u8; 16]) -> Cipher {
        let table: [u8; 256] = std::array::from_fn(|byte| substitution(byte as u8));
        let mut words = [0u32; 44];
        for (i, chunk) in key.chunks(4).enumerate() {
            words[i] = u32::from_be_bytes(chunk.try_into().unwrap());
        }
        let mut round_constant: u8 = 1;
        for i in 4..44 {
            let mut word = words[i - 1];
            if i % 4 == 0 {
                let rotated = word.rotate_left(8).to_be_bytes();
                word = u32::from_be_bytes(rotated.map(|byte| table[byte as usize]))
                    ^ (u32::from(round_constant) << 24);
                round_constant = field_product(round_constant, 2);
            }
            words[i] = words[i - 4] ^ word;
        }
        Cipher { table, words }
    }

    pub fn key_schedule(&self) -> [u32; 44] {
        self.words
    }

    pub fn encrypt_block(&self, input: [u8; 16]) -> [u8; 16] {
        let mut state: State = [[0; 4]; 4];
        for (i, byte) in input.into_iter().enumerate() {
            state[i % 4][i / 4] = byte;
        }
        add_round_key(&mut state, &self.words[0..4]);
        for round in 1..=10 {
            for row in state.iter_mut() {
                *row = row.map(|byte| self.table[byte as usize]);
            }
            for (shift, row) in state.iter_mut().enumerate() {
                row.rotate_left(shift);
            }
            if round < 10 {
                let old = state;
                for (row, mixed) in state.iter_mut().enumerate() {
                    *mixed = std::array::from_fn(|column| {
                        field_product(2, old[row][column])
                            ^ field_product(3, old[(row + 1) % 4][column])
                            ^ old[(row + 2) % 4][column]
                            ^ old[(row + 3) % 4][column]
                    });
                }
            }
            add_round_key(&mut state, &self.words[4 * round..4 * round + 4]);
        }
        std::array::from_fn(|i| state[i % 4][i / 4])
    }

    pub fn ecb_encrypt(&self, plaintext: &[[u8; 16]]) -> Vec<[u8; 16]> {
        plaintext
            .iter()
            .map(|&block| self.encrypt_block(block))
            .collect()
    }

    pub fn cbc_encrypt(&self, iv: [u8; 16], plaintext: &[[u8; 16]]) -> Vec<[u8; 16]> {
        let mut previous = iv;
        plaintext
            .iter()
            .map(|&block| {
                previous = self.encrypt_block(xor_blocks(block, previous));
                previous
            })
            .collect()
    }
}

pub fn xor_blocks(a: [u8; 16], b: [u8; 16]) -> [u8; 16] {
    (u128::from_be_bytes(a) ^ u128::from_be_bytes(b)).to_be_bytes()
}

pub fn blocks_of(bytes: &[u8]) -> Vec<[u8; 16]> {
    assert!(bytes.len().is_multiple_of(16));
    bytes
        .chunks(16)
        .map(|chunk| chunk.try_into().unwrap())
        .collect()
}

pub struct Report {
    pub time_class: ComplexityClass,
    pub exact_time: String,
    pub space_class: ComplexityClass,
    pub exact_space: String,
    pub cardinality: String,
    pub collects_input: bool,
    pub stages: Vec<String>,
}

fn report(source: &str, sizes: &InputSizes) -> Report {
    let analysis = marigold_analyze_with_sizes(source, sizes).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    assert_eq!(analysis.program.streams.len(), 1);
    let stream = &analysis.program.streams[0];
    Report {
        time_class: stream.time_class.clone(),
        exact_time: stream.exact_time.to_string(),
        space_class: stream.space_class.clone(),
        exact_space: stream.exact_space.to_string(),
        cardinality: stream.cardinality.to_string(),
        collects_input: stream.collects_input,
        stages: analysis.streams[0]
            .stages
            .iter()
            .map(|stage| {
                let count = &stage.resolution;
                let hi = count
                    .hi()
                    .map_or("unbounded".to_string(), |hi| hi.to_string());
                format!("{}: {} to {}", stage.stage, count.lo(), hi)
            })
            .collect(),
    }
}

pub fn analyze_with_input_bound_to_n(source: &str) -> Report {
    report(source, &InputSizes::new().bind(0, "n").unwrap())
}

pub fn analyze_without_inputs(source: &str) -> Report {
    report(source, &InputSizes::new())
}

pub const AES_FUNCTION_TEST_KEY: [u8; 16] = [
    0x2b, 0x7e, 0x15, 0x16, 0x28, 0xae, 0xd2, 0xa6, 0xab, 0xf7, 0x15, 0x88, 0x09, 0xcf, 0x4f, 0x3c,
];

macro_rules! aes_function_tests {
    ($program:path) => {
        mod aes_functions {
            use super::common;
            use common::AES_FUNCTION_TEST_KEY;
            use $program::{
                add_round_key, block_bytes, double, hex_digit, inverse_cipher, inverse_mix_columns,
                inverse_s_box, inverse_shift_rows, key, multiply, round_keys, s_box,
            };

            #[test]
            fn key_is_the_sp_800_38a_example_key() {
                assert_eq!(
                    AES_FUNCTION_TEST_KEY.to_vec(),
                    common::unhex(common::SP_800_38A_KEY)
                );
                assert_eq!(
                    key(),
                    AES_FUNCTION_TEST_KEY,
                    "{}",
                    common::sp_800_38a("F.1.2")
                );
            }

            #[test]
            fn inverts_the_cipher_example_of_fips_197_appendix_b() {
                let input = common::block(common::FIPS_197_APPENDIX_B_INPUT);
                let output = common::block(common::FIPS_197_APPENDIX_B_OUTPUT);
                assert_eq!(
                    inverse_cipher(output, &round_keys(AES_FUNCTION_TEST_KEY)),
                    input,
                    "{}",
                    common::fips_197("B")
                );
            }

            #[test]
            fn expands_the_key_of_fips_197_appendix_a_1() {
                let keys = round_keys(AES_FUNCTION_TEST_KEY);
                assert_eq!(keys[0], AES_FUNCTION_TEST_KEY);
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
            fn key_expansion_matches_the_word_schedule_of_the_test_cipher() {
                let mut random = common::Lcg::new(52);
                for _ in 0..50 {
                    let key = random.block();
                    let words = common::Cipher::new(key).key_schedule();
                    let flat: Vec<u8> = words.iter().flat_map(|word| word.to_be_bytes()).collect();
                    assert_eq!(round_keys(key).concat(), flat);
                }
            }

            #[test]
            fn the_test_cipher_reproduces_the_published_encryptions() {
                let plaintext = common::SP_800_38A_PLAINTEXT.map(common::block);
                assert_eq!(
                    common::Cipher::new(AES_FUNCTION_TEST_KEY).ecb_encrypt(&plaintext),
                    common::SP_800_38A_F_1_ECB_CIPHERTEXT.map(common::block),
                    "{}",
                    common::sp_800_38a("F.1.1")
                );
                assert_eq!(
                    common::Cipher::new(AES_FUNCTION_TEST_KEY)
                        .encrypt_block(common::block(common::FIPS_197_APPENDIX_B_INPUT)),
                    common::block(common::FIPS_197_APPENDIX_B_OUTPUT),
                    "{}",
                    common::fips_197("B")
                );
            }

            #[test]
            fn substitution_tables_follow_the_definition_in_fips_197_section_5_1_1() {
                let table = s_box();
                let inverse = inverse_s_box();
                for byte in 0..=255u8 {
                    assert_eq!(table[byte as usize], common::substitution(byte), "{byte}");
                    assert_eq!(inverse[common::substitution(byte) as usize], byte, "{byte}");
                }
            }

            #[test]
            fn multiplication_is_the_field_product_of_fips_197_section_4_2() {
                for a in 0..=255u8 {
                    assert_eq!(double(a), common::field_product(a, 2), "{a}");
                    for b in 0..=255u8 {
                        assert_eq!(multiply(a, b), common::field_product(a, b), "{a} {b}");
                    }
                }
            }

            #[test]
            fn inverse_shift_rows_moves_row_r_right_by_r_columns() {
                let numbered: [u8; 16] = std::array::from_fn(|i| i as u8);
                assert_eq!(
                    inverse_shift_rows(numbered),
                    [0, 13, 10, 7, 4, 1, 14, 11, 8, 5, 2, 15, 12, 9, 6, 3]
                );
            }

            #[test]
            fn inverse_mix_columns_undoes_round_1_of_fips_197_appendix_b() {
                let after_mix_columns = common::block("046681e5e0cb199a48f8d37a2806264c");
                let after_shift_rows = common::block("d4bf5d30e0b452aeb84111f11e2798e5");
                assert_eq!(
                    inverse_mix_columns(after_mix_columns),
                    after_shift_rows,
                    "{}",
                    common::fips_197("B")
                );
            }

            #[test]
            fn add_round_key_is_a_bytewise_exclusive_or() {
                let state: [u8; 16] = std::array::from_fn(|i| i as u8);
                let round_key = [0xff; 16];
                assert_eq!(
                    add_round_key(state, round_key),
                    std::array::from_fn(|i| 255 - i as u8)
                );
            }

            #[test]
            fn hexadecimal_digits_are_read_in_either_case() {
                assert_eq!(
                    b"09afAF".map(hex_digit),
                    [0, 9, 10, 15, 10, 15],
                    "RFC 4648, section 8"
                );
                assert_eq!(
                    block_bytes("000102030405060708090A0B0C0D0E0F"),
                    std::array::from_fn(|i| i as u8)
                );
            }

            #[test]
            #[should_panic(expected = "not a hexadecimal digit")]
            fn a_block_with_a_letter_past_f_is_refused() {
                block_bytes("g0000000000000000000000000000000");
            }
        }
    };
}
