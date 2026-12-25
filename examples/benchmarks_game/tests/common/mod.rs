#![allow(dead_code)]

use std::fs;
use std::path::Path;

use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::InputSizes;
use proptest::test_runner::{Config, RngSeed};
use sha2::{Digest, Sha256};

pub const WRITE_INSTANCES: &str = "BENCHMARKS_GAME_WRITE_INSTANCES";

pub fn seeded(cases: u32, seed: u64) -> Config {
    Config {
        cases,
        rng_seed: RngSeed::Fixed(seed),
        failure_persistence: None,
        ..Config::default()
    }
}

pub fn sha256_hex(bytes: &[u8]) -> String {
    Sha256::digest(bytes)
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect()
}

pub fn assert_instance_is_generated(instance_dir: &str, file: &str, generated: &str) {
    let path = Path::new(instance_dir).join(file);
    if std::env::var_os(WRITE_INSTANCES).is_some() {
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

pub fn instance(file: &str, text: &str) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    fs::write(dir.path().join(file), text).unwrap();
    dir
}

pub fn lines_of_sixty(bases: &[u8]) -> String {
    let mut text = String::new();
    for line in bases.chunks(60) {
        text.push_str(std::str::from_utf8(line).unwrap());
        text.push('\n');
    }
    text
}

pub const REPEATED: &[u8; 287] = b"GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA";

pub const AMBIGUITY_CODES: [(u8, f64); 15] = [
    (b'a', 0.27),
    (b'c', 0.12),
    (b'g', 0.12),
    (b't', 0.27),
    (b'B', 0.02),
    (b'D', 0.02),
    (b'H', 0.02),
    (b'K', 0.02),
    (b'M', 0.02),
    (b'N', 0.02),
    (b'R', 0.02),
    (b'S', 0.02),
    (b'V', 0.02),
    (b'W', 0.02),
    (b'Y', 0.02),
];

pub const HUMAN_FREQUENCIES: [(u8, f64); 4] = [
    (b'a', 0.3029549426680),
    (b'c', 0.1979883004921),
    (b'g', 0.1975473066391),
    (b't', 0.3015094502008),
];

pub const HEADERS: [&str; 3] = [
    ">ONE Homo sapiens alu",
    ">TWO IUB ambiguity codes",
    ">THREE Homo sapiens frequency",
];

pub struct Congruential {
    seed: u64,
}

impl Congruential {
    pub fn new() -> Congruential {
        Congruential { seed: 42 }
    }

    pub fn next_fraction(&mut self) -> f64 {
        self.seed = (self.seed * 3877 + 29573) % 139_968;
        self.seed as f64 / 139_968.0
    }

    pub fn draw(&mut self, alphabet: &[(u8, f64)]) -> u8 {
        let fraction = self.next_fraction();
        let cumulative: Vec<f64> = alphabet
            .iter()
            .scan(0.0, |sum, &(_, probability)| {
                *sum += probability;
                Some(*sum)
            })
            .collect();
        let chosen = cumulative.partition_point(|&bound| bound <= fraction);
        alphabet[chosen.min(alphabet.len() - 1)].0
    }
}

pub fn stepwise_sequences(n: usize) -> [Vec<u8>; 3] {
    stepwise_sequences_from(n, &AMBIGUITY_CODES, &HUMAN_FREQUENCIES)
}

pub fn stepwise_sequences_from(
    n: usize,
    ambiguity_codes: &[(u8, f64)],
    human_frequencies: &[(u8, f64)],
) -> [Vec<u8>; 3] {
    let mut random = Congruential::new();
    let one = REPEATED.iter().copied().cycle().take(2 * n).collect();
    let two = (0..3 * n).map(|_| random.draw(ambiguity_codes)).collect();
    let three = (0..5 * n).map(|_| random.draw(human_frequencies)).collect();
    [one, two, three]
}

pub fn fasta_text(sequences: &[Vec<u8>; 3]) -> String {
    let mut text = String::new();
    for (header, bases) in HEADERS.iter().zip(sequences) {
        text.push_str(header);
        text.push('\n');
        text.push_str(&lines_of_sixty(bases));
    }
    text
}

#[derive(Debug, PartialEq)]
pub struct Report {
    pub stages: Vec<String>,
    pub time: String,
    pub exact_time: String,
    pub space: String,
    pub exact_space: String,
    pub collects_input: bool,
}

pub fn analyze(source: &str, bound_inputs: usize) -> Report {
    let mut sizes = InputSizes::new();
    if bound_inputs > 0 {
        sizes = sizes.bind(0, "n").unwrap();
    }
    let analysis = marigold_analyze_with_sizes(source, &sizes).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    assert_eq!(analysis.program.streams.len(), 1);
    let stream = &analysis.program.streams[0];
    Report {
        stages: analysis.streams[0]
            .stages
            .iter()
            .map(|stage| {
                let low = stage.resolution.lo().to_string();
                match stage.resolution.hi().map(|high| high.to_string()) {
                    Some(high) if high == low => format!("{}: {low}", stage.stage),
                    Some(high) => format!("{}: {low} to {high}", stage.stage),
                    None => format!("{}: {low} or more", stage.stage),
                }
            })
            .collect(),
        time: stream.time_class.to_string(),
        exact_time: stream.exact_time.to_string(),
        space: stream.space_class.to_string(),
        exact_space: stream.exact_space.to_string(),
        collects_input: stream.collects_input,
    }
}
