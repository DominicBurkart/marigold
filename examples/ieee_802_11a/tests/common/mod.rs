#![allow(dead_code)]

use std::fs;
use std::path::Path;

use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::InputSizes;
use proptest::test_runner::{Config, RngSeed};

pub const WRITE_INSTANCES: &str = "IEEE_802_11A_WRITE_INSTANCES";

pub fn cases(cases: u32) -> Config {
    Config {
        cases,
        failure_persistence: None,
        rng_seed: RngSeed::Fixed(1999),
        ..Config::default()
    }
}

pub struct SplitMix64 {
    state: u64,
}

impl SplitMix64 {
    pub fn new(seed: u64) -> Self {
        SplitMix64 { state: seed }
    }

    pub fn next(&mut self) -> u64 {
        self.state = self.state.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut z = self.state;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^ (z >> 31)
    }

    pub fn below(&mut self, bound: u64) -> u64 {
        self.next() % bound
    }
}

pub fn random_bits(seed: u64, count: usize) -> Vec<u8> {
    let mut generator = SplitMix64::new(seed);
    (0..count).map(|_| generator.below(2) as u8).collect()
}

pub fn csv(header: &str, rows: impl IntoIterator<Item = String>) -> String {
    let mut text = format!("{header}\n");
    for row in rows {
        text.push_str(&row);
        text.push('\n');
    }
    text
}

pub fn bit_rows(bits: &[u8]) -> String {
    csv("value", bits.iter().map(|bit| bit.to_string()))
}

pub fn indexed_rows(bits: &[u8]) -> String {
    csv(
        "index,value",
        bits.iter()
            .enumerate()
            .map(|(index, bit)| format!("{index},{bit}")),
    )
}

pub fn group_rows(bits: &[u8], width: usize, header: &str) -> String {
    assert_eq!(bits.len() % width, 0);
    csv(
        header,
        bits.chunks(width).map(|group| {
            group
                .iter()
                .map(|bit| bit.to_string())
                .collect::<Vec<_>>()
                .join(",")
        }),
    )
}

fn table(text: &str, header: &str) -> Vec<Vec<u32>> {
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some(header));
    lines
        .map(|line| line.split(',').map(|cell| cell.parse().unwrap()).collect())
        .collect()
}

fn bit(cell: u32) -> u8 {
    assert!(cell <= 1, "{cell} is not a bit");
    cell as u8
}

pub fn read_bits(dir: &Path, file: &str) -> Vec<u8> {
    let text = fs::read_to_string(dir.join(file)).unwrap();
    table(&text, "value")
        .iter()
        .map(|row| bit(row[0]))
        .collect()
}

pub fn read_indexed_bits(dir: &Path, file: &str) -> Vec<u8> {
    let text = fs::read_to_string(dir.join(file)).unwrap();
    table(&text, "index,value")
        .iter()
        .enumerate()
        .map(|(index, row)| {
            assert_eq!(row[0], index as u32);
            bit(row[1])
        })
        .collect()
}

pub fn read_groups(dir: &Path, file: &str, header: &str) -> Vec<u8> {
    let text = fs::read_to_string(dir.join(file)).unwrap();
    table(&text, header)
        .iter()
        .flat_map(|row| row.iter().map(|&cell| bit(cell)).collect::<Vec<_>>())
        .collect()
}

pub fn assert_committed(instance_dir: &str, file: &str, generated: &str) {
    let path = Path::new(instance_dir).join(file);
    if std::env::var_os(WRITE_INSTANCES).is_some() {
        fs::create_dir_all(instance_dir).unwrap();
        fs::write(&path, generated).unwrap();
    }
    let committed = fs::read_to_string(&path).unwrap();
    assert!(
        committed == generated,
        "{} is not what its generator writes; run the tests with {WRITE_INSTANCES}=1",
        path.display()
    );
}

pub fn instance(files: &[(&str, String)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    for (file, text) in files {
        fs::write(dir.path().join(file), text).unwrap();
    }
    dir
}

#[derive(Debug, PartialEq)]
pub struct Report {
    pub stages: Vec<String>,
    pub time: String,
    pub exact_time: String,
    pub space: String,
    pub exact_space: String,
}

pub fn analyze(source: &str) -> Report {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    let analysis = marigold_analyze_with_sizes(source, &sizes).unwrap();
    assert_eq!(analysis.streams.len(), 1);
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
    }
}
