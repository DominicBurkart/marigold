#![allow(dead_code)]

use std::fs;
use std::path::Path;

use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::InputSizes;
use proptest::test_runner::{Config, RngSeed};

pub const WRITE_INSTANCES: &str = "CORMODE_YI_SUMMARIES_WRITE_INSTANCES";

pub const GOLDEN_GAMMA: u64 = 0x9e37_79b9_7f4a_7c15;

pub fn cases(cases: u32) -> Config {
    Config {
        cases,
        failure_persistence: None,
        rng_seed: RngSeed::Fixed(2020),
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
        self.state = self.state.wrapping_add(GOLDEN_GAMMA);
        let mut z = self.state;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^ (z >> 31)
    }

    pub fn below(&mut self, bound: u64) -> u64 {
        self.next() % bound
    }

    pub fn outputs(seed: u64, count: usize) -> Vec<u64> {
        let mut generator = SplitMix64::new(seed);
        (0..count).map(|_| generator.next()).collect()
    }
}

pub fn mean_and_variance(samples: &[f64]) -> (f64, f64) {
    let count = samples.len() as f64;
    let mean = samples.iter().sum::<f64>() / count;
    let squares = samples
        .iter()
        .map(|sample| (sample - mean) * (sample - mean))
        .sum::<f64>();
    (mean, squares / (count - 1.0))
}

pub fn skewed_keys(seed: u64, rows: usize, widest_bits: u64) -> Vec<u32> {
    let mut generator = SplitMix64::new(seed);
    (0..rows)
        .map(|_| {
            let bits = generator.below(widest_bits + 1);
            generator.below(1 << bits) as u32
        })
        .collect()
}

pub fn shuffled(seed: u64, mut values: Vec<u32>) -> Vec<u32> {
    let mut generator = SplitMix64::new(seed);
    for last in (1..values.len()).rev() {
        values.swap(last, generator.below(last as u64 + 1) as usize);
    }
    values
}

pub fn rows(header: &str, rows: impl IntoIterator<Item = String>) -> String {
    let mut text = format!("{header}\n");
    for row in rows {
        text.push_str(&row);
        text.push('\n');
    }
    text
}

pub fn column(header: &str, values: &[u32]) -> String {
    rows(header, values.iter().map(|value| value.to_string()))
}

pub fn numbered(header: &str, values: &[u32]) -> String {
    rows(
        header,
        values
            .iter()
            .enumerate()
            .map(|(position, value)| format!("{position},{value}")),
    )
}

pub fn pairs(header: &str, values: &[(u32, u32)]) -> String {
    rows(header, values.iter().map(|(a, b)| format!("{a},{b}")))
}

pub fn read_pairs(dir: &Path, file: &str, header: &str) -> Vec<(u32, u32)> {
    let text = fs::read_to_string(dir.join(file)).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some(header));
    lines
        .map(|line| {
            let (a, b) = line.split_once(',').unwrap();
            (a.parse().unwrap(), b.parse().unwrap())
        })
        .collect()
}

pub fn read_column(dir: &Path, file: &str, header: &str) -> Vec<u32> {
    let text = fs::read_to_string(dir.join(file)).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some(header));
    lines.map(|line| line.parse().unwrap()).collect()
}

pub fn read_numbered(dir: &Path, file: &str, header: &str) -> Vec<u32> {
    read_pairs(dir, file, header)
        .iter()
        .enumerate()
        .map(|(row, &(position, value))| {
            assert_eq!(position as usize, row);
            value
        })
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
