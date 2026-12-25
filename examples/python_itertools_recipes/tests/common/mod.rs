#![allow(dead_code)]

use std::fs;
use std::path::Path;

use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::InputSizes;
use proptest::test_runner::Config;

pub const WRITE_INSTANCES: &str = "PYTHON_ITERTOOLS_RECIPES_WRITE_INSTANCES";

pub struct Generator {
    state: u64,
}

impl Generator {
    pub fn new(seed: u64) -> Self {
        Generator { state: seed }
    }

    fn step(&mut self) -> u64 {
        self.state = self
            .state
            .wrapping_mul(6364136223846793005)
            .wrapping_add(1442695040888963407);
        self.state >> 33
    }

    pub fn between(&mut self, low: i64, high: i64) -> i64 {
        low + (self.step() % (high - low + 1) as u64) as i64
    }
}

pub fn cases(cases: u32) -> Config {
    Config {
        cases,
        failure_persistence: None,
        ..Config::default()
    }
}

pub fn csv(header: &str, rows: impl IntoIterator<Item = String>) -> String {
    let mut text = format!("{header}\n");
    for row in rows {
        text.push_str(&row);
        text.push('\n');
    }
    text
}

pub fn value_rows(values: &[i64]) -> String {
    csv("value", values.iter().map(|value| value.to_string()))
}

pub fn reading_rows(values: &[i64]) -> String {
    csv(
        "position,value",
        values
            .iter()
            .enumerate()
            .map(|(position, value)| format!("{position},{value}")),
    )
}

pub fn letters(text: &str) -> Vec<i64> {
    text.chars().map(|c| c as i64 - 'A' as i64).collect()
}

pub fn table(text: &str, header: &str) -> Vec<Vec<i64>> {
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some(header));
    lines
        .map(|line| line.split(',').map(|cell| cell.parse().unwrap()).collect())
        .collect()
}

pub fn read_values(dir: &Path, file: &str) -> Vec<i64> {
    let text = fs::read_to_string(dir.join(file)).unwrap();
    table(&text, "value").iter().map(|row| row[0]).collect()
}

pub fn read_readings(dir: &Path, file: &str) -> Vec<i64> {
    let text = fs::read_to_string(dir.join(file)).unwrap();
    table(&text, "position,value")
        .iter()
        .enumerate()
        .map(|(position, row)| {
            assert_eq!(row[0], position as i64);
            row[1]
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

pub fn choose(n: u64, k: u64) -> u64 {
    (0..k).fold(1, |count, i| count * (n - i) / (i + 1))
}

#[derive(Debug, PartialEq)]
pub struct Report {
    pub stages: Vec<String>,
    pub time: String,
    pub exact_time: String,
    pub space: String,
    pub exact_space: String,
}

pub fn analyze(source: &str, bound_inputs: usize) -> Report {
    let mut sizes = InputSizes::new();
    if bound_inputs > 0 {
        sizes = sizes.bind(0, "n").unwrap();
    }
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
