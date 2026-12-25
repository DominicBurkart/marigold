#![allow(dead_code)]

use std::fs;
use std::path::Path;

use marigold_grammar::complexity::ComplexityClass;
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::InputSizes;
use proptest::test_runner::{Config, RngSeed};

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
    if std::env::var_os("RFC_SERIES_WRITE_INSTANCES").is_some() {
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

pub struct Report {
    pub time_class: ComplexityClass,
    pub exact_time: String,
    pub space_class: ComplexityClass,
    pub exact_space: String,
    pub cardinality: String,
    pub stages: Vec<String>,
}

pub fn analyze_with_input_bound_to_n(source: &str) -> Report {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    let analysis = marigold_analyze_with_sizes(source, &sizes).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    assert_eq!(analysis.program.streams.len(), 1);
    let stream = &analysis.program.streams[0];
    Report {
        time_class: stream.time_class.clone(),
        exact_time: stream.exact_time.to_string(),
        space_class: stream.space_class.clone(),
        exact_space: stream.exact_space.to_string(),
        cardinality: stream.cardinality.to_string(),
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
