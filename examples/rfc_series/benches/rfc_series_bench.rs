use criterion::{criterion_group, criterion_main, Criterion};

include!(concat!(env!("OUT_DIR"), "/discovered_benches.rs"));

criterion_group!(benches, bench_discovered_programs);
criterion_main!(benches);
