use criterion::{criterion_group, criterion_main};

include!(concat!(env!("OUT_DIR"), "/discovered/benches.rs"));

criterion_group!(benches, all);
criterion_main!(benches);
