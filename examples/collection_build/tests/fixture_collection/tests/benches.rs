use criterion::Criterion;

include!(concat!(env!("OUT_DIR"), "/discovered_benches.rs"));

#[test]
fn the_generated_bench_list_compiles() {
    let benches: fn(&mut Criterion) = bench_discovered_programs;
    let _ = benches;
}
