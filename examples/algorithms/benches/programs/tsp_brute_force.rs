use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let mut group = c.benchmark_group("tsp_brute_force");
    group.sample_size(10);
    group.bench_function("3628800_tours", |b| {
        b.to_async(&rt).iter(algorithms::tsp_brute_force::run);
    });
    group.finish();
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
