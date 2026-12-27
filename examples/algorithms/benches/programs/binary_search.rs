use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    c.benchmark_group("binary_search")
        .bench_function("10000_queries", |b| {
            b.to_async(&rt).iter(algorithms::binary_search::run);
        });
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
