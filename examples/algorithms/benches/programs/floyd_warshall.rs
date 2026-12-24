use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    c.benchmark_group("floyd_warshall")
        .bench_function("10648_triples", |b| {
            b.to_async(&rt).iter(algorithms::floyd_warshall::run);
        });
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
