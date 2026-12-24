use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    c.benchmark_group("gcd").bench_function("10000_pairs", |b| {
        b.to_async(&rt).iter(algorithms::gcd::run);
    });
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
