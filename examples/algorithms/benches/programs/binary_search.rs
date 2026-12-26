use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    c.bench_function("binary_search", |b| {
        b.to_async(&rt).iter(algorithms::binary_search::run);
    });
}
