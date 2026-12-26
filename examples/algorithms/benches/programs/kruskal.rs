use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    c.bench_function("kruskal", |b| {
        b.to_async(&rt).iter(algorithms::kruskal::run);
    });
}
