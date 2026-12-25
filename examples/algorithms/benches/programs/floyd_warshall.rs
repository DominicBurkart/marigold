use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    c.bench_function("floyd_warshall", |b| {
        b.to_async(&rt).iter(algorithms::floyd_warshall::run);
    });
}
