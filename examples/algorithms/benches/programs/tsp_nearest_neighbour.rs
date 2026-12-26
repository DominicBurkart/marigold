use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let mut group = c.benchmark_group("tsp_constructive");
    group.sample_size(10);
    group.bench_function("tsp_nearest_neighbour", |b| {
        b.to_async(&rt).iter(algorithms::tsp_nearest_neighbour::run);
    });
    group.finish();
}
