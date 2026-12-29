use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    c.benchmark_group("knapsack")
        .bench_function("10020_cells", |b| {
            b.to_async(&rt).iter(algorithms::knapsack::run);
        });
}
