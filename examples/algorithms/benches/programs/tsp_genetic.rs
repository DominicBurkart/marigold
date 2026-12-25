use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let mut group = c.benchmark_group("tsp_genetic");
    group.sample_size(10);
    group.bench_function("24000_genes", |b| {
        b.to_async(&rt).iter(algorithms::tsp_genetic::run);
    });
    group.finish();
}
