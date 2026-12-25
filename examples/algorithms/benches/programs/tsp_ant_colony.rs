use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let mut group = c.benchmark_group("tsp_ant_colony");
    group.sample_size(10);
    group.bench_function("160000_candidates", |b| {
        b.to_async(&rt).iter(algorithms::tsp_ant_colony::run);
    });
    group.finish();
}
