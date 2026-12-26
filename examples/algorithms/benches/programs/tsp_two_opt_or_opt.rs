use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let mut group = c.benchmark_group("tsp_two_opt_or_opt");
    group.sample_size(10);
    group.bench_function("24000_moves", |b| {
        b.to_async(&rt).iter(algorithms::tsp_two_opt_or_opt::run);
    });
    group.finish();
}
