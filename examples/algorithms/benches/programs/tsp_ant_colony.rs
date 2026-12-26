use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let mut group = c.benchmark_group("tsp_metaheuristics");
    group.sample_size(10);
    group.bench_function("tsp_ant_colony", |b| {
        b.to_async(&rt).iter(algorithms::tsp_ant_colony::run);
    });
    group.finish();
}
