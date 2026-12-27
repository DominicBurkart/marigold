use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let mut group = c.benchmark_group("tsp_simulated_annealing");
    group.sample_size(10);
    group.bench_function("20000_proposals", |b| {
        b.to_async(&rt)
            .iter(algorithms::tsp_simulated_annealing::run);
    });
    group.finish();
}
