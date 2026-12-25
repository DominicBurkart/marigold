use criterion::Criterion;

pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let mut group = c.benchmark_group("tsp_held_karp");
    group.sample_size(10);
    group.bench_function("102400_transitions", |b| {
        b.to_async(&rt).iter(algorithms::tsp_held_karp::run);
    });
    group.finish();
}
