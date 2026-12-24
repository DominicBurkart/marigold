use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    c.benchmark_group("quicksort")
        .bench_function("10201_element_pairs", |b| {
            b.to_async(&rt).iter(algorithms::quicksort::run);
        });
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
