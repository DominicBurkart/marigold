use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let directory = tempfile::tempdir().unwrap();
    let data = directory.path().join("data/tsp");
    std::fs::create_dir_all(&data).unwrap();
    let rows: String = (0..100)
        .map(|i| format!("{i},{},{}\n", (i * 37) % 101, (i * 53) % 97))
        .collect();
    std::fs::write(data.join("cities.csv"), format!("id,x,y\n{rows}")).unwrap();
    let home = std::env::current_dir().unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    let mut group = c.benchmark_group("tsp_nearest_neighbour");
    group.sample_size(10);
    group.bench_function("10000_pairs", |b| {
        b.to_async(&rt).iter(algorithms::tsp_nearest_neighbour::run);
    });
    group.finish();
    std::env::set_current_dir(home).unwrap();
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
