use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let directory = tempfile::tempdir().unwrap();
    let data = directory.path().join("data/tsp");
    std::fs::create_dir_all(&data).unwrap();
    let rows: String = (0..100i32)
        .map(|i| {
            let step = (i + 3) / 4;
            let (x, y) = [(step, 0), (-step, 0), (0, step), (0, -step)][(i % 4) as usize];
            format!("{i},{x},{y}\n")
        })
        .collect();
    std::fs::write(data.join("cities.csv"), format!("id,x,y\n{rows}")).unwrap();
    let home = std::env::current_dir().unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    let mut group = c.benchmark_group("tsp_christofides");
    group.sample_size(10);
    group.bench_function("10000_pairs", |b| {
        b.to_async(&rt).iter(algorithms::tsp_christofides::run);
    });
    group.finish();
    std::env::set_current_dir(home).unwrap();
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
