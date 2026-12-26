use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let directory = tempfile::tempdir().unwrap();
    let data = directory.path().join("data/kruskal");
    std::fs::create_dir_all(&data).unwrap();
    let edges: String = (1..=10_000u64)
        .map(|i| {
            let v = if i < 2000 { i } else { (i * 7919) % 2000 };
            let u = (i * 104_729) % v.max(1);
            format!("{u},{v},{}\n", (i * 48_271) % 65_537)
        })
        .collect();
    std::fs::write(data.join("edges.csv"), format!("u,v,weight\n{edges}")).unwrap();
    let home = std::env::current_dir().unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    let mut group = c.benchmark_group("kruskal");
    group.sample_size(10);
    group.bench_function("10000_edges", |b| {
        b.to_async(&rt).iter(algorithms::kruskal::run);
    });
    group.finish();
    std::env::set_current_dir(home).unwrap();
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
