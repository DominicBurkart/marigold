use criterion::Criterion;

#[cfg(feature = "io")]
pub fn bench(c: &mut Criterion) {
    let rt = algorithms::runtime();
    let directory = tempfile::tempdir().unwrap();
    let data = directory.path().join("data/dijkstra");
    std::fs::create_dir_all(&data).unwrap();
    let vertices: String = (0..100).map(|id| format!("{id}\n")).collect();
    std::fs::write(data.join("vertices.csv"), format!("id\n{vertices}")).unwrap();
    let edges: String = (1..100)
        .flat_map(|v| [(v / 2, v), ((v * 37) % 100, v), ((v * 53) % 100, v)])
        .map(|(u, v)| format!("{u},{v},{}\n", (u * 31 + v * 17) % 97 + 1))
        .collect();
    std::fs::write(data.join("edges.csv"), format!("u,v,weight\n{edges}")).unwrap();
    let home = std::env::current_dir().unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    let mut group = c.benchmark_group("dijkstra");
    group.sample_size(10);
    group.bench_function("10000_vertex_pairs", |b| {
        b.to_async(&rt).iter(algorithms::dijkstra::run);
    });
    group.finish();
    std::env::set_current_dir(home).unwrap();
}

#[cfg(not(feature = "io"))]
pub fn bench(_: &mut Criterion) {}
