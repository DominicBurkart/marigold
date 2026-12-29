#![cfg(feature = "io")]

fn solve(rows: usize) -> std::thread::Result<u64> {
    let edges: String = (0..rows).map(|_| "0,1,1\n").collect();
    std::fs::write("data/kruskal/edges.csv", format!("u,v,weight\n{edges}")).unwrap();
    std::panic::catch_unwind(|| algorithms::runtime().block_on(algorithms::kruskal::run())[0].0)
}

#[test]
fn takes_65535_edges_and_refuses_more_instead_of_dropping_some() {
    let directory = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(directory.path().join("data/kruskal")).unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    assert_eq!(solve(65_535).ok(), Some(1));
    assert!(solve(65_536).is_err());
    assert!(solve(70_000).is_err());
}
