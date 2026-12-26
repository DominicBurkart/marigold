#![cfg(feature = "io")]

use proptest::prelude::*;

fn solve(edges: &[(usize, usize, u64)]) -> (u64, Vec<(usize, usize)>) {
    let directory = tempfile::tempdir().unwrap();
    let data = directory.path().join("data/kruskal");
    std::fs::create_dir_all(&data).unwrap();
    let rows: String = edges
        .iter()
        .map(|(u, v, w)| format!("{u},{v},{w}\n"))
        .collect();
    std::fs::write(data.join("edges.csv"), format!("u,v,weight\n{rows}")).unwrap();
    std::env::set_current_dir(directory.path()).unwrap();
    let mut out = algorithms::runtime().block_on(algorithms::kruskal::run());
    assert_eq!(out.len(), 1);
    *out.remove(0)
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn finds_a_minimum_spanning_forest_of_any_graph(
        edges in prop::collection::vec((0..10usize, 0..10usize, 0..6u64), 1..30)
    ) {
        let (total, chosen) = solve(&edges);
        prop_assert_eq!(
            algorithms::kruskal::oracle::check(&edges, total, &chosen),
            Ok(())
        );
    }
}
