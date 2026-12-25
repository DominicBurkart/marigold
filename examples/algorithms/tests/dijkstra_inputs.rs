#![cfg(feature = "io")]

use proptest::prelude::*;

fn graph() -> impl Strategy<Value = (usize, Vec<(usize, usize, u64)>)> {
    (1..12usize).prop_flat_map(|vertices| {
        (
            Just(vertices),
            prop::collection::vec((0..vertices, 0..vertices, 0..6u64), 0..30),
        )
    })
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn finds_the_shortest_distances_of_any_graph((vertices, edges) in graph()) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/dijkstra");
        std::fs::create_dir_all(&data).unwrap();
        let ids: String = (0..vertices).map(|id| format!("{id}\n")).collect();
        std::fs::write(data.join("vertices.csv"), format!("id\n{ids}")).unwrap();
        let rows: String = edges
            .iter()
            .map(|(u, v, w)| format!("{u},{v},{w}\n"))
            .collect();
        std::fs::write(data.join("edges.csv"), format!("u,v,weight\n{rows}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        let mut out = algorithms::runtime().block_on(algorithms::dijkstra::run());
        prop_assert_eq!(out.len(), 1);
        prop_assert_eq!(
            out.remove(0),
            algorithms::dijkstra::oracle::bellman_ford(vertices, &edges)
        );
    }
}
