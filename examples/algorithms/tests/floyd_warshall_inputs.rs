#![cfg(feature = "io")]

use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(12))]

    #[test]
    fn gives_the_same_distances_in_any_vertex_order(ids in Just((0..22usize).collect::<Vec<_>>()).prop_shuffle()) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/floyd_warshall");
        std::fs::create_dir_all(&data).unwrap();
        let rows: String = ids.iter().map(|id| format!("{id}\n")).collect();
        std::fs::write(data.join("vertices.csv"), format!("id\n{rows}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        let edges: &[(usize, usize, u32)] = &include!("../data/floyd_warshall/edges.rs");
        let result = algorithms::runtime().block_on(algorithms::floyd_warshall::run());
        prop_assert_eq!(result[0].len(), ids.len());
        for (source, row) in result[0].iter().enumerate() {
            prop_assert_eq!(row[source], 0);
            for &(from, to, weight) in edges {
                prop_assert!(row[to] <= row[from].saturating_add(weight));
            }
            for (target, &distance) in row.iter().enumerate() {
                let witnessed = edges.iter().any(|&(from, to, weight)| {
                    to == target && row[from].saturating_add(weight) == distance
                });
                prop_assert!(target == source || distance == u32::MAX || witnessed);
            }
        }
    }
}
