#![cfg(feature = "io")]

use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(24))]

    #[test]
    fn agrees_with_a_linear_count_on_any_queries(queries in prop::collection::vec(0u32..70_000, 1..80)) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/binary_search");
        std::fs::create_dir_all(&data).unwrap();
        let rows: String = queries.iter().map(|q| format!("{q}\n")).collect();
        std::fs::write(data.join("queries.csv"), format!("target\n{rows}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        let table: &[u32] = &include!("../data/binary_search/table.rs");
        let expected: Vec<usize> = queries
            .iter()
            .map(|&q| table.iter().filter(|&&entry| entry < q).count())
            .collect();
        prop_assert_eq!(
            algorithms::runtime().block_on(algorithms::binary_search::run()),
            expected
        );
    }
}
