#![cfg(feature = "io")]

use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(3))]

    #[test]
    fn finds_the_optimum_of_any_ten_city_instance_in_any_row_order(
        cities in prop::collection::vec((0..100_000_000i32, 0..100_000_000i32), 10),
        order in Just((0..10usize).collect::<Vec<_>>()).prop_shuffle()
    ) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/tsp");
        std::fs::create_dir_all(&data).unwrap();
        let rows: String = order
            .iter()
            .map(|&id| format!("{id},{},{}\n", cities[id].0, cities[id].1))
            .collect();
        std::fs::write(data.join("cities.csv"), format!("id,x,y\n{rows}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        prop_assert_eq!(
            algorithms::runtime().block_on(algorithms::tsp_brute_force::run()),
            vec![algorithms::tsp_brute_force::oracle::subset_dynamic_program(&cities)]
        );
    }
}
