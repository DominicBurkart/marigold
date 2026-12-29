use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(16))]

    #[test]
    fn matches_the_loop_based_search_on_any_ten_city_instance(
        cities in prop::collection::vec((0..20i32, 0..20i32), 10)
    ) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/tsp");
        std::fs::create_dir_all(&data).unwrap();
        let rows: String = cities
            .iter()
            .enumerate()
            .map(|(id, (x, y))| format!("{id},{x},{y}\n"))
            .collect();
        std::fs::write(data.join("cities.csv"), format!("id,x,y\n{rows}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        let mut out = algorithms::block_on(algorithms::tsp_simulated_annealing::run());
        prop_assert_eq!(out.len(), 1);
        prop_assert_eq!(
            *out.remove(0),
            algorithms::tsp_simulated_annealing::oracle::search(&cities)
        );
    }
}
