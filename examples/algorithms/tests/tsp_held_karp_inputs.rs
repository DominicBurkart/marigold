use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(12))]

    #[test]
    fn finds_the_optimum_of_any_ten_city_instance(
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
        prop_assert_eq!(
            algorithms::block_on(algorithms::tsp_held_karp::run()),
            vec![algorithms::tsp_held_karp::oracle::every_tour(&cities)]
        );
    }
}
