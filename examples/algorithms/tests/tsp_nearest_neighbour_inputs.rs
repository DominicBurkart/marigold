#![cfg(feature = "io")]

use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn takes_the_nearest_unvisited_city_on_any_instance(
        (cities, order) in prop::collection::vec((0..6i32, 0..6i32), 2..14).prop_flat_map(|cities| {
            let ids = (0..cities.len()).collect::<Vec<_>>();
            (Just(cities), Just(ids).prop_shuffle())
        })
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
        let mut out = algorithms::runtime().block_on(algorithms::tsp_nearest_neighbour::run());
        prop_assert_eq!(out.len(), 1);
        let (tour, length) = *out.remove(0);
        prop_assert_eq!(
            algorithms::tsp_nearest_neighbour::oracle::check(&cities, order[0], &tour, length),
            Ok(())
        );
    }
}
