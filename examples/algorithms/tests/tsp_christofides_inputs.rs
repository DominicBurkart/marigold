#![cfg(feature = "io")]

use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn performs_christofides_steps_on_any_instance(
        cities in prop::collection::vec((0..6i32, 0..6i32), 2..12)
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
        let mut out = algorithms::runtime().block_on(algorithms::tsp_christofides::run());
        prop_assert_eq!(out.len(), 1);
        let (tour, tree, matching) = *out.remove(0);
        prop_assert_eq!(
            algorithms::tsp_christofides::oracle::check(&cities, &tour, &tree, &matching),
            Ok(())
        );
    }
}
