#![cfg(feature = "io")]

use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(48))]

    #[test]
    fn sorts_any_values(mut values in prop::collection::vec(0u32..20, 1..40), order in 0..3u8) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/quicksort");
        std::fs::create_dir_all(&data).unwrap();
        match order {
            1 => values.sort(),
            2 => values.sort_by(|a, b| b.cmp(a)),
            _ => {}
        }
        let rows: String = values
            .iter()
            .enumerate()
            .map(|(position, value)| format!("{position},{value}\n"))
            .collect();
        std::fs::write(data.join("values.csv"), format!("position,value\n{rows}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        values.sort();
        prop_assert_eq!(
            algorithms::runtime().block_on(algorithms::quicksort::run()),
            vec![values]
        );
    }
}
