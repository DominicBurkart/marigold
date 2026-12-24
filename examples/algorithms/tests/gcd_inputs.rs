#![cfg(feature = "io")]

use proptest::prelude::*;

proptest! {
    #![proptest_config(ProptestConfig::with_cases(24))]

    #[test]
    fn agrees_with_a_common_divisor_search_on_any_pairs(pairs in prop::collection::vec((0u32..400, 0u32..400), 1..40)) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/gcd");
        std::fs::create_dir_all(&data).unwrap();
        let rows: String = pairs.iter().map(|(a, b)| format!("{a},{b}\n")).collect();
        std::fs::write(data.join("pairs.csv"), format!("a,b\n{rows}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        let expected: Vec<u32> = pairs
            .iter()
            .map(|&(a, b)| match a.max(b) {
                0 => 0,
                largest => (1..=largest)
                    .rev()
                    .find(|d| a % d == 0 && b % d == 0)
                    .unwrap(),
            })
            .collect();
        prop_assert_eq!(
            algorithms::runtime().block_on(algorithms::gcd::run()),
            expected
        );
    }
}
