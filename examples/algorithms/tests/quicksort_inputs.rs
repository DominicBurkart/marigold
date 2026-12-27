#![cfg(feature = "io")]

use proptest::prelude::*;

fn row() -> impl Strategy<Value = [u32; 8]> {
    let values = prop_oneof![
        prop::array::uniform8(0u32..4),
        prop::array::uniform8(any::<u32>()),
    ];
    (values, 0..3u8).prop_map(|(mut values, order)| {
        match order {
            1 => values.sort(),
            2 => values.sort_by(|a, b| b.cmp(a)),
            _ => {}
        }
        values
    })
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(48))]

    #[test]
    fn sorts_any_rows(rows in prop::collection::vec(row(), 1..40)) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/quicksort");
        std::fs::create_dir_all(&data).unwrap();
        let lines: String = rows
            .iter()
            .map(|row| row.map(|value| value.to_string()).join(",") + "\n")
            .collect();
        std::fs::write(data.join("rows.csv"), format!("e0,e1,e2,e3,e4,e5,e6,e7\n{lines}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        let expected: Vec<[u32; 8]> = rows
            .into_iter()
            .map(|mut row| {
                row.sort();
                row
            })
            .collect();
        prop_assert_eq!(
            algorithms::runtime().block_on(algorithms::quicksort::run()),
            expected
        );
    }
}
