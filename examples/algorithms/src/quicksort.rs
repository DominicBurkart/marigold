#![cfg(feature = "io")]

program!("quicksort" => [u32; 8]);

#[cfg(test)]
mod tests {
    use super::*;

    const ROWS: &str = include_str!("../data/quicksort/rows.csv");

    fn rows() -> Vec<[u32; 8]> {
        ROWS.lines()
            .skip(1)
            .map(|line| {
                let values: Vec<u32> = line.split(',').map(|v| v.parse().unwrap()).collect();
                values.try_into().unwrap()
            })
            .collect()
    }

    #[test]
    fn every_row_matches_slice_sort() {
        let expected: Vec<[u32; 8]> = rows()
            .into_iter()
            .map(|mut row| {
                row.sort();
                row
            })
            .collect();
        assert_eq!(crate::runtime().block_on(run()), expected);
    }

    #[test]
    fn instance_holds_ten_thousand_rows_with_the_boundary_cases() {
        let rows = rows();
        assert!(rows.len() >= 10_000);
        for boundary in [
            [1, 2, 3, 4, 5, 6, 7, 8],
            [8, 7, 6, 5, 4, 3, 2, 1],
            [5; 8],
            [2, 1, 2, 1, 2, 1, 2, 1],
            [u32::MAX, 0, u32::MAX, 0, 1, u32::MAX - 1, 0, u32::MAX],
        ] {
            assert!(rows.contains(&boundary), "{boundary:?}");
        }
    }
}
