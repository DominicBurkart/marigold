#![cfg(feature = "io")]

program!("quicksort" => Vec<u32>);

#[cfg(test)]
mod tests {
    use super::*;

    const VALUES: &str = include_str!("../data/quicksort/values.csv");

    fn values() -> Vec<u32> {
        VALUES
            .lines()
            .skip(1)
            .map(|line| line.split_once(',').unwrap().1.parse().unwrap())
            .collect()
    }

    #[test]
    fn output_is_the_sorted_values() {
        let mut expected = values();
        expected.sort();
        assert_eq!(crate::runtime().block_on(run()), vec![expected]);
    }

    #[test]
    fn instance_is_unsorted_with_duplicates_and_positions_in_row_order() {
        let values = values();
        assert!(values.windows(2).any(|w| w[0] > w[1]));
        let distinct: std::collections::HashSet<_> = values.iter().collect();
        assert!(distinct.len() < values.len());
        for (row, line) in VALUES.lines().skip(1).enumerate() {
            assert_eq!(line.split_once(',').unwrap().0, row.to_string());
        }
        assert!(values.len() * values.len() >= 10_000);
    }
}
