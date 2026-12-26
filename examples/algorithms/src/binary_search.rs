#![cfg(feature = "io")]

program!("binary_search" => usize);

#[cfg(test)]
mod tests {
    use super::*;

    const TABLE: &[u32] = &include!("../data/binary_search/table.rs");
    const QUERIES: &str = include_str!("../data/binary_search/queries.csv");

    fn queries() -> Vec<u32> {
        QUERIES
            .lines()
            .skip(1)
            .map(|line| line.parse().unwrap())
            .collect()
    }

    fn count_below(target: u32) -> usize {
        TABLE.iter().filter(|&&entry| entry < target).count()
    }

    #[test]
    fn every_query_matches_a_linear_count_of_smaller_entries() {
        let expected: Vec<usize> = queries().into_iter().map(count_below).collect();
        assert_eq!(crate::runtime().block_on(run()), expected);
    }

    #[test]
    fn instance_covers_each_boundary_case() {
        assert!(TABLE.windows(2).all(|w| w[0] <= w[1]));
        assert!(queries().len() >= 10_000);
        let queries = queries();
        let (first, last) = (TABLE[0], TABLE[TABLE.len() - 1]);
        assert!(queries.iter().any(|&q| q < first));
        assert!(queries.contains(&first));
        assert!(queries.contains(&last));
        assert!(queries.iter().any(|&q| q > last));
        assert!(queries
            .iter()
            .any(|&q| TABLE.iter().filter(|&&e| e == q).count() > 1));
        assert!(queries
            .iter()
            .any(|&q| q > first && q < last && !TABLE.contains(&q)));
    }
}
