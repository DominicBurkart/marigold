#![cfg(feature = "io")]

program!("floyd_warshall" => Vec<Vec<u32>>);

#[cfg(test)]
mod tests {
    use super::*;

    const EDGES: &[(usize, usize, u32)] = &include!("../data/floyd_warshall/edges.rs");
    const VERTICES: &str = include_str!("../data/floyd_warshall/vertices.csv");

    fn bellman_ford(order: usize, source: usize) -> Vec<u32> {
        let mut distances = vec![u32::MAX; order];
        distances[source] = 0;
        for _ in 1..order {
            for &(from, to, weight) in EDGES {
                distances[to] = distances[to].min(distances[from].saturating_add(weight));
            }
        }
        distances
    }

    fn order() -> usize {
        VERTICES.lines().skip(1).count()
    }

    #[test]
    fn matches_bellman_ford_from_every_source() {
        let expected: Vec<Vec<u32>> = (0..order())
            .map(|source| bellman_ford(order(), source))
            .collect();
        assert_eq!(crate::runtime().block_on(run()), vec![expected]);
    }

    #[test]
    fn every_listed_vertex_is_a_matrix_index() {
        let ids: Vec<usize> = VERTICES
            .lines()
            .skip(1)
            .map(|line| line.parse().unwrap())
            .collect();
        assert_eq!(ids, (0..order()).collect::<Vec<_>>());
        let last = EDGES.iter().map(|e| e.0.max(e.1)).max().unwrap();
        assert_eq!(last + 1, order());
    }

    #[test]
    fn instance_has_unreachable_pairs_and_paths_longer_than_two_edges() {
        let rows: Vec<Vec<u32>> = (0..order()).map(|s| bellman_ford(order(), s)).collect();
        assert!(rows.iter().flatten().any(|&d| d == u32::MAX));
        let direct = |a: usize, b: usize| {
            EDGES
                .iter()
                .filter(|e| e.0 == a && e.1 == b)
                .map(|e| e.2)
                .min()
                .unwrap_or(u32::MAX)
        };
        assert!((0..order()).any(|a| (0..order()).any(|b| {
            let two = (0..order())
                .map(|k| direct(a, k).saturating_add(direct(k, b)))
                .min()
                .unwrap();
            a != b && rows[a][b] < two.min(direct(a, b))
        })));
    }
}
