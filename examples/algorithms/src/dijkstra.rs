#![cfg(feature = "io")]
#![allow(clippy::type_complexity, clippy::boxed_local)]

program!("dijkstra" => Vec<u64>);

pub mod oracle {
    pub fn bellman_ford(vertices: usize, edges: &[(usize, usize, u64)]) -> Vec<u64> {
        let mut distance = vec![u64::MAX; vertices];
        if let Some(source) = distance.first_mut() {
            *source = 0;
        }
        for _ in 1..vertices {
            for &(u, v, w) in edges {
                for (from, to) in [(u, v), (v, u)] {
                    distance[to] = distance[to].min(distance[from].saturating_add(w));
                }
            }
        }
        distance
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const CSV: &str = include_str!("../data/dijkstra/edges.csv");
    const VERTICES: &str = include_str!("../data/dijkstra/vertices.csv");

    fn edges() -> Vec<(usize, usize, u64)> {
        CSV.lines()
            .skip(1)
            .map(|line| {
                let mut fields = line.split(',').map(|v| v.parse::<u64>().unwrap());
                let mut field = || fields.next().unwrap();
                (field() as usize, field() as usize, field())
            })
            .collect()
    }

    fn vertex_count() -> usize {
        VERTICES.lines().count() - 1
    }

    fn solve() -> Vec<u64> {
        let mut out = crate::runtime().block_on(run());
        assert_eq!(out.len(), 1);
        out.remove(0)
    }

    #[test]
    fn distances_match_bellman_ford_on_the_shared_graph() {
        assert_eq!(solve(), oracle::bellman_ford(vertex_count(), &edges()));
    }

    #[test]
    fn pinned_distances_bind_every_component() {
        assert_eq!(solve(), [0, 3, 1, 8, 11, 9, 8, 15, u64::MAX]);
    }

    #[test]
    fn isolated_vertex_keeps_the_sentinel() {
        assert!(edges().iter().all(|&(u, v, _)| u != 8 && v != 8));
        assert_eq!(solve()[8], u64::MAX);
    }

    #[test]
    fn indirect_paths_beat_direct_edges() {
        let d = solve();
        for edge in [(0, 1, 4), (2, 5, 20), (4, 6, 7), (3, 7, 20)] {
            assert!(edges().contains(&edge));
            assert!(d[edge.0].abs_diff(d[edge.1]) < edge.2);
        }
    }

    #[test]
    fn tied_shortest_paths_and_tied_frontier_vertices() {
        let d = solve();
        assert_eq!(d[1] + 5, d[2] + 7);
        assert_eq!(d[3], 8);
        assert_eq!(d[3], d[6]);
        assert_eq!(d[3] + 3, d[5] + 2);
    }

    #[test]
    fn reverse_direction_relaxation_is_needed() {
        let d = solve();
        assert!(edges().contains(&(5, 6, 1)));
        assert_eq!(d[5], d[6] + 1);
        assert!(d[5] < d[2] + 20);
    }

    #[test]
    fn the_oracle_computes_a_hand_checked_graph() {
        assert_eq!(
            oracle::bellman_ford(4, &[(2, 1, 1), (0, 2, 2), (0, 1, 9)]),
            [0, 3, 2, u64::MAX]
        );
    }
}
