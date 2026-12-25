#![cfg(feature = "io")]
#![allow(clippy::type_complexity, clippy::boxed_local)]

program!("kruskal" => Box<(u64, Vec<(usize, usize)>)>);

pub mod oracle {
    pub fn components(vertices: usize, edges: &[(usize, usize, u64)]) -> Vec<usize> {
        let mut label: Vec<usize> = (0..vertices).collect();
        for _ in 0..vertices {
            for &(u, v, _) in edges {
                let low = label[u].min(label[v]);
                label[u] = low;
                label[v] = low;
            }
        }
        label
    }

    pub fn prim(edges: &[(usize, usize, u64)]) -> u64 {
        let vertices = edges
            .iter()
            .map(|&(u, v, _)| u.max(v) + 1)
            .max()
            .unwrap_or(0);
        let mut in_forest = vec![false; vertices];
        let mut total = 0;
        for root in 0..vertices {
            if in_forest[root] {
                continue;
            }
            in_forest[root] = true;
            while let Some(&(u, v, w)) = edges
                .iter()
                .filter(|&&(u, v, _)| in_forest[u] != in_forest[v])
                .min_by_key(|&&(_, _, w)| w)
            {
                in_forest[u] = true;
                in_forest[v] = true;
                total += w;
            }
        }
        total
    }

    pub fn check(
        edges: &[(usize, usize, u64)],
        total: u64,
        chosen: &[(usize, usize)],
    ) -> Result<(), String> {
        let vertices = edges
            .iter()
            .map(|&(u, v, _)| u.max(v) + 1)
            .max()
            .unwrap_or(0);
        let mut unused = edges.to_vec();
        let mut forest = Vec::new();
        for &(u, v) in chosen {
            let position = (0..unused.len())
                .filter(|&i| (unused[i].0, unused[i].1) == (u, v))
                .min_by_key(|&i| unused[i].2)
                .ok_or_else(|| format!("{u}-{v} is not an edge"))?;
            forest.push(unused.swap_remove(position));
        }
        let whole = components(vertices, edges);
        if components(vertices, &forest) != whole {
            return Err("the chosen edges do not span every component".to_string());
        }
        let mut roots = whole.clone();
        roots.sort_unstable();
        roots.dedup();
        if forest.len() != vertices - roots.len() {
            return Err("the chosen edges hold a cycle".to_string());
        }
        let weight: u64 = forest.iter().map(|edge| edge.2).sum();
        if weight != total || total != prim(edges) {
            return Err(format!(
                "reported {total}, chosen {weight}, minimum {}",
                prim(edges)
            ));
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const CSV: &str = include_str!("../data/kruskal/edges.csv");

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

    fn solve() -> (u64, Vec<(usize, usize)>) {
        let mut out = crate::runtime().block_on(run());
        assert_eq!(out.len(), 1);
        let (total, mut chosen) = *out.remove(0);
        chosen.sort_unstable();
        (total, chosen)
    }

    #[test]
    fn result_is_a_minimum_spanning_tree_of_the_shared_graph() {
        let (total, chosen) = solve();
        assert_eq!(chosen.len(), 7);
        assert_eq!(oracle::check(&edges(), total, &chosen), Ok(()));
    }

    #[test]
    fn pinned_edge_set_and_total_weight() {
        assert_eq!(
            solve(),
            (
                53,
                vec![(0, 1), (0, 3), (1, 2), (1, 4), (3, 5), (4, 6), (6, 7)]
            )
        );
    }

    #[test]
    fn equal_weights_are_broken_by_the_endpoints() {
        let (_, chosen) = solve();
        assert!(edges().contains(&(1, 2, 8)) && edges().contains(&(2, 4, 8)));
        assert!(chosen.contains(&(1, 2)));
        assert!(!chosen.contains(&(2, 4)));
    }

    #[test]
    fn cycle_closing_edges_are_rejected() {
        let (_, chosen) = solve();
        for rejected in [(1, 3), (2, 4), (3, 4), (4, 5), (5, 6), (5, 7)] {
            assert!(edges().iter().any(|&(u, v, _)| (u, v) == rejected));
            assert!(!chosen.contains(&rejected));
        }
    }

    #[test]
    fn oracle_rejects_wrong_forests() {
        let triangle = [(0, 1, 1), (1, 2, 2), (0, 2, 3), (3, 4, 1)];
        assert_eq!(oracle::prim(&triangle), 4);
        assert_eq!(
            oracle::check(&triangle, 4, &[(0, 1), (1, 2), (3, 4)]),
            Ok(())
        );
        assert!(oracle::check(&triangle, 5, &[(0, 1), (0, 2), (3, 4)]).is_err());
        assert!(oracle::check(&triangle, 3, &[(0, 1), (1, 2)]).is_err());
        assert!(oracle::check(&triangle, 7, &[(0, 1), (1, 2), (0, 2), (3, 4)]).is_err());
        assert!(oracle::check(&triangle, 3, &[(0, 1), (1, 2), (3, 4)]).is_err());
        assert!(oracle::check(&triangle, 4, &[(0, 1), (1, 2), (2, 3)]).is_err());
    }
}
