#![cfg(feature = "io")]
#![allow(clippy::type_complexity)]

program!("tsp_christofides" => Box<(Vec<usize>, Vec<(usize, usize)>, Vec<(usize, usize)>)>);

pub mod oracle {
    fn distance(cities: &[(i32, i32)], a: usize, b: usize) -> u32 {
        cities[a].0.abs_diff(cities[b].0) + cities[a].1.abs_diff(cities[b].1)
    }

    pub fn weight(cities: &[(i32, i32)], edges: &[(usize, usize)]) -> u32 {
        edges.iter().map(|&(a, b)| distance(cities, a, b)).sum()
    }

    fn component(parent: &mut [usize], mut city: usize) -> usize {
        while parent[city] != city {
            parent[city] = parent[parent[city]];
            city = parent[city];
        }
        city
    }

    fn kruskal_weight(cities: &[(i32, i32)]) -> u32 {
        let mut edges: Vec<(usize, usize)> = (0..cities.len())
            .flat_map(|a| (a + 1..cities.len()).map(move |b| (a, b)))
            .collect();
        edges.sort_by_key(|&(a, b)| distance(cities, a, b));
        let mut parent: Vec<usize> = (0..cities.len()).collect();
        edges
            .into_iter()
            .filter(|&(a, b)| {
                let (a, b) = (component(&mut parent, a), component(&mut parent, b));
                parent[a] = b;
                a != b
            })
            .map(|(a, b)| distance(cities, a, b))
            .sum()
    }

    pub fn minimum_matching_weight(cities: &[(i32, i32)], vertices: &[usize]) -> u32 {
        let count = vertices.len();
        let mut best = vec![u32::MAX; 1 << count];
        best[0] = 0;
        for matched in 0usize..1 << count {
            if best[matched] == u32::MAX {
                continue;
            }
            for a in (0..count).filter(|a| matched >> a & 1 == 0) {
                for b in (a + 1..count).filter(|b| matched >> b & 1 == 0) {
                    let cost = best[matched] + distance(cities, vertices[a], vertices[b]);
                    let entry = &mut best[matched | 1 << a | 1 << b];
                    *entry = (*entry).min(cost);
                }
            }
        }
        best[(1 << count) - 1]
    }

    fn scanned_tree(cities: &[(i32, i32)], start: usize) -> Vec<(usize, usize)> {
        let mut joined = vec![start];
        let mut tree = Vec::new();
        while joined.len() < cities.len() {
            let (_, from, to) = joined
                .iter()
                .flat_map(|&from| (0..cities.len()).map(move |to| (from, to)))
                .filter(|(_, to)| !joined.contains(to))
                .map(|(from, to)| (distance(cities, from, to), from, to))
                .min()
                .expect("a city outside the tree");
            joined.push(to);
            tree.push((from, to));
        }
        tree
    }

    fn walk(at: usize, unused: &mut Vec<(usize, usize)>, circuit: &mut Vec<usize>) {
        while let Some((next, edge)) = unused
            .iter()
            .enumerate()
            .filter(|(_, &(a, b))| a == at || b == at)
            .map(|(edge, &(a, b))| (a + b - at, edge))
            .min()
        {
            unused.swap_remove(edge);
            walk(next, unused, circuit);
        }
        circuit.push(at);
    }

    fn lowest_neighbour_tour(start: usize, mut edges: Vec<(usize, usize)>) -> Vec<usize> {
        let mut circuit = Vec::new();
        walk(start, &mut edges, &mut circuit);
        let mut tour = Vec::new();
        for city in circuit {
            if !tour.contains(&city) {
                tour.push(city);
            }
        }
        tour
    }

    pub fn check(
        cities: &[(i32, i32)],
        start: usize,
        tour: &[usize],
        tree: &[(usize, usize)],
        matching: &[(usize, usize)],
    ) -> Result<(), String> {
        let count = cities.len();
        let all: Vec<usize> = (0..count).collect();
        let sorted = |mut list: Vec<usize>| {
            list.sort_unstable();
            list
        };
        if sorted(tour.to_vec()) != all {
            return Err(format!("the tour is not a permutation: {tour:?}"));
        }
        let mut parent = all.clone();
        for &(a, b) in tree {
            let (a, b) = (component(&mut parent, a), component(&mut parent, b));
            if a == b {
                return Err("the tree has a cycle".to_string());
            }
            parent[a] = b;
        }
        if tree.len() != count - 1 || weight(cities, tree) != kruskal_weight(cities) {
            return Err(format!("not a minimum spanning tree: {tree:?}"));
        }
        let odd: Vec<usize> = (0..count)
            .filter(|&v| tree.iter().filter(|e| e.0 == v || e.1 == v).count() % 2 == 1)
            .collect();
        if sorted(matching.iter().flat_map(|&(a, b)| [a, b]).collect()) != odd {
            return Err(format!("not a perfect matching of {odd:?}: {matching:?}"));
        }
        if weight(cities, matching) != minimum_matching_weight(cities, &odd) {
            return Err(format!("not a minimum matching: {matching:?}"));
        }
        if tree != scanned_tree(cities, start) {
            return Err(format!("ties not broken towards the lowest ids: {tree:?}"));
        }
        if tour != lowest_neighbour_tour(start, [tree, matching].concat()) {
            return Err(format!(
                "not the lowest-neighbour circuit, shortcut: {tour:?}"
            ));
        }
        let length: u32 = (0..count)
            .map(|i| distance(cities, tour[i], tour[(i + 1) % count]))
            .sum();
        if length > weight(cities, tree) + weight(cities, matching) {
            return Err(format!("shortcutting lengthened the walk: {length}"));
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tsp::{cities, optimum, tour_length};

    type Output = (Vec<usize>, Vec<(usize, usize)>, Vec<(usize, usize)>);

    fn solve() -> Output {
        let mut out = crate::runtime().block_on(run());
        assert_eq!(out.len(), 1);
        *out.remove(0)
    }

    #[test]
    fn performs_christofides_steps_on_the_shared_instance() {
        let (tour, tree, matching) = solve();
        assert_eq!(oracle::check(cities(), 0, &tour, &tree, &matching), Ok(()));
    }

    #[test]
    fn tour_is_within_three_halves_of_the_optimum_and_not_below_it() {
        let length = tour_length(&solve().0);
        assert!(length >= optimum());
        assert!(2 * length <= 3 * optimum());
    }

    #[test]
    fn is_deterministic() {
        assert_eq!(
            crate::runtime().block_on(run()),
            crate::runtime().block_on(run())
        );
    }

    #[test]
    fn oracle_rejects_wrong_steps() {
        let line = [(0, 0), (1, 0), (3, 0), (6, 0)];
        let tree = [(0, 1), (1, 2), (2, 3)];
        let matching = [(0, 3)];
        let tour = [0, 3, 2, 1];
        assert_eq!(oracle::check(&line, 0, &tour, &tree, &matching), Ok(()));
        assert!(oracle::check(&line, 0, &[0, 1, 2, 3], &tree, &matching).is_err());
        assert!(oracle::check(&line, 0, &[0, 3, 2, 2], &tree, &matching).is_err());
        assert!(oracle::check(&line, 0, &tour, &[(0, 1), (1, 2), (0, 3)], &matching).is_err());
        assert!(oracle::check(&line, 0, &tour, &tree, &[(0, 2)]).is_err());
        assert!(oracle::check(&line, 0, &tour, &tree, &[(0, 3), (1, 2)]).is_err());
        assert!(oracle::check(&line, 3, &tour, &tree, &matching).is_err());
        let square = [(0, 0), (1, 0), (0, 1), (1, 1)];
        assert!(oracle::check(
            &square,
            0,
            &[0, 2, 3, 1],
            &[(0, 1), (1, 3), (0, 2)],
            &[(3, 2)]
        )
        .is_err());
    }
}
