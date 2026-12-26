#![cfg(feature = "io")]

program!("tsp_nearest_neighbour" => Box<(Vec<usize>, u32)>);

pub mod oracle {
    fn dist(a: (i32, i32), b: (i32, i32)) -> u32 {
        a.0.abs_diff(b.0) + a.1.abs_diff(b.1)
    }

    pub fn check(
        cities: &[(i32, i32)],
        start: usize,
        tour: &[usize],
        length: u32,
    ) -> Result<(), String> {
        let mut sorted = tour.to_vec();
        sorted.sort_unstable();
        if sorted != (0..cities.len()).collect::<Vec<_>>() {
            return Err(format!("not a permutation: {tour:?}"));
        }
        if tour.first() != Some(&start) {
            return Err(format!("does not start at city {start}: {tour:?}"));
        }
        for step in 1..tour.len() {
            let from = cities[tour[step - 1]];
            let chosen = (dist(from, cities[tour[step]]), tour[step]);
            if let Some(&better) = tour[step..]
                .iter()
                .find(|&&c| (dist(from, cities[c]), c) < chosen)
            {
                return Err(format!("step {step} skips the nearer city {better}"));
            }
        }
        let closed: u32 = (0..tour.len())
            .map(|i| dist(cities[tour[i]], cities[tour[(i + 1) % tour.len()]]))
            .sum();
        if closed != length {
            return Err(format!("reported {length}, the tour measures {closed}"));
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tsp::{cities, dist, optimum, N};

    fn solve() -> (Vec<usize>, u32) {
        let mut out = crate::runtime().block_on(run());
        assert_eq!(out.len(), 1);
        *out.remove(0)
    }

    #[test]
    fn every_step_takes_the_nearest_unvisited_city_of_the_shared_instance() {
        let (tour, length) = solve();
        assert_eq!(tour.len(), N);
        assert_eq!(oracle::check(cities(), 0, &tour, length), Ok(()));
    }

    #[test]
    fn the_first_step_is_a_tie_that_the_lowest_index_rule_resolves() {
        assert_eq!(dist(0, 1), dist(0, 2));
        assert!((3..N).all(|c| dist(0, c) > dist(0, 1)));
        assert_eq!(solve().0[1], 1);
    }

    #[test]
    fn length_is_at_least_the_optimum() {
        assert!(solve().1 >= optimum() as u32);
    }

    #[test]
    fn is_deterministic() {
        assert_eq!(
            crate::runtime().block_on(run()),
            crate::runtime().block_on(run())
        );
    }

    #[test]
    fn oracle_rejects_wrong_tours() {
        let line = [(0, 0), (1, 0), (3, 0)];
        assert_eq!(oracle::check(&line, 0, &[0, 1, 2], 6), Ok(()));
        assert!(oracle::check(&line, 0, &[0, 2, 1], 6).is_err());
        assert!(oracle::check(&line, 0, &[1, 0, 2], 6).is_err());
        assert!(oracle::check(&line, 0, &[0, 1, 1], 6).is_err());
        assert!(oracle::check(&line, 0, &[0, 1, 2], 5).is_err());
    }
}
