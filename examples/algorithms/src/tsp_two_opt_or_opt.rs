program!("tsp_two_opt_or_opt" => Box<(Vec<usize>, u32)>);

pub mod oracle {
    pub fn length(cities: &[(i32, i32)], tour: &[usize]) -> u32 {
        (0..tour.len())
            .map(|i| {
                let (a, b) = (cities[tour[i]], cities[tour[(i + 1) % tour.len()]]);
                a.0.abs_diff(b.0) + a.1.abs_diff(b.1)
            })
            .sum()
    }

    pub fn seeded_start(count: usize) -> Vec<usize> {
        let mut tour: Vec<usize> = (0..count).collect();
        let mut seed = 982u64;
        for i in (1..count).rev() {
            seed = (seed * 1103515245 + 12345) % 2147483648;
            tour.swap(i, 1 + ((seed >> 16) as usize) % i);
        }
        tour
    }

    pub fn neighbours(tour: &[usize]) -> Vec<Vec<usize>> {
        let count = tour.len();
        let mut all = Vec::new();
        for i in 1..count - 1 {
            for j in i + 1..count {
                let mut reversed = tour.to_vec();
                reversed[i..=j].reverse();
                all.push(reversed);
            }
        }
        for segment in 1..=3 {
            for start in 1..=count - segment {
                for gap in 1..=count - segment {
                    for reverse in [false, true] {
                        let mut rest = tour.to_vec();
                        let mut moved: Vec<usize> = rest.drain(start..start + segment).collect();
                        if reverse {
                            moved.reverse();
                        }
                        for (offset, city) in moved.into_iter().enumerate() {
                            rest.insert(gap + offset, city);
                        }
                        all.push(rest);
                    }
                }
            }
        }
        all
    }

    pub fn best_improvement(cities: &[(i32, i32)], rounds: usize) -> Vec<usize> {
        let mut tour = seeded_start(cities.len());
        for _ in 0..rounds {
            let mut best = tour.clone();
            for candidate in neighbours(&tour) {
                if length(cities, &candidate) < length(cities, &best) {
                    best = candidate;
                }
            }
            tour = best;
        }
        tour
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::block_on;
    use crate::tsp::{cities, optimum, N};

    fn solve() -> (Vec<usize>, u32) {
        let mut out = block_on(run());
        assert_eq!(out.len(), 1);
        *out.remove(0)
    }

    #[test]
    fn returns_every_city_exactly_once_with_its_length() {
        let (tour, reported) = solve();
        let mut sorted = tour.clone();
        sorted.sort();
        assert_eq!(sorted, (0..N).collect::<Vec<_>>());
        assert_eq!(reported, oracle::length(cities(), &tour));
    }

    #[test]
    fn length_is_at_least_the_optimum_and_below_the_seeded_start() {
        let (_, reported) = solve();
        assert!(reported >= optimum() as u32);
        assert!(reported < oracle::length(cities(), &oracle::seeded_start(N)));
    }

    #[test]
    fn matches_the_best_improvement_search_which_converges_before_the_round_cap() {
        let converged = oracle::best_improvement(cities(), 30);
        assert_eq!(converged, oracle::best_improvement(cities(), 29));
        assert_eq!(solve().0, converged);
    }

    #[test]
    fn result_is_a_two_opt_and_or_opt_local_optimum() {
        let (tour, reported) = solve();
        for candidate in oracle::neighbours(&tour) {
            assert!(oracle::length(cities(), &candidate) >= reported);
        }
    }

    #[test]
    fn is_deterministic() {
        assert_eq!(block_on(run()), block_on(run()));
    }
}
