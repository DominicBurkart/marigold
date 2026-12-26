#![allow(clippy::type_complexity, clippy::boxed_local)]

program!("tsp_simulated_annealing" => Box<(Vec<usize>, u32)>);

pub mod oracle {
    const SEED: u64 = 12345;
    const PROPOSALS: u64 = 20000;

    pub fn length(cities: &[(i32, i32)], tour: &[usize]) -> u32 {
        (0..tour.len())
            .map(|i| distance(cities, tour[i], tour[(i + 1) % tour.len()]))
            .sum()
    }

    fn distance(cities: &[(i32, i32)], a: usize, b: usize) -> u32 {
        cities[a].0.abs_diff(cities[b].0) + cities[a].1.abs_diff(cities[b].1)
    }

    fn draw(counter: u64) -> u64 {
        let mut z = (counter + SEED).wrapping_mul(0x9E3779B97F4A7C15);
        z = (z ^ (z >> 30)).wrapping_mul(0xBF58476D1CE4E5B9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94D049BB133111EB);
        z ^ (z >> 31)
    }

    pub fn search(cities: &[(i32, i32)]) -> (Vec<usize>, u32) {
        let count = cities.len();
        let mut tour: Vec<usize> = (0..count).collect();
        let mut best = tour.clone();
        for round in 0..PROPOSALS {
            let pick = |k| 1 + (draw(round * 3 + k) % (count as u64 - 1)) as usize;
            let (a, b) = (pick(0), pick(1));
            if a == b {
                continue;
            }
            let mut candidate = tour.clone();
            candidate[a.min(b)..=a.max(b)].reverse();
            let delta = f64::from(length(cities, &candidate)) - f64::from(length(cities, &tour));
            let temperature = (30.0 * (PROPOSALS - round) as f64 / PROPOSALS as f64).max(0.0625);
            let uniform = (draw(round * 3 + 2) >> 32) as f64 / 4294967296.0;
            if delta <= 0.0 || uniform < (-delta / temperature).exp() {
                tour = candidate;
            }
            if length(cities, &tour) < length(cities, &best) {
                best = tour.clone();
            }
        }
        let shortest = length(cities, &best);
        (best, shortest)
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
    fn length_is_at_least_the_optimum_and_below_the_identity_tour() {
        let (_, reported) = solve();
        let identity: Vec<usize> = (0..N).collect();
        assert!(reported >= optimum() as u32);
        assert!(reported < oracle::length(cities(), &identity));
    }

    #[test]
    fn matches_the_loop_based_search_on_the_shared_instance() {
        assert_eq!(solve(), oracle::search(cities()));
    }

    #[test]
    fn is_deterministic() {
        assert_eq!(block_on(run()), block_on(run()));
    }
}
