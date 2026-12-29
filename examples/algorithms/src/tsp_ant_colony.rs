#![allow(clippy::type_complexity, clippy::boxed_local)]

program!("tsp_ant_colony" => Box<(Vec<usize>, u32)>);

pub mod oracle {
    const SEED: u64 = 24680;
    const ITERATIONS: u64 = 200;
    const ANTS: u64 = 8;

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

    fn walk(cities: &[(i32, i32)], pheromone: &[Vec<u64>], first: u64) -> Vec<usize> {
        let count = cities.len() as u64;
        let mut tour = vec![(draw(first) % count) as usize];
        for step in 1..count {
            let from = tour[tour.len() - 1];
            let mut total = 0;
            let mut chosen = from;
            for city in (0..cities.len()).filter(|city| !tour.contains(city)) {
                let d = u64::from(distance(cities, from, city)).max(1);
                let weight = pheromone[from][city] * (1_000_000 / (d * d)).max(1);
                total += weight;
                let uniform = draw(first + step * count + city as u64) >> 32;
                if u128::from(uniform) * u128::from(total) < u128::from(weight) << 32 {
                    chosen = city;
                }
            }
            tour.push(chosen);
        }
        tour
    }

    pub fn search(cities: &[(i32, i32)]) -> (Vec<usize>, u32) {
        let count = cities.len();
        let mut pheromone = vec![vec![1000u64; count]; count];
        let mut best: Vec<usize> = (0..count).collect();
        for iteration in 0..ITERATIONS {
            let tours: Vec<Vec<usize>> = (0..ANTS)
                .map(|ant| {
                    let first = (iteration * ANTS + ant) * (count * count) as u64;
                    walk(cities, &pheromone, first)
                })
                .collect();
            for value in pheromone.iter_mut().flatten() {
                *value = (*value * 90 / 100).max(10);
            }
            for tour in tours {
                let deposit = 100000 / u64::from(length(cities, &tour)).max(1);
                for i in 0..count {
                    let (u, v) = (tour[i], tour[(i + 1) % count]);
                    pheromone[u][v] += deposit;
                    pheromone[v][u] += deposit;
                }
                if length(cities, &tour) < length(cities, &best) {
                    best = tour;
                }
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
