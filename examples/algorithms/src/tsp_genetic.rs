#![allow(clippy::type_complexity, clippy::boxed_local)]

program!("tsp_genetic" => Box<(Vec<usize>, u32)>);

pub mod oracle {
    const SEED: u64 = 987654322;
    const GENERATIONS: u64 = 150;
    const POPULATION: u64 = 16;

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

    fn crossover(p: &[usize], q: &[usize], lo: usize, hi: usize) -> Vec<usize> {
        let count = p.len();
        let kept = &p[lo..=hi];
        let mut rest = (1..=count)
            .map(|offset| q[(hi + offset) % count])
            .filter(|city| !kept.contains(city));
        let mut child = vec![usize::MAX; count];
        child[lo..=hi].copy_from_slice(kept);
        for offset in 1..count - kept.len() + 1 {
            child[(hi + offset) % count] = rest.next().expect("a city for every gap");
        }
        child
    }

    pub fn search(cities: &[(i32, i32)]) -> (Vec<usize>, u32) {
        let count = cities.len() as u64;
        let mut population: Vec<Vec<usize>> = (0..POPULATION)
            .map(|member| {
                let mut tour: Vec<usize> = (0..cities.len()).collect();
                for i in (1..cities.len()).rev() {
                    let counter = (1 << 40) + member * count + i as u64;
                    tour.swap(i, (draw(counter) % (i as u64 + 1)) as usize);
                }
                tour
            })
            .collect();
        for generation in 0..GENERATIONS {
            let elite = population
                .iter()
                .min_by_key(|tour| length(cities, tour))
                .expect("a population")
                .clone();
            let mut next = vec![elite];
            for child in 1..POPULATION {
                let at = |k| draw((generation * POPULATION + child) * 16 + k);
                let tournament = |k| {
                    let a = &population[(at(k) % POPULATION) as usize];
                    let b = &population[(at(k + 1) % POPULATION) as usize];
                    if length(cities, a) <= length(cities, b) {
                        a
                    } else {
                        b
                    }
                };
                let (x, y) = ((at(4) % count) as usize, (at(5) % count) as usize);
                let mut tour = crossover(tournament(0), tournament(2), x.min(y), x.max(y));
                if at(6) % 100 < 20 {
                    tour.swap((at(7) % count) as usize, (at(8) % count) as usize);
                }
                next.push(tour);
            }
            population = next;
        }
        let best = population
            .into_iter()
            .min_by_key(|tour| length(cities, tour))
            .expect("a population");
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
