use std::sync::OnceLock;

pub const N: usize = 10;

const CSV: &str = include_str!("../data/tsp/cities.csv");

pub fn cities() -> &'static [(i32, i32)] {
    static CITIES: OnceLock<Vec<(i32, i32)>> = OnceLock::new();
    CITIES.get_or_init(|| {
        CSV.lines()
            .skip(1)
            .enumerate()
            .map(|(row, line)| {
                let fields: Vec<i32> = line.split(',').map(|v| v.parse().unwrap()).collect();
                assert_eq!(fields[0] as usize, row, "ids are the row positions");
                (fields[1], fields[2])
            })
            .collect()
    })
}

pub fn dist(a: usize, b: usize) -> i32 {
    let cities = cities();
    (cities[a].0 - cities[b].0).abs() + (cities[a].1 - cities[b].1).abs()
}

pub fn tour_length(tour: &[usize]) -> i32 {
    (0..tour.len())
        .map(|i| dist(tour[i], tour[(i + 1) % tour.len()]))
        .sum()
}

pub fn optimum() -> i32 {
    fn go(tour: &mut Vec<usize>, used: &mut [bool; N], best: &mut i32) {
        if tour.len() == N {
            *best = (*best).min(tour_length(tour));
            return;
        }
        for c in 1..N {
            if !used[c] {
                used[c] = true;
                tour.push(c);
                go(tour, used, best);
                tour.pop();
                used[c] = false;
            }
        }
    }
    let mut best = i32::MAX;
    let mut used = [false; N];
    used[0] = true;
    go(&mut vec![0], &mut used, &mut best);
    best
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::block_on;

    #[allow(clippy::vec_box)]
    fn assert_optimal_tour(mut out: Vec<Box<(Vec<usize>, u32)>>) {
        assert_eq!(out.len(), 1);
        let (tour, length) = *out.remove(0);
        let mut sorted = tour.clone();
        sorted.sort();
        assert_eq!(sorted, (0..N).collect::<Vec<_>>());
        assert_eq!(tour_length(&tour), optimum());
        assert_eq!(length, optimum() as u32);
    }

    #[test]
    fn the_data_file_has_one_row_per_city() {
        assert_eq!(cities().len(), N);
    }

    #[test]
    fn optimum_is_pinned() {
        assert_eq!(optimum(), 84);
    }

    #[test]
    fn simulated_annealing_tour_is_optimal_on_the_shared_cities() {
        assert_optimal_tour(block_on(crate::tsp_simulated_annealing::run()));
    }

    #[test]
    fn genetic_tour_is_optimal_on_the_shared_cities() {
        assert_optimal_tour(block_on(crate::tsp_genetic::run()));
    }

    #[test]
    fn ant_colony_tour_is_optimal_on_the_shared_cities() {
        assert_optimal_tour(block_on(crate::tsp_ant_colony::run()));
    }

    #[test]
    fn distances_are_a_metric() {
        for a in 0..N {
            assert_eq!(dist(a, a), 0);
            for b in 0..N {
                assert_eq!(dist(a, b), dist(b, a));
                for c in 0..N {
                    assert!(dist(a, c) <= dist(a, b) + dist(b, c));
                }
            }
        }
    }
}
