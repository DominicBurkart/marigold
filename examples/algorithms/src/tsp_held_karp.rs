program!("tsp_held_karp" => u32);

pub mod oracle {
    pub fn every_tour(cities: &[(i32, i32)]) -> u32 {
        fn extend(cities: &[(i32, i32)], tour: &mut Vec<usize>, best: &mut u32) {
            if tour.len() == cities.len() {
                let length = (0..tour.len())
                    .map(|i| {
                        let (a, b) = (cities[tour[i]], cities[tour[(i + 1) % tour.len()]]);
                        a.0.abs_diff(b.0) + a.1.abs_diff(b.1)
                    })
                    .sum();
                *best = (*best).min(length);
                return;
            }
            for city in 1..cities.len() {
                if !tour.contains(&city) {
                    tour.push(city);
                    extend(cities, tour, best);
                    tour.pop();
                }
            }
        }
        let mut best = u32::MAX;
        extend(cities, &mut vec![0], &mut best);
        best
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::block_on;
    use crate::tsp::{cities, optimum};

    #[test]
    fn matches_enumeration_of_every_tour_of_the_shared_instance() {
        assert_eq!(block_on(run()), vec![optimum() as u32]);
        assert_eq!(oracle::every_tour(cities()), optimum() as u32);
    }

    #[test]
    fn is_deterministic() {
        assert_eq!(block_on(run()), block_on(run()));
    }
}
