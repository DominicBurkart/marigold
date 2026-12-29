#![cfg(feature = "io")]

program!("tsp_brute_force" => u32);

pub mod oracle {
    pub fn subset_dynamic_program(cities: &[(i32, i32)]) -> u32 {
        let distance = |a: usize, b: usize| {
            cities[a].0.abs_diff(cities[b].0) + cities[a].1.abs_diff(cities[b].1)
        };
        let others = cities.len() - 1;
        let mut best = vec![vec![u32::MAX; others]; 1 << others];
        for (last, cost) in (0..others).map(|c| (c, distance(0, c + 1))) {
            best[1 << last][last] = cost;
        }
        for visited in 1usize..1 << others {
            for last in (0..others).filter(|l| visited >> l & 1 == 1) {
                let here = best[visited][last];
                if here == u32::MAX {
                    continue;
                }
                for next in (0..others).filter(|n| visited >> n & 1 == 0) {
                    let entry = &mut best[visited | 1 << next][next];
                    *entry = (*entry).min(here + distance(last + 1, next + 1));
                }
            }
        }
        (0..others)
            .map(|last| best[(1 << others) - 1][last] + distance(last + 1, 0))
            .min()
            .expect("at least two cities")
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tsp::{cities, optimum};

    #[test]
    fn matches_the_subset_dynamic_program_on_the_shared_instance() {
        assert_eq!(
            crate::runtime().block_on(run()),
            vec![oracle::subset_dynamic_program(cities())]
        );
    }

    #[test]
    fn the_oracle_agrees_with_enumeration_on_the_shared_instance() {
        assert_eq!(oracle::subset_dynamic_program(cities()), optimum() as u32);
    }
}
