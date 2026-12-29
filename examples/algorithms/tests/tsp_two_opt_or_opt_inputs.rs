use algorithms::tsp_two_opt_or_opt::oracle;
use proptest::prelude::*;

fn one_move_away(tour: &[usize]) -> Vec<Vec<usize>> {
    let (depot, path) = tour.split_at(1);
    let reversed = |part: &[usize]| part.iter().rev().copied().collect::<Vec<_>>();
    let mut all = Vec::new();
    for from in 0..path.len() {
        for to in from + 1..=path.len() {
            let (before, segment, after) = (&path[..from], &path[from..to], &path[to..]);
            all.push([depot, before, &reversed(segment), after].concat());
            if segment.len() > 3 {
                continue;
            }
            let rest = [before, after].concat();
            for gap in 0..=rest.len() {
                for moved in [segment.to_vec(), reversed(segment)] {
                    all.push([depot, &rest[..gap], &moved, &rest[gap..]].concat());
                }
            }
        }
    }
    all
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(16))]

    #[test]
    fn follows_the_best_improvement_search_on_any_ten_city_instance(
        cities in prop::collection::vec((0..20i32, 0..20i32), 10)
    ) {
        let directory = tempfile::tempdir().unwrap();
        let data = directory.path().join("data/tsp");
        std::fs::create_dir_all(&data).unwrap();
        let rows: String = cities
            .iter()
            .enumerate()
            .map(|(id, (x, y))| format!("{id},{x},{y}\n"))
            .collect();
        std::fs::write(data.join("cities.csv"), format!("id,x,y\n{rows}")).unwrap();
        std::env::set_current_dir(directory.path()).unwrap();
        let mut out = algorithms::block_on(algorithms::tsp_two_opt_or_opt::run());
        prop_assert_eq!(out.len(), 1);
        let (tour, length) = *out.remove(0);
        let mut visited = tour.clone();
        visited.sort_unstable();
        prop_assert_eq!(visited, (0..cities.len()).collect::<Vec<_>>());
        prop_assert_eq!(tour[0], 0);
        prop_assert_eq!(length, oracle::length(&cities, &tour));
        for neighbour in one_move_away(&tour) {
            prop_assert!(oracle::length(&cities, &neighbour) >= length, "{neighbour:?} is shorter");
        }
        prop_assert!(length >= algorithms::tsp_held_karp::oracle::every_tour(&cities));
        prop_assert_eq!(&tour, &oracle::best_improvement(&cities, 30));
        prop_assert_eq!(length, oracle::length(&cities, &tour));
    }
}
