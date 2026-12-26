#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::clique::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;

const K: usize = 4;

type Adjacency = Vec<Vec<bool>>;

fn read_graph(dir: &Path) -> Adjacency {
    let text = fs::read_to_string(dir.join("vertices.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,neighbours"));
    let masks: Vec<u64> = lines
        .enumerate()
        .map(|(row, line)| {
            let (id, neighbours) = line.split_once(',').unwrap();
            assert_eq!(id.parse::<usize>().unwrap(), row);
            neighbours.parse().unwrap()
        })
        .collect();
    masks
        .iter()
        .map(|mask| (0..masks.len()).map(|v| (mask >> v) & 1 == 1).collect())
        .collect()
}

fn write_graph(dir: &Path, adjacency: &Adjacency) {
    let mut text = String::from("id,neighbours\n");
    for (id, row) in adjacency.iter().enumerate() {
        let mask: u64 = (0..row.len()).filter(|&v| row[v]).map(|v| 1 << v).sum();
        text.push_str(&format!("{id},{mask}\n"));
    }
    fs::write(dir.join("vertices.csv"), text).unwrap();
}

fn grow(adjacency: &Adjacency, members: &mut Vec<usize>) -> bool {
    if members.len() == K {
        return true;
    }
    let first = members.last().map_or(0, |&last| last + 1);
    for vertex in first..adjacency.len() {
        if members.iter().all(|&member| adjacency[member][vertex]) {
            members.push(vertex);
            if grow(adjacency, members) {
                return true;
            }
            members.pop();
        }
    }
    false
}

fn first_clique_by_backtracking(adjacency: &Adjacency) -> Vec<[u32; K]> {
    let mut members = Vec::new();
    if grow(adjacency, &mut members) {
        vec![std::array::from_fn(|i| members[i] as u32)]
    } else {
        Vec::new()
    }
}

fn choose(n: usize, k: usize) -> u64 {
    (0..k as u64).fold(1, |count, i| count * (n as u64 - i) / (i + 1))
}

#[test]
fn instance_is_a_simple_undirected_graph() {
    let adjacency = read_graph(Path::new(INSTANCE_DIR));
    let n = adjacency.len();
    assert!(n <= 64);
    for (u, v) in (0..n).flat_map(|u| (0..n).map(move |v| (u, v))) {
        assert_eq!(adjacency[u][v], adjacency[v][u]);
        assert!(u != v || !adjacency[u][v]);
    }
}

#[test]
fn returns_the_first_clique_that_backtracking_finds() {
    let witness = first_clique_by_backtracking(&read_graph(Path::new(INSTANCE_DIR)));
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let n = read_graph(Path::new(INSTANCE_DIR)).len();
    assert!(choose(n, K) >= 10_000);
}

#[test]
fn candidate_count_is_n_choose_k() {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    let analysis = marigold_analyze_with_sizes(SOURCE, &sizes).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    assert_eq!(
        analysis.program.streams[0].time_class,
        ComplexityClass::OCombinatorial(K as u64)
    );
    let stages = &analysis.streams[0].stages;
    let names: Vec<&str> = stages.iter().map(|s| s.stage.as_str()).collect();
    assert_eq!(
        names,
        [
            "input",
            "ok_or_panic()",
            "combinations(4)",
            "filter(...)",
            "map(...)",
            "keep_first_n(1, ...)"
        ]
    );

    let candidates = &stages[2].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Symbolic);
    assert_eq!(candidates.lo().to_string(), format!("C($n, {K})"));
    assert_eq!(candidates.hi(), Some(candidates.lo()));

    let n = read_graph(Path::new(INSTANCE_DIR)).len();
    let bound = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(n))]);
    let evaluated = candidates.evaluate(&bound);
    assert_eq!(evaluated.lo, Some(BigUint::from(choose(n, K))));
    assert_eq!(evaluated.hi, evaluated.lo);

    let cliques = &stages[4].resolution;
    assert_eq!(cliques.kind(), ResolutionKind::Bounded);
    assert_eq!(cliques.lo().to_string(), "0");
    assert_eq!(cliques.hi(), Some(candidates.lo()));
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn matches_backtracking_on_random_graphs(
        n in 0usize..=9,
        coins in proptest::collection::vec(any::<bool>(), 36),
    ) {
        let pairs = (0..n).flat_map(|u| (u + 1..n).map(move |v| (u, v)));
        let mut adjacency = vec![vec![false; n]; n];
        for ((u, v), edge) in pairs.zip(coins) {
            adjacency[u][v] = edge;
            adjacency[v][u] = edge;
        }
        let dir = tempfile::tempdir().unwrap();
        write_graph(dir.path(), &adjacency);
        prop_assert_eq!(read_graph(dir.path()), adjacency.clone());
        let found = karp_np_complete::block_on(run_in(dir.path()));
        prop_assert_eq!(found, first_clique_by_backtracking(&adjacency));
    }
}
