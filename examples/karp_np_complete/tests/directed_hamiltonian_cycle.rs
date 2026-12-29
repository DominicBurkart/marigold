#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::directed_hamiltonian_cycle::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;

const N: usize = 8;

type Adjacency = Vec<Vec<bool>>;

fn read_graph(dir: &Path) -> Adjacency {
    let text = fs::read_to_string(dir.join("vertices.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,successors"));
    let masks: Vec<u64> = lines
        .enumerate()
        .map(|(row, line)| {
            let (id, mask) = line.split_once(',').unwrap();
            assert_eq!(id.parse::<usize>().unwrap(), row);
            mask.parse().unwrap()
        })
        .collect();
    masks
        .iter()
        .map(|mask| (0..masks.len()).map(|v| (mask >> v) & 1 == 1).collect())
        .collect()
}

fn write_graph(dir: &Path, adjacency: &Adjacency) {
    let mut text = String::from("id,successors\n");
    for (id, row) in adjacency.iter().enumerate() {
        let mask: u64 = (0..row.len()).filter(|&v| row[v]).map(|v| 1 << v).sum();
        text.push_str(&format!("{id},{mask}\n"));
    }
    fs::write(dir.join("vertices.csv"), text).unwrap();
}

fn graph(links: &[(usize, usize)]) -> Adjacency {
    let mut adjacency = vec![vec![false; N]; N];
    for &(u, v) in links {
        adjacency[u][v] = true;
    }
    adjacency
}

fn extend(adjacency: &Adjacency, path: &mut Vec<usize>) -> bool {
    if path.len() == adjacency.len() {
        return adjacency[path[path.len() - 1]][path[0]];
    }
    for next in 0..adjacency.len() {
        if !path.contains(&next) && path.last().is_none_or(|&last| adjacency[last][next]) {
            path.push(next);
            if extend(adjacency, path) {
                return true;
            }
            path.pop();
        }
    }
    false
}

fn first_cycle_by_backtracking(adjacency: &Adjacency) -> Vec<[u32; N]> {
    let mut path = Vec::new();
    if extend(adjacency, &mut path) {
        vec![std::array::from_fn(|i| path[i] as u32)]
    } else {
        Vec::new()
    }
}

fn run_on(adjacency: &Adjacency) -> Vec<[u32; N]> {
    let dir = tempfile::tempdir().unwrap();
    write_graph(dir.path(), adjacency);
    assert_eq!(&read_graph(dir.path()), adjacency);
    karp_np_complete::block_on(run_in(dir.path()))
}

#[test]
fn instance_has_eight_vertices_and_is_directed() {
    let adjacency = read_graph(Path::new(INSTANCE_DIR));
    assert_eq!(adjacency.len(), N);
    for (u, row) in adjacency.iter().enumerate() {
        assert!(!row[u]);
    }
    assert!((0..N).any(|u| (0..N).any(|v| adjacency[u][v] != adjacency[v][u])));
}

#[test]
fn returns_the_first_cycle_that_backtracking_finds() {
    let witness = first_cycle_by_backtracking(&read_graph(Path::new(INSTANCE_DIR)));
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn a_path_that_does_not_close_is_not_a_cycle() {
    let path: Vec<(usize, usize)> = (1..N).map(|v| (v - 1, v)).collect();
    assert_eq!(run_on(&graph(&path)), Vec::<[u32; N]>::new());
}

#[test]
fn two_disjoint_cycles_are_not_one_cycle() {
    let links = [
        (0, 1),
        (1, 2),
        (2, 3),
        (3, 0),
        (4, 5),
        (5, 6),
        (6, 7),
        (7, 4),
    ];
    assert_eq!(run_on(&graph(&links)), Vec::<[u32; N]>::new());
}

#[test]
fn arcs_cannot_be_followed_backwards() {
    let mut links: Vec<(usize, usize)> = (1..N).map(|v| (v - 1, v)).collect();
    links.push((0, N - 1));
    assert_eq!(run_on(&graph(&links)), Vec::<[u32; N]>::new());
}

#[test]
fn follows_arcs_in_their_direction() {
    let links: Vec<(usize, usize)> = (0..N).map(|v| ((v + 1) % N, v)).collect();
    assert_eq!(run_on(&graph(&links)), vec![[0, 7, 6, 5, 4, 3, 2, 1]]);
}

#[test]
fn candidate_count_is_the_falling_factorial_of_n() {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    let analysis = marigold_analyze_with_sizes(SOURCE, &sizes).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    assert_eq!(
        analysis.program.streams[0].time_class,
        ComplexityClass::OPermutational(N as u64)
    );
    let stages = &analysis.streams[0].stages;
    let names: Vec<&str> = stages.iter().map(|s| s.stage.as_str()).collect();
    assert_eq!(
        names,
        [
            "input",
            "ok_or_panic()",
            "permutations(8)",
            "filter(...)",
            "map(...)",
            "keep_first_n(1, ...)"
        ]
    );

    let candidates = &stages[2].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Symbolic);
    assert_eq!(candidates.lo().to_string(), format!("P($n, {N})"));
    assert_eq!(candidates.hi(), Some(candidates.lo()));

    let n = read_graph(Path::new(INSTANCE_DIR)).len();
    let bound = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(n))]);
    let evaluated = candidates.evaluate(&bound);
    let orderings: u32 = (1..=N as u32).product();
    assert_eq!(evaluated.lo, Some(BigUint::from(orderings)));
    assert_eq!(evaluated.hi, evaluated.lo);
    assert!(orderings >= 10_000);
}

#[test]
fn time_class_is_unknown_when_the_input_size_is_not_named() {
    let analysis = marigold_analyze(SOURCE).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    let stream = &analysis.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::Unknown);
    assert_eq!(stream.exact_time.to_string(), "O(? + 4n!/(n-8)!)");
    assert_eq!(stream.space_class, ComplexityClass::Unknown);
    assert_eq!(stream.exact_space.to_string(), "O(?)");
    assert_eq!(stream.cardinality.to_string(), "?");
    assert!(stream.collects_input);
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(32))]

    #[test]
    fn matches_backtracking_on_random_graphs(
        coins in proptest::collection::vec(proptest::bool::weighted(0.3), N * N),
    ) {
        let links: Vec<(usize, usize)> = (0..N)
            .flat_map(|u| (0..N).map(move |v| (u, v)))
            .zip(coins)
            .filter(|&((u, v), coin)| coin && u != v)
            .map(|(link, _)| link)
            .collect();
        let adjacency = graph(&links);
        prop_assert_eq!(run_on(&adjacency), first_cycle_by_backtracking(&adjacency));
    }
}
