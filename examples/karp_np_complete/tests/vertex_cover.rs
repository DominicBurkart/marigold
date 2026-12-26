#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::vertex_cover::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;

const K: usize = 5;

type Edges = Vec<(usize, usize)>;

fn read_rows(dir: &Path) -> Vec<(u64, u32)> {
    let text = fs::read_to_string(dir.join("vertices.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,neighbours,edges"));
    lines
        .enumerate()
        .map(|(row, line)| {
            let fields: Vec<&str> = line.split(',').collect();
            assert_eq!(fields.len(), 3);
            assert_eq!(fields[0].parse::<usize>().unwrap(), row);
            (fields[1].parse().unwrap(), fields[2].parse().unwrap())
        })
        .collect()
}

fn read_graph(dir: &Path) -> (usize, Edges) {
    let rows = read_rows(dir);
    let n = rows.len();
    let edges = (0..n)
        .flat_map(|u| (u + 1..n).map(move |v| (u, v)))
        .filter(|&(u, v)| (rows[u].0 >> v) & 1 == 1)
        .collect();
    (n, edges)
}

fn write_graph(dir: &Path, n: usize, edges: &[(usize, usize)]) {
    let mut masks = vec![0u64; n];
    for &(u, v) in edges {
        masks[u] |= 1 << v;
        masks[v] |= 1 << u;
    }
    let total: u32 = masks.iter().map(|mask| mask.count_ones()).sum::<u32>() / 2;
    let mut text = String::from("id,neighbours,edges\n");
    for (id, mask) in masks.iter().enumerate() {
        text.push_str(&format!("{id},{mask},{total}\n"));
    }
    fs::write(dir.join("vertices.csv"), text).unwrap();
}

fn coverable(edges: &[(usize, usize)], chosen: &mut Vec<usize>, excluded: &[bool]) -> bool {
    let open = edges
        .iter()
        .find(|(u, v)| !chosen.contains(u) && !chosen.contains(v));
    let Some(&(u, v)) = open else {
        return true;
    };
    if chosen.len() == K {
        return false;
    }
    for end in [u, v] {
        if !excluded[end] {
            chosen.push(end);
            let found = coverable(edges, chosen, excluded);
            chosen.pop();
            if found {
                return true;
            }
        }
    }
    false
}

fn lowest_cover_by_branching(n: usize, edges: &[(usize, usize)]) -> Vec<[u32; K]> {
    let mut chosen = Vec::new();
    let mut excluded = vec![false; n];
    for vertex in 0..n {
        if chosen.len() == K {
            break;
        }
        chosen.push(vertex);
        let room = n - excluded.iter().filter(|&&out| out).count() >= K;
        if !(room && coverable(edges, &mut chosen.clone(), &excluded)) {
            chosen.pop();
            excluded[vertex] = true;
        }
    }
    if chosen.len() == K && coverable(edges, &mut chosen.clone(), &excluded) {
        vec![std::array::from_fn(|i| chosen[i] as u32)]
    } else {
        Vec::new()
    }
}

fn run_on(n: usize, edges: &[(usize, usize)]) -> Vec<[u32; K]> {
    let dir = tempfile::tempdir().unwrap();
    write_graph(dir.path(), n, edges);
    karp_np_complete::block_on(run_in(dir.path()))
}

fn disjoint_edges(count: usize) -> Edges {
    (0..count).map(|i| (2 * i, 2 * i + 1)).collect()
}

fn choose(n: usize, k: usize) -> u64 {
    (0..k as u64).fold(1, |count, i| count * (n as u64 - i) / (i + 1))
}

#[test]
fn instance_is_a_simple_undirected_graph_with_a_true_edge_count() {
    let rows = read_rows(Path::new(INSTANCE_DIR));
    let n = rows.len();
    assert!((K..=64).contains(&n));
    let degrees: u32 = rows.iter().map(|row| row.0.count_ones()).sum();
    for u in 0..n {
        assert_eq!(rows[u].0 >> n, 0);
        assert_eq!((rows[u].0 >> u) & 1, 0);
        assert_eq!(2 * rows[u].1, degrees);
        for v in 0..n {
            assert_eq!((rows[u].0 >> v) & 1, (rows[v].0 >> u) & 1);
        }
    }
}

#[test]
fn returns_the_lowest_cover_that_branching_finds() {
    let (n, edges) = read_graph(Path::new(INSTANCE_DIR));
    let witness = lowest_cover_by_branching(n, &edges);
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn covers_a_graph_without_edges_with_the_first_vertices() {
    assert_eq!(run_on(7, &[]), vec![[0, 1, 2, 3, 4]]);
}

#[test]
fn keeps_the_lowest_of_many_covers() {
    assert_eq!(run_on(12, &disjoint_edges(5)), vec![[0, 2, 4, 6, 8]]);
}

#[test]
fn prefers_the_cover_with_the_lowest_first_id() {
    let edges = [(0, 1), (0, 2), (1, 9), (2, 9), (3, 4), (5, 6), (7, 8)];
    assert_eq!(run_on(10, &edges), vec![[0, 3, 5, 7, 9]]);
}

#[test]
fn finds_a_cover_that_starts_after_the_first_vertex() {
    let edges = [(1, 2), (3, 4), (5, 6), (7, 8), (9, 10), (9, 11)];
    assert_eq!(run_on(12, &edges), vec![[1, 3, 5, 7, 9]]);
}

#[test]
fn counts_an_edge_inside_the_candidate_once() {
    let edges = [(0, 1), (2, 3), (3, 4), (4, 5), (5, 6), (2, 6), (7, 8)];
    assert_eq!(run_on(9, &edges), vec![[0, 2, 3, 5, 7]]);
}

#[test]
fn rejects_a_candidate_whose_degrees_add_up_to_the_edge_count() {
    let edges = [(0, 1), (0, 2), (1, 2), (3, 4), (5, 6), (7, 8), (9, 10)];
    assert_eq!(run_on(11, &edges), Vec::<[u32; K]>::new());
}

#[test]
fn returns_nothing_when_six_vertices_are_needed() {
    assert_eq!(run_on(12, &disjoint_edges(6)), Vec::<[u32; K]>::new());
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let n = read_rows(Path::new(INSTANCE_DIR)).len();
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
            "combinations(5)",
            "filter(...)",
            "map(...)",
            "keep_first_n(1, ...)"
        ]
    );

    let candidates = &stages[2].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Symbolic);
    assert_eq!(candidates.lo().to_string(), format!("C($n, {K})"));
    assert_eq!(candidates.hi(), Some(candidates.lo()));

    let n = read_rows(Path::new(INSTANCE_DIR)).len();
    let bound = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(n))]);
    let evaluated = candidates.evaluate(&bound);
    assert_eq!(evaluated.lo, Some(BigUint::from(choose(n, K))));
    assert_eq!(evaluated.hi, evaluated.lo);

    let covers = &stages[4].resolution;
    assert_eq!(covers.kind(), ResolutionKind::Bounded);
    assert_eq!(covers.lo().to_string(), "0");
    assert_eq!(covers.hi(), Some(candidates.lo()));
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn matches_branching_on_random_graphs(
        n in K..=11,
        coins in proptest::collection::vec(0u8..10, 55),
        density in 1u8..8,
    ) {
        let edges: Edges = (0..n)
            .flat_map(|u| (u + 1..n).map(move |v| (u, v)))
            .zip(coins)
            .filter(|&(_, coin)| coin < density)
            .map(|(edge, _)| edge)
            .collect();
        prop_assert_eq!(run_on(n, &edges), lowest_cover_by_branching(n, &edges));
    }
}
