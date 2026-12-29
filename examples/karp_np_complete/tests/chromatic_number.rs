use std::str::FromStr;

use karp_np_complete::chromatic_number::{
    edges, is_proper, lower_code, paint, run, Colouring, Edge, SOURCE,
};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;

const LABELS: usize = 3;
const VERTICES: usize = 10;

fn link(u: u32, v: u32) -> Edge {
    Edge { u, v }
}

fn linked(edges: &[Edge], u: usize, v: usize) -> bool {
    edges
        .iter()
        .any(|e| (e.u as usize, e.v as usize) == (u, v) || (e.u as usize, e.v as usize) == (v, u))
}

fn label(vertices: usize, edges: &[Edge], labels: &mut Vec<usize>) -> bool {
    if labels.len() == vertices {
        return true;
    }
    let vertex = labels.len();
    for next in 0..LABELS {
        let allowed =
            (0..vertex).all(|other| !linked(edges, other, vertex) || labels[other] != next);
        if allowed {
            labels.push(next);
            if label(vertices, edges, labels) {
                return true;
            }
            labels.pop();
        }
    }
    false
}

fn witness_by_backtracking(vertices: usize, edges: &[Edge]) -> Option<Colouring> {
    let mut labels = Vec::new();
    label(vertices, edges, &mut labels).then(|| {
        let members = |wanted: usize| {
            (0..vertices)
                .filter(|&v| labels[v] == wanted)
                .map(|v| 1u32 << v)
                .sum()
        };
        Colouring {
            code: labels.iter().fold(0, |code, &l| code * 3 + l as u32),
            first: members(0),
            second: members(1),
            third: members(2),
        }
    })
}

fn witness_by_program_functions(vertices: usize, edges: &[Edge]) -> Option<Colouring> {
    (0..3usize.pow(vertices as u32))
        .map(|number| {
            (0..vertices)
                .map(|v| (number / 3usize.pow(v as u32) % 3) as i32)
                .collect::<Vec<i32>>()
        })
        .filter(|labels| is_proper(labels, edges))
        .map(|labels| paint(&labels))
        .max_by(lower_code)
}

fn all_pairs(vertices: u32) -> Vec<Edge> {
    (0..vertices)
        .flat_map(|u| (u + 1..vertices).map(move |v| link(u, v)))
        .collect()
}

#[test]
fn returns_the_witness_that_backtracking_finds() {
    let witness = witness_by_backtracking(VERTICES, &edges());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn instance_is_a_simple_graph() {
    let edges = edges();
    for edge in &edges {
        assert!(edge.u < edge.v && (edge.v as usize) < VERTICES);
    }
    for (index, edge) in edges.iter().enumerate() {
        assert!(!linked(
            &edges[index + 1..],
            edge.u as usize,
            edge.v as usize
        ));
    }
}
#[test]
fn instance_needs_all_three_colours() {
    let used = karp_np_complete::block_on(run())[0];
    assert!(used.first != 0 && used.second != 0 && used.third != 0);
}

#[test]
fn four_mutually_adjacent_vertices_need_a_fourth_colour() {
    assert_eq!(witness_by_program_functions(4, &all_pairs(4)), None);
}

#[test]
fn colours_may_stay_unused() {
    let found = witness_by_program_functions(3, &[]).unwrap();
    assert_eq!((found.first, found.second, found.third), (0b111, 0, 0));
}

#[test]
fn pushes_three_to_the_n_candidates_and_at_least_ten_thousand() {
    let analysis = marigold_analyze_with_sizes(SOURCE, &InputSizes::new()).unwrap();
    let stages = &analysis.streams[0].stages;
    assert_eq!(stages[1].stage, "permutations_with_replacement(10)");
    let candidates = &stages[1].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Exact);
    let count = candidates.evaluate(&SizeBindings::new()).lo.unwrap();
    assert_eq!(count, BigUint::from(3u32).pow(VERTICES as u32));
    assert!(count >= BigUint::from(10_000u32));
}

#[test]
fn analyzer_has_no_exponential_class_gap_issue_435() {
    let analysis = marigold_analyze(SOURCE).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    let stream = &analysis.streams[0];
    assert_eq!(stream.time_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_time,
        ExactComplexity::from_str("O(4)").unwrap()
    );
    assert_eq!(stream.space_class, ComplexityClass::O1);
    assert_eq!(
        stream.exact_space,
        ExactComplexity::from_str("O(4)").unwrap()
    );
    assert_eq!(stream.cardinality.to_string(), "min(≤3^10, 1)");
    assert!(stream.collects_input);
}

proptest! {
    #[test]
    fn program_functions_match_backtracking_on_random_graphs(
        vertices in 0usize..=6,
        coins in proptest::collection::vec(proptest::bool::weighted(0.4), 15),
    ) {
        let edges: Vec<Edge> = all_pairs(vertices as u32)
            .into_iter()
            .zip(coins)
            .filter(|&(_, coin)| coin)
            .map(|(edge, _)| edge)
            .collect();
        prop_assert_eq!(
            witness_by_program_functions(vertices, &edges),
            witness_by_backtracking(vertices, &edges)
        );
    }
}
