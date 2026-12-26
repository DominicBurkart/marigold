use std::str::FromStr;

use karp_np_complete::max_cut::{
    cut, edges, lower_side, reaches, run, threshold, Cut, Edge, SOURCE,
};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;

const VERTICES: usize = 16;

fn link(u: u32, v: u32, weight: i64) -> Edge {
    Edge { u, v, weight }
}

struct Search<'a> {
    edges: &'a [Edge],
    threshold: i64,
}

impl Search<'_> {
    fn assign(&self, undecided: usize, side: u32) -> Option<Cut> {
        let mut settled = 0;
        let mut open = 0;
        for edge in self.edges {
            if (edge.u.min(edge.v) as usize) < undecided {
                open += edge.weight.max(0);
            } else if (side >> edge.u) & 1 != (side >> edge.v) & 1 {
                settled += edge.weight;
            }
        }
        if settled + open < self.threshold {
            return None;
        }
        if undecided == 0 {
            return Some(Cut {
                side,
                weight: settled,
            });
        }
        let vertex = undecided - 1;
        self.assign(vertex, side)
            .or_else(|| self.assign(vertex, side | (1 << vertex)))
    }
}

fn witness_by_branch_and_bound(vertices: usize, edges: &[Edge], threshold: i64) -> Option<Cut> {
    Search { edges, threshold }.assign(vertices, 0)
}

fn witness_by_program_functions(vertices: usize, edges: &[Edge], threshold: i64) -> Option<Cut> {
    (0u32..1 << vertices)
        .map(|side| {
            let picks: Vec<i32> = (0..vertices).map(|v| ((side >> v) & 1) as i32).collect();
            cut(&picks, edges)
        })
        .filter(|&candidate| reaches(candidate, threshold))
        .max_by(lower_side)
}

#[test]
fn returns_the_witness_that_branch_and_bound_finds() {
    let witness = witness_by_branch_and_bound(VERTICES, &edges(), threshold());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn threshold_is_the_weight_of_the_heaviest_cut() {
    assert_eq!(
        witness_by_branch_and_bound(VERTICES, &edges(), threshold() + 1),
        None
    );
    assert_eq!(karp_np_complete::block_on(run())[0].weight, threshold());
}

#[test]
fn instance_is_a_simple_graph_with_positive_weights() {
    let edges = edges();
    for (index, edge) in edges.iter().enumerate() {
        assert!(edge.u < edge.v && (edge.v as usize) < VERTICES);
        assert!(edge.weight > 0);
        assert!(!edges[index + 1..]
            .iter()
            .any(|other| (other.u, other.v) == (edge.u, edge.v)));
    }
}

#[test]
fn a_triangle_cuts_two_of_its_three_edges() {
    let triangle = [link(0, 1, 1), link(0, 2, 1), link(1, 2, 1)];
    assert_eq!(
        witness_by_program_functions(3, &triangle, 2),
        Some(Cut { side: 1, weight: 2 })
    );
    assert_eq!(witness_by_program_functions(3, &triangle, 3), None);
}

#[test]
fn pushes_two_to_the_n_candidates_and_at_least_ten_thousand() {
    let analysis = marigold_analyze_with_sizes(SOURCE, &InputSizes::new()).unwrap();
    let stages = &analysis.streams[0].stages;
    assert_eq!(stages[1].stage, "permutations_with_replacement(16)");
    let candidates = &stages[1].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Exact);
    let count = candidates.evaluate(&SizeBindings::new()).lo.unwrap();
    assert_eq!(count, BigUint::from(1u32) << VERTICES);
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
    assert_eq!(stream.cardinality.to_string(), "min(≤2^16, 1)");
    assert!(stream.collects_input);
}

proptest! {
    #[test]
    fn program_functions_match_branch_and_bound_on_random_graphs(
        vertices in 0usize..=7,
        weights in proptest::collection::vec(proptest::option::of(-4i64..=9), 21),
        threshold in -5i64..=40,
    ) {
        let edges: Vec<Edge> = (0..vertices as u32)
            .flat_map(|u| (u + 1..vertices as u32).map(move |v| (u, v)))
            .zip(weights)
            .filter_map(|((u, v), weight)| weight.map(|w| link(u, v, w)))
            .collect();
        prop_assert_eq!(
            witness_by_program_functions(vertices, &edges, threshold),
            witness_by_branch_and_bound(vertices, &edges, threshold)
        );
    }
}
