use std::str::FromStr;

use karp_np_complete::steiner_tree::{
    bound, grow, is_tree_spanning, lighter, links, run, terminals, within, Link, Tree, SOURCE,
};
use marigold_grammar::complexity::{ComplexityClass, ExactComplexity, SizeBindings};
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use marigold_grammar::{marigold_analyze, marigold_analyze_with_sizes};
use num_bigint::BigUint;
use proptest::prelude::*;

fn link(u: u32, v: u32, weight: i64) -> Link {
    Link { u, v, weight }
}

fn spanning_tree_of(vertices: u32, links: &[Link]) -> Option<(i64, u32)> {
    let lowest = vertices.trailing_zeros();
    let mut reached = 1u32.checked_shl(lowest).unwrap_or(0);
    let (mut weight, mut chosen) = (0i64, 0u32);
    while reached != vertices {
        let (cost, index, grown) = links
            .iter()
            .enumerate()
            .filter_map(|(index, l)| {
                let ends = (1u32 << l.u) | (1 << l.v);
                let crosses = ends & vertices == ends && (ends & reached).count_ones() == 1;
                crosses.then_some((l.weight, index, ends))
            })
            .min()?;
        reached |= grown;
        weight += cost;
        chosen |= 1 << index;
    }
    Some((weight, chosen))
}

fn witness_by_vertex_sets(
    vertices: usize,
    links: &[Link],
    terminals: u32,
    bound: i64,
) -> Option<Tree> {
    (0u32..1 << vertices)
        .filter(|set| set & terminals == terminals && *set != 0)
        .filter_map(|set| spanning_tree_of(set, links))
        .min()
        .filter(|&(weight, _)| weight <= bound)
        .map(|(weight, edges)| Tree { edges, weight })
}

fn witness_by_program_functions(links: &[Link], terminals: u32, bound: i64) -> Option<Tree> {
    (0u32..1 << links.len())
        .map(|chosen| {
            let picks: Vec<i32> = (0..links.len())
                .map(|i| ((chosen >> i) & 1) as i32)
                .collect();
            grow(&picks, links)
        })
        .filter(|tree| is_tree_spanning(tree.edges, links, terminals) && within(*tree, bound))
        .max_by(lighter)
}

fn vertex_count() -> usize {
    links()
        .iter()
        .map(|l| l.u.max(l.v) as usize + 1)
        .max()
        .unwrap()
}

#[test]
fn returns_the_witness_that_the_vertex_set_search_finds() {
    let witness = witness_by_vertex_sets(vertex_count(), &links(), terminals(), bound());
    assert!(witness.is_some());
    let found = karp_np_complete::block_on(run());
    assert_eq!(found, Vec::from_iter(witness));
}

#[test]
fn bound_is_the_weight_of_the_lightest_tree() {
    let lighter_tree = witness_by_vertex_sets(vertex_count(), &links(), terminals(), bound() - 1);
    assert_eq!(lighter_tree, None);
    assert_eq!(karp_np_complete::block_on(run())[0].weight, bound());
}

#[test]
fn instance_needs_a_vertex_outside_the_terminals() {
    let chosen = karp_np_complete::block_on(run())[0].edges;
    let touched = links()
        .iter()
        .enumerate()
        .filter(|(index, _)| (chosen >> index) & 1 == 1)
        .fold(0u32, |seen, (_, l)| seen | (1 << l.u) | (1 << l.v));
    assert!(touched & !terminals() != 0);
}

#[test]
fn instance_is_a_simple_graph_with_positive_weights() {
    let links = links();
    for (index, edge) in links.iter().enumerate() {
        assert!(edge.u < edge.v && edge.weight > 0);
        assert!(!links[index + 1..]
            .iter()
            .any(|other| (other.u, other.v) == (edge.u, edge.v)));
    }
}

#[test]
fn two_separate_edges_are_not_a_tree() {
    let links = [link(0, 1, 1), link(2, 3, 1)];
    assert!(!is_tree_spanning(0b11, &links, 0b1001));
    assert_eq!(witness_by_program_functions(&links, 0b1001, 10), None);
}

#[test]
fn a_tree_and_a_stray_edge_are_not_a_tree() {
    let links = [link(0, 1, 1), link(2, 3, -5)];
    assert!(!is_tree_spanning(0b11, &links, 0b11));
}

#[test]
fn a_cycle_is_not_a_tree_even_when_it_is_lighter() {
    let links = [link(0, 1, 1), link(1, 2, 1), link(0, 2, -3)];
    assert!(!is_tree_spanning(0b111, &links, 0b111));
    assert_eq!(
        witness_by_program_functions(&links, 0b111, 10),
        Some(Tree {
            edges: 0b101,
            weight: -2
        })
    );
}

#[test]
fn a_single_terminal_needs_no_edge() {
    assert!(is_tree_spanning(0, &[link(0, 1, 1)], 0b10));
    assert!(!is_tree_spanning(0, &[link(0, 1, 1)], 0b11));
}

#[test]
fn every_terminal_must_be_reached() {
    assert!(!is_tree_spanning(0b1, &[link(0, 1, 1)], 0b111));
}

#[test]
fn pushes_two_to_the_m_candidates_and_at_least_ten_thousand() {
    let analysis = marigold_analyze_with_sizes(SOURCE, &InputSizes::new()).unwrap();
    let stages = &analysis.streams[0].stages;
    assert_eq!(stages[1].stage, "permutations_with_replacement(16)");
    let candidates = &stages[1].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Exact);
    let count = candidates.evaluate(&SizeBindings::new()).lo.unwrap();
    assert_eq!(count, BigUint::from(1u32) << links().len());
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
    fn program_functions_match_the_vertex_set_search_on_random_graphs(
        vertices in 1usize..=5,
        weights in proptest::collection::vec(proptest::option::of(-3i64..=9), 10),
        required in 1u32..32,
        bound in -5i64..=20,
    ) {
        let links: Vec<Link> = (0..vertices as u32)
            .flat_map(|u| (u + 1..vertices as u32).map(move |v| (u, v)))
            .zip(weights)
            .filter_map(|((u, v), weight)| weight.map(|w| link(u, v, w)))
            .collect();
        let terminals = match required & ((1 << vertices) - 1) {
            0 => 1,
            some => some,
        };
        prop_assert_eq!(
            witness_by_program_functions(&links, terminals, bound),
            witness_by_vertex_sets(vertices, &links, terminals, bound)
        );
    }
}
