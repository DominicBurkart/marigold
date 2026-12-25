#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::feedback_node_set::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;

const N: usize = 20;
const K: usize = 5;

type Arcs = Vec<(usize, usize)>;

fn read_graph(dir: &Path) -> Arcs {
    let text = fs::read_to_string(dir.join("vertices.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,successors"));
    let mut arcs = Vec::new();
    let mut rows = 0;
    for line in lines {
        let (id, successors) = line.split_once(',').unwrap();
        assert_eq!(id.parse::<usize>().unwrap(), rows);
        let successors: u64 = successors.parse().unwrap();
        assert_eq!(successors >> N, 0);
        arcs.extend(
            (0..N)
                .filter(|head| (successors >> head) & 1 == 1)
                .map(|head| (rows, head)),
        );
        rows += 1;
    }
    assert_eq!(rows, N);
    arcs
}

fn write_graph(dir: &Path, arcs: &[(usize, usize)]) {
    let mut masks = [0u64; N];
    for &(tail, head) in arcs {
        masks[tail] |= 1 << head;
    }
    let mut text = String::from("id,successors\n");
    for (id, mask) in masks.iter().enumerate() {
        text.push_str(&format!("{id},{mask}\n"));
    }
    fs::write(dir.join("vertices.csv"), text).unwrap();
}

fn find_cycle(arcs: &[(usize, usize)], removed: &[usize]) -> Option<Vec<usize>> {
    fn visit(
        at: usize,
        arcs: &[(usize, usize)],
        removed: &[usize],
        path: &mut Vec<usize>,
        finished: &mut [bool],
    ) -> Option<Vec<usize>> {
        if let Some(start) = path.iter().position(|&seen| seen == at) {
            return Some(path[start..].to_vec());
        }
        if finished[at] || removed.contains(&at) {
            return None;
        }
        path.push(at);
        for &(_, head) in arcs.iter().filter(|arc| arc.0 == at) {
            if let Some(cycle) = visit(head, arcs, removed, path, finished) {
                return Some(cycle);
            }
        }
        path.pop();
        finished[at] = true;
        None
    }
    let mut finished = [false; N];
    (0..N).find_map(|start| visit(start, arcs, removed, &mut Vec::new(), &mut finished))
}

fn breakable(arcs: &[(usize, usize)], removed: &mut Vec<usize>, barred: &[bool]) -> bool {
    let Some(cycle) = find_cycle(arcs, removed) else {
        return true;
    };
    if removed.len() == K {
        return false;
    }
    for vertex in cycle {
        if !barred[vertex] {
            removed.push(vertex);
            let found = breakable(arcs, removed, barred);
            removed.pop();
            if found {
                return true;
            }
        }
    }
    false
}

fn lowest_set_by_cycle_branching(arcs: &[(usize, usize)]) -> Vec<[u32; K]> {
    let mut removed = Vec::new();
    let mut barred = [false; N];
    for vertex in 0..N {
        if removed.len() == K {
            break;
        }
        removed.push(vertex);
        let room = N - barred.iter().filter(|&&out| out).count() >= K;
        if !(room && breakable(arcs, &mut removed.clone(), &barred)) {
            removed.pop();
            barred[vertex] = true;
        }
    }
    if removed.len() == K && breakable(arcs, &mut removed.clone(), &barred) {
        vec![std::array::from_fn(|i| removed[i] as u32)]
    } else {
        Vec::new()
    }
}

fn run_on(arcs: &[(usize, usize)]) -> Vec<[u32; K]> {
    let dir = tempfile::tempdir().unwrap();
    write_graph(dir.path(), arcs);
    karp_np_complete::block_on(run_in(dir.path()))
}

fn disjoint_two_cycles(count: usize) -> Arcs {
    (0..count)
        .flat_map(|i| [(2 * i, 2 * i + 1), (2 * i + 1, 2 * i)])
        .collect()
}

fn choose(n: usize, k: usize) -> u64 {
    (0..k as u64).fold(1, |count, i| count * (n as u64 - i) / (i + 1))
}

#[test]
fn returns_the_lowest_set_that_cycle_branching_finds() {
    let arcs = read_graph(Path::new(INSTANCE_DIR));
    let witness = lowest_set_by_cycle_branching(&arcs);
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn removes_the_first_vertices_from_a_graph_without_arcs() {
    assert_eq!(run_on(&[]), vec![[0, 1, 2, 3, 4]]);
}

#[test]
fn removes_every_vertex_with_a_self_loop() {
    let loops = [(3, 3), (7, 7), (11, 11), (15, 15), (19, 19)];
    assert_eq!(run_on(&loops), vec![[3, 7, 11, 15, 19]]);
}

#[test]
fn keeps_the_lowest_of_many_sets_that_break_two_cycles() {
    assert_eq!(run_on(&disjoint_two_cycles(5)), vec![[0, 2, 4, 6, 8]]);
}

#[test]
fn prefers_the_set_with_the_lowest_first_id() {
    let mut arcs = Vec::new();
    for (u, v) in [(0, 1), (0, 2), (9, 1), (9, 2), (3, 4), (5, 6), (7, 8)] {
        arcs.extend([(u, v), (v, u)]);
    }
    assert_eq!(run_on(&arcs), vec![[0, 3, 5, 7, 9]]);
}

#[test]
fn peels_a_long_path_without_mistaking_it_for_a_cycle() {
    let path: Arcs = (0..N - 1).map(|i| (i, i + 1)).collect();
    assert_eq!(run_on(&path), vec![[0, 1, 2, 3, 4]]);
}

#[test]
fn returns_nothing_when_six_vertices_are_needed() {
    assert_eq!(run_on(&disjoint_two_cycles(6)), Vec::<[u32; K]>::new());
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    assert!(choose(N, K) >= 10_000);
    read_graph(Path::new(INSTANCE_DIR));
}

#[test]
fn candidate_count_is_n_choose_the_kept_vertices() {
    let sizes = InputSizes::new().bind(0, "n").unwrap();
    let analysis = marigold_analyze_with_sizes(SOURCE, &sizes).unwrap();
    assert_eq!(analysis.streams.len(), 1);
    assert_eq!(
        analysis.program.streams[0].time_class,
        ComplexityClass::OCombinatorial((N - K) as u64)
    );
    let stages = &analysis.streams[0].stages;
    let names: Vec<&str> = stages.iter().map(|s| s.stage.as_str()).collect();
    assert_eq!(
        names,
        [
            "input",
            "ok_or_panic()",
            "combinations(15)",
            "filter(...)",
            "map(...)",
            "keep_first_n(1, ...)"
        ]
    );

    let candidates = &stages[2].resolution;
    assert_eq!(candidates.kind(), ResolutionKind::Symbolic);
    assert_eq!(candidates.lo().to_string(), format!("C($n, {})", N - K));
    assert_eq!(candidates.hi(), Some(candidates.lo()));

    let bound = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(N))]);
    let evaluated = candidates.evaluate(&bound);
    assert_eq!(evaluated.lo, Some(BigUint::from(choose(N, K))));
    assert_eq!(evaluated.hi, evaluated.lo);

    let sets = &stages[4].resolution;
    assert_eq!(sets.kind(), ResolutionKind::Bounded);
    assert_eq!(sets.lo().to_string(), "0");
    assert_eq!(sets.hi(), Some(candidates.lo()));
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(32))]

    #[test]
    fn matches_cycle_branching_on_random_graphs(
        arcs in proptest::collection::vec((0..N, 0..N), 0..=40),
    ) {
        prop_assert_eq!(run_on(&arcs), lowest_set_by_cycle_branching(&arcs));
    }
}
