#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::feedback_node_set::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;

const K: usize = 7;
const MAX_VERTICES: usize = 16;
const HEADER: &str = "id,from_0_to_3,from_4_to_7,from_8_to_11,from_12_to_15";

type Arcs = Vec<(usize, usize)>;

fn read_rows(dir: &Path) -> Vec<[u64; 4]> {
    let text = fs::read_to_string(dir.join("vertices.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some(HEADER));
    lines
        .enumerate()
        .map(|(row, line)| {
            let fields: Vec<u64> = line.split(',').map(|f| f.parse().unwrap()).collect();
            assert_eq!(fields.len(), 5);
            assert_eq!(fields[0], row as u64);
            std::array::from_fn(|column| fields[column + 1])
        })
        .collect()
}

fn has_arc(columns: &[u64; 4], tail: usize, head: usize) -> bool {
    (columns[tail / 4] >> (16 * (tail % 4) + head)) & 1 == 1
}

fn read_graph(dir: &Path) -> (usize, Arcs) {
    let rows = read_rows(dir);
    let n = rows.len();
    let arcs = (0..n)
        .flat_map(|tail| (0..n).map(move |head| (tail, head)))
        .filter(|&(tail, head)| has_arc(&rows[0], tail, head))
        .collect();
    (n, arcs)
}

fn write_graph(dir: &Path, n: usize, arcs: &[(usize, usize)]) {
    let mut columns = [0u64; 4];
    for &(tail, head) in arcs {
        assert!(tail < n && head < n);
        columns[tail / 4] |= 1 << (16 * (tail % 4) + head);
    }
    let cells = columns.map(|column| column.to_string()).join(",");
    let mut text = format!("{HEADER}\n");
    for id in 0..n {
        text.push_str(&format!("{id},{cells}\n"));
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
    let mut finished = [false; MAX_VERTICES];
    (0..MAX_VERTICES).find_map(|start| visit(start, arcs, removed, &mut Vec::new(), &mut finished))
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

fn lowest_set_by_cycle_branching(n: usize, arcs: &[(usize, usize)]) -> Vec<[u32; K]> {
    let mut removed = Vec::new();
    let mut barred = vec![false; n];
    for vertex in 0..n {
        if removed.len() == K {
            break;
        }
        removed.push(vertex);
        let room = n - barred.iter().filter(|&&out| out).count() >= K;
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

fn run_on(n: usize, arcs: &[(usize, usize)]) -> Vec<[u32; K]> {
    let dir = tempfile::tempdir().unwrap();
    write_graph(dir.path(), n, arcs);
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
fn instance_repeats_one_graph_over_its_own_vertices_on_every_row() {
    let rows = read_rows(Path::new(INSTANCE_DIR));
    let n = rows.len();
    assert!((K..=MAX_VERTICES).contains(&n));
    assert!(rows.iter().all(|row| *row == rows[0]));
    for tail in 0..MAX_VERTICES {
        for head in 0..MAX_VERTICES {
            assert!((tail < n && head < n) || !has_arc(&rows[0], tail, head));
        }
    }
}

#[test]
fn returns_the_lowest_set_that_cycle_branching_finds() {
    let (n, arcs) = read_graph(Path::new(INSTANCE_DIR));
    let witness = lowest_set_by_cycle_branching(n, &arcs);
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn removes_the_first_vertices_from_a_graph_without_arcs() {
    assert_eq!(run_on(9, &[]), vec![[0, 1, 2, 3, 4, 5, 6]]);
}

#[test]
fn removes_every_vertex_with_a_self_loop() {
    let loops = [3, 5, 7, 9, 11, 13, 15].map(|v| (v, v));
    assert_eq!(run_on(16, &loops), vec![[3, 5, 7, 9, 11, 13, 15]]);
}

#[test]
fn keeps_the_lowest_of_many_sets_that_break_two_cycles() {
    assert_eq!(
        run_on(14, &disjoint_two_cycles(7)),
        vec![[0, 2, 4, 6, 8, 10, 12]]
    );
}

#[test]
fn prefers_the_set_with_the_lowest_first_id() {
    let pairs = [
        (0, 1),
        (0, 2),
        (15, 1),
        (15, 2),
        (3, 4),
        (5, 6),
        (7, 8),
        (9, 10),
        (11, 12),
    ];
    let arcs: Arcs = pairs.iter().flat_map(|&(u, v)| [(u, v), (v, u)]).collect();
    assert_eq!(run_on(16, &arcs), vec![[0, 3, 5, 7, 9, 11, 15]]);
}

#[test]
fn peels_a_long_path_without_mistaking_it_for_a_cycle() {
    let path: Arcs = (0..MAX_VERTICES - 1).map(|i| (i, i + 1)).collect();
    assert_eq!(run_on(16, &path), vec![[0, 1, 2, 3, 4, 5, 6]]);
}

#[test]
fn returns_nothing_when_eight_vertices_are_needed() {
    assert_eq!(run_on(16, &disjoint_two_cycles(8)), Vec::<[u32; K]>::new());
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
            "combinations(7)",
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

    let sets = &stages[4].resolution;
    assert_eq!(sets.kind(), ResolutionKind::Bounded);
    assert_eq!(sets.lo().to_string(), "0");
    assert_eq!(sets.hi(), Some(candidates.lo()));
}

fn graph() -> impl Strategy<Value = (usize, Arcs)> {
    (K..=MAX_VERTICES).prop_flat_map(|n| (Just(n), proptest::collection::vec((0..n, 0..n), 0..=40)))
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(32))]

    #[test]
    fn matches_cycle_branching_on_random_graphs((n, arcs) in graph()) {
        prop_assert_eq!(run_on(n, &arcs), lowest_set_by_cycle_branching(n, &arcs));
    }
}
