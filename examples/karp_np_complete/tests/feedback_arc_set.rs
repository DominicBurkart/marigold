#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::feedback_arc_set::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;

const K: usize = 5;
const VERTICES: usize = 8;

type Arcs = Vec<(usize, usize)>;

fn read_rows(dir: &Path) -> Vec<(usize, usize, u64)> {
    let text = fs::read_to_string(dir.join("arcs.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,from,to,graph"));
    lines
        .enumerate()
        .map(|(row, line)| {
            let fields: Vec<&str> = line.split(',').collect();
            assert_eq!(fields.len(), 4);
            assert_eq!(fields[0].parse::<usize>().unwrap(), row);
            (
                fields[1].parse().unwrap(),
                fields[2].parse().unwrap(),
                fields[3].parse().unwrap(),
            )
        })
        .collect()
}

fn read_arcs(dir: &Path) -> Arcs {
    read_rows(dir)
        .iter()
        .map(|&(from, to, _)| (from, to))
        .collect()
}

fn write_arcs(dir: &Path, arcs: &[(usize, usize)]) {
    let graph = arcs
        .iter()
        .fold(0u64, |graph, &(from, to)| graph | 1 << (8 * from + to));
    let mut text = String::from("id,from,to,graph\n");
    for (id, (from, to)) in arcs.iter().enumerate() {
        text.push_str(&format!("{id},{from},{to},{graph}\n"));
    }
    fs::write(dir.join("arcs.csv"), text).unwrap();
}

fn find_cycle(arcs: &[(usize, usize)], removed: &[usize]) -> Option<Vec<usize>> {
    fn visit(
        at: usize,
        arcs: &[(usize, usize)],
        removed: &[usize],
        vertices: &mut Vec<usize>,
        taken: &mut Vec<usize>,
        finished: &mut [bool],
    ) -> Option<Vec<usize>> {
        if let Some(start) = vertices.iter().position(|&seen| seen == at) {
            return Some(taken[start..].to_vec());
        }
        if finished[at] {
            return None;
        }
        vertices.push(at);
        for (id, &(from, to)) in arcs.iter().enumerate() {
            if from == at && !removed.contains(&id) {
                taken.push(id);
                let cycle = visit(to, arcs, removed, vertices, taken, finished);
                if cycle.is_some() {
                    return cycle;
                }
                taken.pop();
            }
        }
        vertices.pop();
        finished[at] = true;
        None
    }
    let mut finished = [false; VERTICES];
    (0..VERTICES).find_map(|start| {
        visit(
            start,
            arcs,
            removed,
            &mut Vec::new(),
            &mut Vec::new(),
            &mut finished,
        )
    })
}

fn breakable(arcs: &[(usize, usize)], removed: &mut Vec<usize>, barred: &[bool]) -> bool {
    let Some(cycle) = find_cycle(arcs, removed) else {
        return true;
    };
    if removed.len() == K {
        return false;
    }
    for arc in cycle {
        if !barred[arc] {
            removed.push(arc);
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
    let mut barred = vec![false; arcs.len()];
    for arc in 0..arcs.len() {
        if removed.len() == K {
            break;
        }
        removed.push(arc);
        let room = arcs.len() - barred.iter().filter(|&&out| out).count() >= K;
        if !(room && breakable(arcs, &mut removed.clone(), &barred)) {
            removed.pop();
            barred[arc] = true;
        }
    }
    if removed.len() == K && breakable(arcs, &mut removed.clone(), &barred) {
        vec![std::array::from_fn(|i| removed[i] as u32)]
    } else {
        Vec::new()
    }
}

fn run_on(arcs: &[(usize, usize)]) -> Vec<[u32; K]> {
    let mut distinct = arcs.to_vec();
    distinct.sort_unstable();
    distinct.dedup();
    assert_eq!(distinct.len(), arcs.len());
    assert!(arcs.iter().all(|&(u, v)| u < VERTICES && v < VERTICES));
    let dir = tempfile::tempdir().unwrap();
    write_arcs(dir.path(), arcs);
    karp_np_complete::block_on(run_in(dir.path()))
}

fn forward_arcs(count: usize) -> Arcs {
    (0..VERTICES)
        .flat_map(|u| (u + 1..VERTICES).map(move |v| (u, v)))
        .take(count)
        .collect()
}

fn two_cycles_at_vertex_zero(count: usize) -> Arcs {
    (1..=count).flat_map(|v| [(0, v), (v, 0)]).collect()
}

fn choose(n: usize, k: usize) -> u64 {
    (0..k as u64).fold(1, |count, i| count * (n as u64 - i) / (i + 1))
}

#[test]
fn instance_has_distinct_arcs_and_every_row_holds_the_graph() {
    let rows = read_rows(Path::new(INSTANCE_DIR));
    let mut graph = 0u64;
    for &(from, to, _) in &rows {
        assert!(from < VERTICES && to < VERTICES);
        assert_eq!((graph >> (8 * from + to)) & 1, 0);
        graph |= 1 << (8 * from + to);
    }
    assert!(rows.iter().all(|row| row.2 == graph));
}

#[test]
fn returns_the_lowest_set_that_cycle_branching_finds() {
    let arcs = read_arcs(Path::new(INSTANCE_DIR));
    let witness = lowest_set_by_cycle_branching(&arcs);
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn removes_the_first_arcs_from_an_acyclic_graph() {
    assert_eq!(run_on(&forward_arcs(20)), vec![[0, 1, 2, 3, 4]]);
}

#[test]
fn removes_every_self_loop() {
    let mut arcs = forward_arcs(12);
    for (position, vertex) in [(2, 0), (6, 1), (9, 3), (14, 6), (16, 7)] {
        arcs.insert(position, (vertex, vertex));
    }
    assert_eq!(run_on(&arcs), vec![[2, 6, 9, 14, 16]]);
}

#[test]
fn keeps_the_lowest_of_many_sets_that_break_two_cycles() {
    let arcs = two_cycles_at_vertex_zero(5);
    assert_eq!(run_on(&arcs), vec![[0, 2, 4, 6, 8]]);
}

#[test]
fn prefers_the_set_with_the_lowest_first_id() {
    let arcs = [
        (0, 2),
        (1, 4),
        (1, 5),
        (2, 2),
        (4, 4),
        (6, 6),
        (2, 1),
        (4, 0),
        (3, 1),
        (0, 3),
        (5, 0),
    ];
    assert_eq!(run_on(&arcs), vec![[0, 3, 4, 5, 8]]);
}

#[test]
fn returns_nothing_when_six_arcs_are_needed() {
    let arcs = two_cycles_at_vertex_zero(6);
    assert_eq!(run_on(&arcs), Vec::<[u32; K]>::new());
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let m = read_rows(Path::new(INSTANCE_DIR)).len();
    assert!(choose(m, K) >= 10_000);
}

#[test]
fn candidate_count_is_m_choose_k() {
    let sizes = InputSizes::new().bind(0, "m").unwrap();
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
    assert_eq!(candidates.lo().to_string(), format!("C($m, {K})"));
    assert_eq!(candidates.hi(), Some(candidates.lo()));

    let m = read_rows(Path::new(INSTANCE_DIR)).len();
    let bound = SizeBindings::from([(SizeName::new("m").unwrap(), BigUint::from(m))]);
    let evaluated = candidates.evaluate(&bound);
    assert_eq!(evaluated.lo, Some(BigUint::from(choose(m, K))));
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
        cells in proptest::sample::subsequence((0..64usize).collect::<Vec<_>>(), K..=20)
            .prop_shuffle(),
    ) {
        let arcs: Arcs = cells.iter().map(|cell| (cell / 8, cell % 8)).collect();
        prop_assert_eq!(run_on(&arcs), lowest_set_by_cycle_branching(&arcs));
    }
}
