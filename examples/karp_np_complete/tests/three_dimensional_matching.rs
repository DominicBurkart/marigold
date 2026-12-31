#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::three_dimensional_matching::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;

const K: usize = 4;

type Triple = [usize; 3];

fn read_triples(dir: &Path) -> Vec<Triple> {
    let text = fs::read_to_string(dir.join("triples.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,x,y,z"));
    lines
        .enumerate()
        .map(|(row, line)| {
            let fields: Vec<usize> = line.split(',').map(|f| f.parse().unwrap()).collect();
            assert_eq!(fields.len(), 4);
            assert_eq!(fields[0], row);
            [fields[1], fields[2], fields[3]]
        })
        .collect()
}

fn write_triples(dir: &Path, triples: &[Triple]) {
    let mut text = String::from("id,x,y,z\n");
    for (id, [x, y, z]) in triples.iter().enumerate() {
        text.push_str(&format!("{id},{x},{y},{z}\n"));
    }
    fs::write(dir.join("triples.csv"), text).unwrap();
}

fn assign(
    triples: &[Triple],
    x: usize,
    used: [[bool; K]; 2],
    chosen: &mut Vec<u32>,
    matchings: &mut Vec<[u32; K]>,
) {
    if x == K {
        let mut ids: [u32; K] = std::array::from_fn(|i| chosen[i]);
        ids.sort_unstable();
        matchings.push(ids);
        return;
    }
    for (id, triple) in triples.iter().enumerate() {
        if triple[0] == x && !used[0][triple[1]] && !used[1][triple[2]] {
            let mut used = used;
            used[0][triple[1]] = true;
            used[1][triple[2]] = true;
            chosen.push(id as u32);
            assign(triples, x + 1, used, chosen, matchings);
            chosen.pop();
        }
    }
}

fn lowest_matching_by_assigning_each_x(triples: &[Triple]) -> Vec<[u32; K]> {
    let mut matchings = Vec::new();
    assign(triples, 0, [[false; K]; 2], &mut Vec::new(), &mut matchings);
    matchings.into_iter().min().into_iter().collect()
}

fn choose(n: usize, k: usize) -> u64 {
    (0..k as u64).fold(1, |count, i| count * (n as u64 - i) / (i + 1))
}

#[test]
fn instance_is_a_set_of_triples_with_coordinates_in_range() {
    let triples = read_triples(Path::new(INSTANCE_DIR));
    for (i, triple) in triples.iter().enumerate() {
        assert!(triple.iter().all(|&coordinate| coordinate < K));
        assert!(!triples[..i].contains(triple));
    }
}

#[test]
fn returns_the_lowest_matching_that_assignment_finds() {
    let witness = lowest_matching_by_assigning_each_x(&read_triples(Path::new(INSTANCE_DIR)));
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn witness_uses_every_element_of_each_set_once() {
    let triples = read_triples(Path::new(INSTANCE_DIR));
    let found = karp_np_complete::block_on(run());
    assert_eq!(found.len(), 1);
    let ids = found[0];
    assert!(ids.windows(2).all(|pair| pair[0] < pair[1]));
    let seen: [[usize; K]; 3] = std::array::from_fn(|axis| {
        let mut values = ids.map(|id| triples[id as usize][axis]);
        values.sort_unstable();
        values
    });
    assert_eq!(seen, [[0, 1, 2, 3]; 3]);
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let n = read_triples(Path::new(INSTANCE_DIR)).len();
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

    let n = read_triples(Path::new(INSTANCE_DIR)).len();
    let bound = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(n))]);
    let evaluated = candidates.evaluate(&bound);
    assert_eq!(evaluated.lo, Some(BigUint::from(choose(n, K))));
    assert_eq!(evaluated.hi, evaluated.lo);

    let matchings = &stages[4].resolution;
    assert_eq!(matchings.kind(), ResolutionKind::Bounded);
    assert_eq!(matchings.lo().to_string(), "0");
    assert_eq!(matchings.hi(), Some(candidates.lo()));
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn matches_assignment_on_random_triples(
        drawn in proptest::collection::vec([0usize..K, 0usize..K, 0usize..K], 0..=20),
    ) {
        let mut triples: Vec<Triple> = Vec::new();
        for triple in drawn {
            if !triples.contains(&triple) {
                triples.push(triple);
            }
        }
        let dir = tempfile::tempdir().unwrap();
        write_triples(dir.path(), &triples);
        prop_assert_eq!(read_triples(dir.path()), triples.clone());
        let found = karp_np_complete::block_on(run_in(dir.path()));
        prop_assert_eq!(found, lowest_matching_by_assigning_each_x(&triples));
    }
}
