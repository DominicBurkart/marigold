#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::set_cover::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;

const K: usize = 4;

struct Row {
    members: u64,
    universe: u64,
}

fn read_rows(dir: &Path) -> Vec<Row> {
    let text = fs::read_to_string(dir.join("sets.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,members,universe"));
    lines
        .enumerate()
        .map(|(row, line)| {
            let fields: Vec<&str> = line.split(',').collect();
            assert_eq!(fields.len(), 3);
            assert_eq!(fields[0].parse::<usize>().unwrap(), row);
            Row {
                members: fields[1].parse().unwrap(),
                universe: fields[2].parse().unwrap(),
            }
        })
        .collect()
}

fn read_family(dir: &Path) -> Vec<u64> {
    read_rows(dir).iter().map(|row| row.members).collect()
}

fn union_of(family: &[u64]) -> u64 {
    family.iter().fold(0, |union, set| union | set)
}

fn write_family(dir: &Path, family: &[u64]) {
    let universe = union_of(family);
    let mut text = String::from("id,members,universe\n");
    for (id, members) in family.iter().enumerate() {
        text.push_str(&format!("{id},{members},{universe}\n"));
    }
    fs::write(dir.join("sets.csv"), text).unwrap();
}

fn grow(family: &[u64], chosen: &mut Vec<usize>, missing: u64) -> bool {
    if chosen.len() == K {
        return missing == 0;
    }
    let first = chosen.last().map_or(0, |&last| last + 1);
    if missing & !union_of(&family[first..]) != 0 {
        return false;
    }
    for set in first..family.len() {
        chosen.push(set);
        if grow(family, chosen, missing & !family[set]) {
            return true;
        }
        chosen.pop();
    }
    false
}

fn first_cover_by_backtracking(family: &[u64]) -> Vec<[u32; K]> {
    let mut chosen = Vec::new();
    if grow(family, &mut chosen, union_of(family)) {
        vec![std::array::from_fn(|i| chosen[i] as u32)]
    } else {
        Vec::new()
    }
}

fn choose(n: usize, k: usize) -> u64 {
    (0..k as u64).fold(1, |count, i| count * (n as u64 - i) / (i + 1))
}

#[test]
fn universe_column_is_the_union_of_all_rows() {
    let rows = read_rows(Path::new(INSTANCE_DIR));
    let union = union_of(&read_family(Path::new(INSTANCE_DIR)));
    assert_ne!(union, 0);
    for row in rows {
        assert_eq!(row.universe, union);
    }
}

#[test]
fn returns_the_first_cover_that_backtracking_finds() {
    let witness = first_cover_by_backtracking(&read_family(Path::new(INSTANCE_DIR)));
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn every_element_of_the_family_is_in_a_witness_set() {
    let family = read_family(Path::new(INSTANCE_DIR));
    let found = karp_np_complete::block_on(run());
    assert_eq!(found.len(), 1);
    let ids = found[0];
    assert!(ids.windows(2).all(|pair| pair[0] < pair[1]));
    for element in 0..64 {
        let holds = |set: u64| (set >> element) & 1 == 1;
        let in_family = family.iter().any(|&set| holds(set));
        let in_witness = ids.iter().any(|&id| holds(family[id as usize]));
        assert_eq!(in_witness, in_family);
    }
}

#[test]
fn pushes_at_least_ten_thousand_candidates() {
    let n = read_family(Path::new(INSTANCE_DIR)).len();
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

    let n = read_family(Path::new(INSTANCE_DIR)).len();
    let bound = SizeBindings::from([(SizeName::new("n").unwrap(), BigUint::from(n))]);
    let evaluated = candidates.evaluate(&bound);
    assert_eq!(evaluated.lo, Some(BigUint::from(choose(n, K))));
    assert_eq!(evaluated.hi, evaluated.lo);

    let covers = &stages[4].resolution;
    assert_eq!(covers.kind(), ResolutionKind::Bounded);
    assert_eq!(covers.lo().to_string(), "0");
    assert_eq!(covers.hi(), Some(candidates.lo()));
}

#[test]
fn a_family_whose_only_near_cover_misses_element_zero_has_no_witness() {
    let dir = tempfile::tempdir().unwrap();
    write_family(dir.path(), &[0b00001, 0b00010, 0b00100, 0b01000, 0b10000]);
    let found = karp_np_complete::block_on(run_in(dir.path()));
    assert!(found.is_empty());
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn matches_backtracking_on_random_families(
        masks in proptest::collection::vec(any::<[u16; 2]>(), 0..=9),
    ) {
        let family: Vec<u64> = masks.iter().map(|m| u64::from(m[0] & m[1])).collect();
        let dir = tempfile::tempdir().unwrap();
        write_family(dir.path(), &family);
        prop_assert_eq!(read_family(dir.path()), family.clone());
        let found = karp_np_complete::block_on(run_in(dir.path()));
        prop_assert_eq!(found, first_cover_by_backtracking(&family));
    }
}
