#![cfg(feature = "io")]

use std::fs;
use std::path::Path;

use karp_np_complete::set_packing::{run, run_in, INSTANCE_DIR, SOURCE};
use marigold_grammar::complexity::{ComplexityClass, SizeBindings, SizeName};
use marigold_grammar::marigold_analyze_with_sizes;
use marigold_grammar::sizes::{InputSizes, ResolutionKind};
use num_bigint::BigUint;
use proptest::prelude::*;

const K: usize = 4;

fn read_family(dir: &Path) -> Vec<u64> {
    let text = fs::read_to_string(dir.join("sets.csv")).unwrap();
    let mut lines = text.lines();
    assert_eq!(lines.next(), Some("id,members"));
    lines
        .enumerate()
        .map(|(row, line)| {
            let (id, members) = line.split_once(',').unwrap();
            assert_eq!(id.parse::<usize>().unwrap(), row);
            members.parse().unwrap()
        })
        .collect()
}

fn write_family(dir: &Path, family: &[u64]) {
    let mut text = String::from("id,members\n");
    for (id, members) in family.iter().enumerate() {
        text.push_str(&format!("{id},{members}\n"));
    }
    fs::write(dir.join("sets.csv"), text).unwrap();
}

fn grow(family: &[u64], chosen: &mut Vec<usize>, used: u64) -> bool {
    if chosen.len() == K {
        return true;
    }
    let first = chosen.last().map_or(0, |&last| last + 1);
    for set in first..family.len() {
        if family[set] & used == 0 {
            chosen.push(set);
            if grow(family, chosen, used | family[set]) {
                return true;
            }
            chosen.pop();
        }
    }
    false
}

fn first_packing_by_backtracking(family: &[u64]) -> Vec<[u32; K]> {
    let mut chosen = Vec::new();
    if grow(family, &mut chosen, 0) {
        vec![std::array::from_fn(|i| chosen[i] as u32)]
    } else {
        Vec::new()
    }
}

fn choose(n: usize, k: usize) -> u64 {
    (0..k as u64).fold(1, |count, i| count * (n as u64 - i) / (i + 1))
}

#[test]
fn instance_is_a_family_of_distinct_nonempty_sets() {
    let family = read_family(Path::new(INSTANCE_DIR));
    for (i, set) in family.iter().enumerate() {
        assert_ne!(*set, 0);
        assert!(!family[..i].contains(set));
    }
}

#[test]
fn returns_the_first_packing_that_backtracking_finds() {
    let witness = first_packing_by_backtracking(&read_family(Path::new(INSTANCE_DIR)));
    assert_eq!(witness.len(), 1);
    assert_eq!(karp_np_complete::block_on(run()), witness);
}

#[test]
fn witness_sets_have_as_many_elements_as_their_union() {
    let family = read_family(Path::new(INSTANCE_DIR));
    let found = karp_np_complete::block_on(run());
    assert_eq!(found.len(), 1);
    let ids = found[0];
    assert!(ids.windows(2).all(|pair| pair[0] < pair[1]));
    let sets = ids.map(|id| family[id as usize]);
    let union = sets.iter().fold(0, |union, set| union | set);
    let sizes: u32 = sets.iter().map(|set| set.count_ones()).sum();
    assert_eq!(sizes, union.count_ones());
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

    let packings = &stages[4].resolution;
    assert_eq!(packings.kind(), ResolutionKind::Bounded);
    assert_eq!(packings.lo().to_string(), "0");
    assert_eq!(packings.hi(), Some(candidates.lo()));
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn matches_backtracking_on_random_families(
        masks in proptest::collection::vec(any::<[u16; 3]>(), 0..=9),
    ) {
        let family: Vec<u64> = masks.iter().map(|m| u64::from(m[0] & m[1] & m[2])).collect();
        let dir = tempfile::tempdir().unwrap();
        write_family(dir.path(), &family);
        prop_assert_eq!(read_family(dir.path()), family.clone());
        let found = karp_np_complete::block_on(run_in(dir.path()));
        prop_assert_eq!(found, first_packing_by_backtracking(&family));
    }
}
