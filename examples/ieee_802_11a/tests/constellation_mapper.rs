#![cfg(feature = "io")]

mod common;

use std::collections::BTreeSet;
use std::path::Path;

use common::{analyze, assert_committed, cases, group_rows, instance, random_bits, read_groups};
use ieee_802_11a::block_on;
use ieee_802_11a::constellation_mapper::{mean_power, run, run_in, INSTANCE_DIR, SOURCE};
use proptest::prelude::*;

const GROUPS: usize = 12_096;
const WIDTH: usize = 4;
const HEADER: &str = "first,second,third,fourth";

fn generated_bits() -> Vec<u8> {
    random_bits(55, GROUPS * WIDTH)
}

fn mapped(bits: &[u8]) -> Vec<(i8, i8)> {
    let dir = instance(&[("groups.csv", group_rows(bits, WIDTH, HEADER))]);
    points(dir.path())
}

fn points(dir: &Path) -> Vec<(i8, i8)> {
    block_on(run_in(dir))
        .into_iter()
        .map(|point| (point.in_phase, point.quadrature))
        .collect()
}

fn level_by_gray_decoding(earlier: u8, later: u8) -> i8 {
    let rank = (earlier << 1) | (earlier ^ later);
    2 * rank as i8 - 3
}

fn map_by_gray_decoding(bits: &[u8]) -> Vec<(i8, i8)> {
    bits.chunks(WIDTH)
        .map(|group| {
            (
                level_by_gray_decoding(group[0], group[1]),
                level_by_gray_decoding(group[2], group[3]),
            )
        })
        .collect()
}

fn every_group() -> Vec<u8> {
    (0..16u8)
        .flat_map(|group| (0..WIDTH).rev().map(move |place| (group >> place) & 1))
        .collect()
}

#[test]
fn committed_instance_is_what_the_generator_writes() {
    assert_committed(
        INSTANCE_DIR,
        "groups.csv",
        &group_rows(&generated_bits(), WIDTH, HEADER),
    );
}

#[test]
fn maps_every_group_of_the_instance() {
    let bits = read_groups(Path::new(INSTANCE_DIR), "groups.csv", HEADER);
    assert_eq!(bits.len(), GROUPS * WIDTH);
    let output: Vec<(i8, i8)> = block_on(run())
        .into_iter()
        .map(|point| (point.in_phase, point.quadrature))
        .collect();
    assert_eq!(output.len(), 12_096);
    assert_eq!(output, map_by_gray_decoding(&bits));
}

#[test]
fn the_sixteen_groups_fill_the_four_by_four_grid() {
    let output: BTreeSet<(i8, i8)> = mapped(&every_group()).into_iter().collect();
    let grid: BTreeSet<(i8, i8)> = [-3i8, -1, 1, 3]
        .iter()
        .flat_map(|&i| [-3i8, -1, 1, 3].map(|q| (i, q)))
        .collect();
    assert_eq!(output, grid);
}

#[test]
fn nearest_neighbours_differ_in_exactly_one_bit() {
    let groups = every_group();
    let output = mapped(&groups);
    let mut neighbours = 0;
    for a in 0..16 {
        for b in 0..16 {
            let distance = (output[a].0 - output[b].0).abs() + (output[a].1 - output[b].1).abs();
            if distance == 2 {
                neighbours += 1;
                let differing = (0..WIDTH)
                    .filter(|place| groups[WIDTH * a + place] != groups[WIDTH * b + place])
                    .count();
                assert_eq!(differing, 1, "groups {a} and {b}");
            }
        }
    }
    assert_eq!(neighbours, 48);
}

#[test]
fn the_first_pair_sets_only_the_in_phase_level() {
    let output = mapped(&every_group());
    for (group, point) in output.iter().enumerate() {
        assert_eq!(point.0, output[group & 0b1100].0);
        assert_eq!(point.1, output[group & 0b0011].1);
    }
}

#[test]
fn a_first_bit_of_one_is_on_the_positive_side() {
    let output = mapped(&every_group());
    for (group, point) in output.iter().enumerate() {
        assert_eq!(point.0 > 0, group & 0b1000 != 0);
        assert_eq!(point.1 > 0, group & 0b0010 != 0);
    }
}

#[test]
fn the_mean_power_of_the_sixteen_points_is_the_stated_divisor() {
    let total: u32 = mapped(&every_group())
        .iter()
        .map(|&(i, q)| (i32::from(i).pow(2) + i32::from(q).pow(2)) as u32)
        .sum();
    assert_eq!(total, 16 * mean_power());
}

#[test]
fn emits_nothing_for_an_empty_file() {
    assert_eq!(mapped(&[]), []);
}

#[test]
#[should_panic]
fn a_value_that_is_not_a_bit_is_rejected() {
    let dir = instance(&[("groups.csv", format!("{HEADER}\n0,1,2,0\n"))]);
    block_on(run_in(dir.path()));
}

#[test]
fn emits_one_point_per_row_grouped_in_the_file_gap_issue_502() {
    let report = analyze(SOURCE);
    assert_eq!(
        report.stages,
        ["input: $n", "ok_or_panic(): $n", "map(...): $n"]
    );
    assert_eq!(report.time, "O(n)");
    assert_eq!(report.exact_time, "O(2n)");
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
}

proptest! {
    #![proptest_config(cases(64))]

    #[test]
    fn matches_gray_decoding_on_random_files(
        groups in 0usize..=24,
        seed in any::<u64>(),
    ) {
        let bits = random_bits(seed, groups * WIDTH);
        prop_assert_eq!(mapped(&bits), map_by_gray_decoding(&bits));
    }
}
