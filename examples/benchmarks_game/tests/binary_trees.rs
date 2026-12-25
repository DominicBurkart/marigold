mod common;

use std::collections::BTreeSet;

use benchmarks_game::binary_trees::{
    count, deepest, depth_of, groups, node_at, nodes_of_a_tree, none, run, trees_in, Node, Tally,
    SOURCE,
};
use benchmarks_game::block_on;
use proptest::prelude::*;

const DEEPEST: u32 = 10;
const SHALLOWEST: u32 = 4;
const NODES: i32 = 135_854;
const PUBLISHED_OUTPUT_URL: &str =
    "https://benchmarksgame-team.pages.debian.net/benchmarksgame/download/binarytrees-output.txt";
const PUBLISHED_OUTPUT_BYTES: usize = 223;
const PUBLISHED_OUTPUT_SHA256: &str =
    "b7f92c56b5d8aeb0a4d698842d1d87a57b4909865c3c84e5e10313e16663c3cb";

struct Tree {
    left: Option<Box<Tree>>,
    right: Option<Box<Tree>>,
}

fn bottom_up(depth: u32) -> Box<Tree> {
    if depth == 0 {
        return Box::new(Tree {
            left: None,
            right: None,
        });
    }
    let left = bottom_up(depth - 1);
    let right = bottom_up(depth - 1);
    Box::new(Tree {
        left: Some(left),
        right: Some(right),
    })
}

fn walk(tree: &Tree) -> u32 {
    1 + tree.left.as_deref().map_or(0, walk) + tree.right.as_deref().map_or(0, walk)
}

fn numbered(tree: &Tree, id: u32, into: &mut BTreeSet<(u32, u32, u32)>) {
    let left = tree.left.as_deref().map_or(0, |child| {
        numbered(child, 2 * id, into);
        2 * id
    });
    let right = tree.right.as_deref().map_or(0, |child| {
        numbered(child, 2 * id + 1, into);
        2 * id + 1
    });
    assert!(into.insert((id, left, right)));
}

fn groups_by_allocation() -> Vec<(u32, u32, u32)> {
    let mut found = Vec::new();
    let stretch = bottom_up(DEEPEST + 1);
    found.push((DEEPEST + 1, 1, walk(&stretch)));
    drop(stretch);
    let long_lived = bottom_up(DEEPEST);
    for depth in (SHALLOWEST..=DEEPEST).step_by(2) {
        let trees = 1 << (DEEPEST - depth + SHALLOWEST);
        let mut check = 0;
        for _ in 0..trees {
            check += walk(&bottom_up(depth));
        }
        found.push((depth, trees, check));
    }
    found.push((DEEPEST, 1, walk(&long_lived)));
    found
}

fn groups_of(tally: &Tally) -> Vec<(u32, u32, u32)> {
    vec![
        (11, tally.stretch_trees, tally.stretch_nodes),
        (4, tally.depth_4_trees, tally.depth_4_nodes),
        (6, tally.depth_6_trees, tally.depth_6_nodes),
        (8, tally.depth_8_trees, tally.depth_8_nodes),
        (10, tally.depth_10_trees, tally.depth_10_nodes),
        (10, tally.long_lived_trees, tally.long_lived_nodes),
    ]
}

fn report(groups: &[(u32, u32, u32)]) -> String {
    let last = groups.len() - 1;
    let mut text = String::new();
    for (index, (depth, trees, check)) in groups.iter().enumerate() {
        if index == 0 {
            text.push_str(&format!("stretch tree of depth {depth}\t check: {check}\n"));
        } else if index == last {
            text.push_str(&format!(
                "long lived tree of depth {depth}\t check: {check}\n"
            ));
        } else {
            text.push_str(&format!(
                "{trees}\t trees of depth {depth}\t check: {check}\n"
            ));
        }
    }
    text
}

fn links(node: Node) -> (u8, u32, u32, u32, u32) {
    (node.group, node.tree, node.id, node.left, node.right)
}

fn first_node_of(group: u8) -> i32 {
    (0..group)
        .map(|earlier| trees_in(earlier) * nodes_of_a_tree(depth_of(earlier)))
        .sum::<u32>() as i32
}

#[test]
fn sizes_are_the_documented_ones() {
    assert_eq!(deepest(), DEEPEST);
    assert_eq!(groups(), 6);
    let depths: Vec<u32> = (0..6).map(depth_of).collect();
    assert_eq!(depths, [11, 4, 6, 8, 10, 10]);
    let trees: Vec<u32> = (0..6).map(trees_in).collect();
    assert_eq!(trees, [1, 1024, 256, 64, 16, 1]);
    assert_eq!(nodes_of_a_tree(0), 1);
    assert_eq!(nodes_of_a_tree(1), 3);
    assert_eq!(nodes_of_a_tree(4), 31);
    assert_eq!(first_node_of(6), NODES);
}

#[test]
fn run_counts_what_walking_allocated_trees_counts() {
    let found = block_on(run());
    assert_eq!(found.len(), 1);
    assert_eq!(groups_of(&found[0]), groups_by_allocation());
}

#[test]
fn report_of_the_run_has_the_digest_of_the_published_output() {
    let found = block_on(run());
    let text = report(&groups_of(&found[0]));
    assert_eq!(text.len(), PUBLISHED_OUTPUT_BYTES, "{PUBLISHED_OUTPUT_URL}");
    assert_eq!(
        common::sha256_hex(text.as_bytes()),
        PUBLISHED_OUTPUT_SHA256,
        "{PUBLISHED_OUTPUT_URL}"
    );
}

#[test]
fn every_node_but_the_roots_is_the_child_of_one_node() {
    let tally = block_on(run())[0];
    let groups = groups_of(&tally);
    let trees: u32 = groups.iter().map(|group| group.1).sum();
    let nodes: u32 = groups.iter().map(|group| group.2).sum();
    assert_eq!(trees, 1362);
    assert_eq!(nodes, NODES as u32);
    assert_eq!(tally.children, nodes - trees);
}

#[test]
fn nodes_of_one_tree_of_each_group_are_those_of_an_allocated_tree() {
    for group in 0..6 {
        let depth = depth_of(group);
        let mut expected = BTreeSet::new();
        numbered(&bottom_up(depth), 1, &mut expected);
        let last_tree = trees_in(group) - 1;
        let nodes = nodes_of_a_tree(depth) as i32;
        let first = first_node_of(group) + last_tree as i32 * nodes;
        let mut found = BTreeSet::new();
        for index in first..first + nodes {
            let node = node_at(index);
            assert_eq!((node.group, node.tree), (group, last_tree));
            assert!(found.insert((node.id, node.left, node.right)));
        }
        assert_eq!(found, expected);
    }
}

#[test]
fn indices_decode_as_worked_by_hand() {
    assert_eq!(links(node_at(0)), (0, 0, 1, 2, 3));
    assert_eq!(links(node_at(1)), (0, 0, 2, 4, 5));
    assert_eq!(links(node_at(2046)), (0, 0, 2047, 4094, 4095));
    assert_eq!(links(node_at(2047)), (0, 0, 2048, 0, 0));
    assert_eq!(links(node_at(4094)), (0, 0, 4095, 0, 0));
    assert_eq!(links(node_at(4095)), (1, 0, 1, 2, 3));
    assert_eq!(links(node_at(4095 + 14)), (1, 0, 15, 30, 31));
    assert_eq!(links(node_at(4095 + 15)), (1, 0, 16, 0, 0));
    assert_eq!(links(node_at(4095 + 31)), (1, 1, 1, 2, 3));
    assert_eq!(links(node_at(4095 + 31_744)), (2, 0, 1, 2, 3));
    assert_eq!(links(node_at(4095 + 31_744 - 1)), (1, 1023, 31, 0, 0));
    assert_eq!(links(node_at(NODES - 2047)), (5, 0, 1, 2, 3));
    assert_eq!(links(node_at(NODES - 1)), (5, 0, 2047, 0, 0));
}

#[test]
#[should_panic(expected = "node 135854 is beyond the last tree")]
fn an_index_after_the_last_node_panics() {
    node_at(NODES);
}

#[test]
fn one_node_adds_to_its_group_and_a_root_adds_a_tree() {
    let node = |group, id, left, right| Node {
        group,
        tree: 7,
        id,
        left,
        right,
    };
    let empty = none();
    assert_eq!(
        groups_of(&empty),
        [
            (11, 0, 0),
            (4, 0, 0),
            (6, 0, 0),
            (8, 0, 0),
            (10, 0, 0),
            (10, 0, 0)
        ]
    );
    assert_eq!(empty.children, 0);
    let root = count(empty, node(2, 1, 2, 3));
    assert_eq!(
        (root.depth_6_trees, root.depth_6_nodes, root.children),
        (1, 1, 2)
    );
    let leaf = count(root, node(2, 64, 0, 0));
    assert_eq!(
        (leaf.depth_6_trees, leaf.depth_6_nodes, leaf.children),
        (1, 2, 2)
    );
    let mut each = none();
    for group in 0..6 {
        each = count(each, node(group, 1, 0, 0));
        each = count(each, node(group, 2, 4, 0));
    }
    assert_eq!(
        groups_of(&each),
        [
            (11, 1, 2),
            (4, 1, 2),
            (6, 1, 2),
            (8, 1, 2),
            (10, 1, 2),
            (10, 1, 2)
        ]
    );
    assert_eq!(each.children, 6);
}

#[test]
#[should_panic(expected = "6 is not a group of trees")]
fn a_node_of_a_seventh_group_panics() {
    count(
        none(),
        Node {
            group: 6,
            tree: 0,
            id: 1,
            left: 0,
            right: 0,
        },
    );
}

#[test]
fn node_count_is_exact_but_classes_are_constant_gap_issue_415() {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(
        report.stages,
        ["input: 135854", "map(...): 135854", "fold(...): 1"]
    );
    assert_eq!(report.time, "O(1)");
    assert_eq!(report.exact_time, "O(2)");
}

#[test]
fn no_tree_is_held_so_space_is_constant_gap_issue_502_not_proposed() {
    let report = common::analyze(SOURCE, 0);
    assert_eq!(report.space, "O(1)");
    assert_eq!(report.exact_space, "O(2)");
    assert!(!report.collects_input);
}

proptest! {
    #![proptest_config(common::seeded(256, 503))]

    #[test]
    fn a_random_index_is_one_node_of_a_perfect_tree(index in 0..NODES) {
        let node = node_at(index);
        let nodes = nodes_of_a_tree(depth_of(node.group));
        prop_assert!(node.group < 6);
        prop_assert!(node.tree < trees_in(node.group));
        prop_assert!(node.id >= 1 && node.id <= nodes);
        let level = node.id.ilog2();
        if level == depth_of(node.group) {
            prop_assert_eq!((node.left, node.right), (0, 0));
        } else {
            prop_assert_eq!((node.left, node.right), (2 * node.id, 2 * node.id + 1));
        }
        let back = first_node_of(node.group) + (node.tree * nodes + node.id - 1) as i32;
        prop_assert_eq!(back, index);
    }
}
