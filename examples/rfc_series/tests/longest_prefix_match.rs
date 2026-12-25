#![cfg(feature = "io")]

mod common;

use marigold_grammar::complexity::ComplexityClass;
use proptest::prelude::*;
use rfc_series::longest_prefix_match::{
    covers, destination, run, run_in, Choice, Route, INSTANCE_DIR, SOURCE,
};

const ROUTES: usize = 20_000;
const RFC_1812_SECTION_5_2_4_3_DESTINATION: [u8; 4] = [10, 144, 2, 5];
const DESTINATION: u32 = u32::from_be_bytes(RFC_1812_SECTION_5_2_4_3_DESTINATION);

#[derive(Default)]
struct Node {
    next_hop: Option<u32>,
    children: [Option<Box<Node>>; 2],
}

fn bit(address: u32, depth: u8) -> usize {
    ((address >> (31 - depth)) & 1) as usize
}

fn trie(routes: &[Route]) -> Node {
    let mut root = Node::default();
    for route in routes {
        let mut node = &mut root;
        for depth in 0..route.length {
            node = node.children[bit(route.prefix, depth)].get_or_insert_with(Box::default);
        }
        node.next_hop = Some(
            node.next_hop
                .map_or(route.next_hop, |hop| hop.min(route.next_hop)),
        );
    }
    root
}

fn deepest_route(root: &Node, address: u32) -> Vec<Choice> {
    let mut best = Vec::new();
    let mut node = Some(root);
    let mut depth = 0;
    while let Some(here) = node {
        if let Some(next_hop) = here.next_hop {
            best = vec![Choice {
                reachable: true,
                length: depth,
                next_hop,
            }];
        }
        if depth == 32 {
            break;
        }
        node = here.children[bit(address, depth)].as_deref();
        depth += 1;
    }
    best
}

fn no_route() -> Vec<Choice> {
    vec![Choice {
        reachable: false,
        length: 0,
        next_hop: 0,
    }]
}

fn lookup_in_trie(routes: &[Route]) -> Vec<Choice> {
    let found = deepest_route(&trie(routes), DESTINATION);
    if found.is_empty() {
        no_route()
    } else {
        found
    }
}

fn truncated(address: u32, length: u8) -> u32 {
    if length == 0 {
        0
    } else {
        address >> (32 - length) << (32 - length)
    }
}

fn is_on_the_path_of(route: Route, address: u32) -> bool {
    !deepest_route(&trie(&[route]), address).is_empty()
}

fn host_bits(route: &Route) -> u32 {
    route.prefix ^ truncated(route.prefix, route.length)
}

fn generated_routes() -> Vec<Route> {
    let mut random = common::Lcg::new(1812);
    (0..ROUTES)
        .map(|_| {
            let length = 8 + random.below(25) as u8;
            let next_hop = 0xc0a8_0000 + random.below(4096);
            let address = match random.below(10) {
                0 => DESTINATION,
                1 | 2 => DESTINATION ^ (1 << (32 - 1 - random.below(u32::from(length)))),
                _ => random.next_u32(),
            };
            let length = if address == DESTINATION {
                [0, 8, 12, 16, 20, 22][random.below(6) as usize]
            } else {
                length
            };
            Route {
                prefix: if next_hop % 3 == 1 {
                    address
                } else {
                    truncated(address, length)
                },
                length,
                next_hop,
            }
        })
        .collect()
}

fn csv(routes: &[Route]) -> String {
    let mut text = String::from("prefix,length,next_hop\n");
    for route in routes {
        text.push_str(&format!(
            "{},{},{}\n",
            route.prefix, route.length, route.next_hop
        ));
    }
    text
}

fn lookup(routes: &[Route]) -> Vec<Choice> {
    let dir = tempfile::tempdir().unwrap();
    common::write(dir.path(), "routes.csv", &csv(routes));
    rfc_series::block_on(run_in(dir.path()))
}

fn route(prefix: [u8; 4], length: u8, next_hop: u32) -> Route {
    Route {
        prefix: u32::from_be_bytes(prefix),
        length,
        next_hop,
    }
}

fn chosen(length: u8, next_hop: u32) -> Vec<Choice> {
    vec![Choice {
        reachable: true,
        length,
        next_hop,
    }]
}

#[test]
fn instance_file_is_what_the_generator_writes() {
    common::assert_instance_is_generated(INSTANCE_DIR, "routes.csv", &csv(&generated_routes()));
}

#[test]
fn destination_is_the_address_of_the_rfc_1812_section_5_2_4_3_examples() {
    assert_eq!(destination(), DESTINATION);
}

#[test]
fn choice_from_the_instance_is_the_deepest_route_in_the_trie() {
    let routes = generated_routes();
    let expected = lookup_in_trie(&routes);
    assert_eq!(expected[0].length, 22);
    assert_eq!(rfc_series::block_on(run()), expected);
}

#[test]
fn instance_has_many_matches_ties_and_near_misses() {
    let routes = generated_routes();
    let matching: Vec<&Route> = routes
        .iter()
        .filter(|route| is_on_the_path_of(**route, DESTINATION))
        .collect();
    assert!(matching.len() >= 1000);
    let longest = matching.iter().map(|route| route.length).max().unwrap();
    let tied = matching.iter().filter(|route| route.length == longest);
    assert!(tied.count() >= 2);
    assert!(routes
        .iter()
        .any(|route| route.length > longest && !is_on_the_path_of(*route, DESTINATION)));
    let with_host_bits = matching.iter().filter(|route| host_bits(route) != 0);
    assert!(with_host_bits.count() >= 100);
    let chosen = matching
        .iter()
        .filter(|route| route.length == longest)
        .min_by_key(|route| route.next_hop)
        .unwrap();
    assert!(host_bits(chosen) != 0);
}

#[test]
fn rfc_1812_basic_match_example_keeps_the_one_matching_prefix() {
    let table = [
        route([10, 144, 1, 0], 24, 1),
        route([10, 144, 2, 0], 24, 2),
        route([10, 144, 3, 0], 24, 3),
    ];
    assert_eq!(lookup(&table), chosen(24, 2));
}

#[test]
fn rfc_1812_basic_match_example_discards_the_other_network() {
    let table = [
        route([128, 12, 0, 0], 16, 1),
        route([10, 0, 0, 0], 8, 2),
        route([10, 144, 0, 0], 16, 3),
        route([0, 0, 0, 0], 0, 4),
    ];
    assert_eq!(lookup(&table), chosen(16, 3));
    assert_eq!(lookup(&table[..1]), no_route());
}

#[test]
fn rfc_1812_longest_match_example_keeps_the_24_bit_prefix() {
    let table = [
        route([10, 144, 2, 0], 24, 1),
        route([10, 144, 0, 0], 16, 2),
        route([10, 0, 0, 0], 8, 3),
    ];
    assert_eq!(lookup(&table), chosen(24, 1));
    let reversed = [table[2], table[1], table[0]];
    assert_eq!(lookup(&reversed), chosen(24, 1));
}

#[test]
fn an_empty_table_leaves_the_destination_unreachable() {
    assert_eq!(lookup(&[]), no_route());
}

#[test]
fn a_default_route_matches_and_a_host_route_wins() {
    let table = [
        route([0, 0, 0, 0], 0, 7),
        route([10, 144, 2, 5], 32, 8),
        route([10, 144, 2, 4], 32, 9),
        route([10, 144, 2, 4], 31, 10),
    ];
    assert_eq!(lookup(&table[..1]), chosen(0, 7));
    assert_eq!(lookup(&table), chosen(32, 8));
    assert_eq!(lookup(&table[2..]), chosen(31, 10));
}

#[test]
fn bits_of_a_route_beyond_its_length_are_not_compared() {
    assert_eq!(lookup(&[route([10, 144, 2, 77], 24, 1)]), chosen(24, 1));
    assert_eq!(lookup(&[route([255, 255, 255, 255], 0, 2)]), chosen(0, 2));
    assert_eq!(lookup(&[route([10, 144, 3, 5], 24, 3)]), no_route());
    let table = [
        route([10, 144, 255, 255], 16, 4),
        route([10, 144, 2, 255], 24, 5),
        route([10, 145, 2, 5], 16, 6),
    ];
    assert_eq!(lookup(&table), chosen(24, 5));
}

#[test]
fn equal_lengths_are_settled_by_the_lowest_next_hop() {
    let table = [
        route([10, 144, 0, 0], 16, 5),
        route([10, 144, 0, 0], 16, 3),
        route([10, 144, 0, 0], 16, 4),
    ];
    assert_eq!(lookup(&table), chosen(16, 3));
}

#[test]
fn filters_n_routes_and_returns_one_choice_in_linear_time() {
    let report = common::analyze_with_input_bound_to_n(SOURCE);
    assert_eq!(
        report.stages,
        [
            "input: $n to $n",
            "ok_or_panic(): $n to $n",
            "filter(...): 0 to $n",
            "fold(...): 1 to 1"
        ]
    );
    assert_eq!(report.time_class, ComplexityClass::ON);
    assert_eq!(report.space_class, ComplexityClass::O1);
}

fn near(address: u32) -> impl Strategy<Value = Route> {
    (
        0u8..=32,
        proptest::option::weighted(0.5, 0u32..32),
        0u32..6,
        any::<bool>(),
    )
        .prop_map(move |(length, flipped, next_hop, keep_host_bits)| {
            let near = address ^ flipped.map_or(0, |bit| 1 << bit);
            Route {
                prefix: if keep_host_bits {
                    near
                } else {
                    truncated(near, length)
                },
                length,
                next_hop,
            }
        })
}

proptest! {
    #![proptest_config(common::seeded(96, 1812))]

    #[test]
    fn matches_the_trie_on_random_tables(
        routes in proptest::collection::vec(near(DESTINATION), 0..=30),
    ) {
        prop_assert_eq!(lookup(&routes), lookup_in_trie(&routes));
    }

    #[test]
    fn covers_agrees_with_the_trie_for_any_address(
        (address, route) in any::<u32>().prop_flat_map(|address| (Just(address), near(address))),
    ) {
        let found = deepest_route(&trie(&[route]), address);
        prop_assert_eq!(covers(route, address), !found.is_empty());
    }
}
