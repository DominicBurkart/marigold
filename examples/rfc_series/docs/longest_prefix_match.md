# longest_prefix_match

- Issue: [#503](https://github.com/DominicBurkart/marigold/issues/503)
- Status: workaround. The destination is a constant in the program.
  `fold_each`
  ([#499](https://github.com/DominicBurkart/marigold/issues/499) E4) would
  take each destination from a second file.
- Source: [RFC 1812](https://doi.org/10.17487/RFC1812), "Requirements for
  IP version 4 routers", section 5.2.4.3, pruning rules 1 (basic match) and
  2 (longest match). See also
  [Longest prefix match](https://en.wikipedia.org/wiki/Longest_prefix_match).
- Computes: for the destination address 10.144.2.5, which route of the
  table in `programs/longest_prefix_match/routes.csv` a router forwards by.
- Output: one item, a `Choice`: whether any route matched, and the prefix
  length and next hop of the chosen one.
- Canonical: the RFC describes a scan of the table, n routes in, one out,
  O(n) time and O(1) space. A trie answers in at most 32 steps after it is
  built; that is another algorithm, and the test's oracle.
- Analyzer, with the input bound to `n`: `$n` items in, 0 to `$n` after the
  filter, 1 after the fold, time class `O(n)`, space class `O(1)`. It
  matches.

## Program

```text
read_file("routes.csv", csv, struct=Route)
    .ok_or_panic()
    .filter(basic_match)
    .fold(unreachable, longest_match)
    .return
```

One item is one route: a prefix, its length in bits and a next hop. The RFC
states the lookup as pruning a set of candidates, and the two stages are its
first two rules. `basic_match` keeps a route when its first `length` bits
equal those of the destination (it calls `covers`, which compares a route
with any address); a route of length 0 matches every address.
`longest_match` keeps, of the routes that pass, one with the greatest
length.

The RFC lets a router choose freely among routes that are still tied. The
program takes the lowest next hop, so the result does not depend on the
order of the table. Rules 3 to 5 of the RFC (type of service, metric,
vendor policy) are not implemented; the routes have no such fields.

A table with no matching route gives a `Choice` whose `reachable` is false.

## Instance

`routes.csv` has the columns `prefix`, `length` and `next_hop`, as unsigned
integers, and 20,000 rows, written by `generated_routes` from a fixed seed.
One route in ten is a prefix of the destination, of length 0, 8, 12, 16, 20
or 22; two in ten are a prefix of the destination with one bit changed,
often longer than 22; the rest are random. Lengths must be 32 or less: a
longer one makes the subtraction in `covers` overflow, which panics in a
debug build.

The RFC compares only the first `length` bits of a route, so the other
bits of `prefix` may hold anything. One route in three, those whose next
hop leaves a remainder of 1 when divided by 3, has arbitrary bits after its
first `length` bits; the others have 0 there. The route the lookup chooses
is one of the first kind.

The destination is the address used in the examples of RFC 1812 section
5.2.4.3. It is the function `destination` of the program. The test holds
its own copy and asserts that the two are equal.

## Tests

`tests/longest_prefix_match.rs`.

- `instance_file_is_what_the_generator_writes` fails if the instance file
  is not what the generator in this file writes.
- The oracle builds a binary trie of the table and walks it along the bits
  of the destination, remembering the deepest node that holds a route.
- `choice_from_the_instance_is_the_deepest_route_in_the_trie` compares the
  program with the oracle on the instance.
- `instance_has_many_matches_ties_and_near_misses` checks what the instance
  covers, including that the chosen route has bits set beyond its length,
  and
  `destination_is_the_address_of_the_rfc_1812_section_5_2_4_3_examples`
  that the program's destination is the RFC's.
- Three tests pin the examples of RFC 1812 section 5.2.4.3:
  `rfc_1812_basic_match_example_keeps_the_one_matching_prefix`,
  `rfc_1812_basic_match_example_discards_the_other_network` and
  `rfc_1812_longest_match_example_keeps_the_24_bit_prefix`. The address and
  the prefixes are the RFC's; the next hops are ours.
- `an_empty_table_leaves_the_destination_unreachable`,
  `a_default_route_matches_and_a_host_route_wins` and
  `equal_lengths_are_settled_by_the_lowest_next_hop` cover the boundaries.
- `bits_of_a_route_beyond_its_length_are_not_compared` looks up routes
  such as 10.144.2.77/24 and 255.255.255.255/0, which match the
  destination although their remaining bits differ from it.
- `matches_the_trie_on_random_tables` runs the program on random tables of
  0 to 30 routes near the destination with `run_in`. Half of the routes
  have arbitrary bits after their first `length` bits.
  `covers_agrees_with_the_trie_for_any_address` checks the program's
  matching function for other addresses.
- `filters_n_routes_and_returns_one_choice_in_linear_time` asserts the
  analyzer's counts and classes.

## Bench

`longest_prefix_match` in `rfc_series_bench` pushes 20,000 routes per run. Local
Criterion median on 2026-12-25: 2.81 ms per run, 141 ns per route (`cargo
bench -p rfc_series --bench rfc_series_bench --features tokio,io`, AMD
Ryzen AI 7 350). The machine was running other jobs at a load average of
10 to 12, so read this as an upper bound.

## Mutants

Each was applied to the program, run with the command below and restored
by writing the file again. Every run rebuilt the crate. All were killed.
After each mutant are the tests that failed.

```sh
cargo test -p rfc_series --all-features --no-fail-fast \
    --test longest_prefix_match
```

- one bit too many compared: `a_default_route_matches_and_a_host_route_wins`,
  `bits_of_a_route_beyond_its_length_are_not_compared`,
  `choice_from_the_instance_is_the_deepest_route_in_the_trie`,
  `covers_agrees_with_the_trie_for_any_address`,
  `matches_the_trie_on_random_tables`
- default route compares every bit:
  `a_default_route_matches_and_a_host_route_wins`,
  `bits_of_a_route_beyond_its_length_are_not_compared`,
  `covers_agrees_with_the_trie_for_any_address`
- shortest match: `a_default_route_matches_and_a_host_route_wins`,
  `bits_of_a_route_beyond_its_length_are_not_compared`,
  `choice_from_the_instance_is_the_deepest_route_in_the_trie`,
  `equal_lengths_are_settled_by_the_lowest_next_hop`,
  `matches_the_trie_on_random_tables`,
  `rfc_1812_basic_match_example_discards_the_other_network`,
  `rfc_1812_longest_match_example_keeps_the_24_bit_prefix`
- ties to the highest next hop:
  `choice_from_the_instance_is_the_deepest_route_in_the_trie`,
  `equal_lengths_are_settled_by_the_lowest_next_hop`,
  `matches_the_trie_on_random_tables`
- first route not taken: `a_default_route_matches_and_a_host_route_wins`,
  `bits_of_a_route_beyond_its_length_are_not_compared`
- basic match removed: `a_default_route_matches_and_a_host_route_wins`,
  `bits_of_a_route_beyond_its_length_are_not_compared`,
  `choice_from_the_instance_is_the_deepest_route_in_the_trie`,
  `filters_n_routes_and_returns_one_choice_in_linear_time`,
  `matches_the_trie_on_random_tables`,
  `rfc_1812_basic_match_example_discards_the_other_network`,
  `rfc_1812_basic_match_example_keeps_the_one_matching_prefix`
- another destination: `a_default_route_matches_and_a_host_route_wins`,
  `choice_from_the_instance_is_the_deepest_route_in_the_trie`,
  `destination_is_the_address_of_the_rfc_1812_section_5_2_4_3_examples`,
  `matches_the_trie_on_random_tables`
- host bits of a route compared:
  `bits_of_a_route_beyond_its_length_are_not_compared`,
  `choice_from_the_instance_is_the_deepest_route_in_the_trie`,
  `covers_agrees_with_the_trie_for_any_address`,
  `matches_the_trie_on_random_tables`

## Missing abstractions

- A router looks up a stream of destinations against one table. No stage
  lets a function see a destination together with the rows of the table,
  so the destination is a constant. `fold_each`
  ([#499](https://github.com/DominicBurkart/marigold/issues/499), E4) would
  fold each destination of a second file over the routes, at n times m
  steps.
- The pruning the RFC describes is `filter` then `keep_first_n(1, ..)`,
  with no state type and no `reachable` field. That form does not
  compile: `keep_first_n` requires its input stream to be `Sync`, and the
  stream of a file is not. It failed after `filter` and `map` with all
  features on, and after a `map` alone with `io`, with `io,tokio` and with
  `io,async-std`. `clique` in `examples/karp_np_complete` does not hit
  this error, because `combinations` stands between its file and its
  `keep_first_n`.
  [#504](https://github.com/DominicBurkart/marigold/issues/504) tracks it.
- The build helper can type the pruning form: a stream that is `read_file`
  followed by `ok_or_panic`, and then only by `filter` and `keep_first_n`,
  has the item type of the file's `struct`. The `Sync` error above is the
  only obstacle left.
