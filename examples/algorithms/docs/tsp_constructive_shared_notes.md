# Constructive and local-search TSP programs: shared notes

Spine. Each program is a fold over a constant `range` whose step is one
algorithmic step (a city for nearest neighbour, a vertex for Prim, an
improvement pass for the local search), followed by one or more maps. The
state travels through the fold in one fixed array and the loops over cities
are `while` loops inside the step functions. None of these programs uses
`keep_first_n`. The stream therefore carries only the iteration structure.
The step counts are constants, so the analyzer reports O(1) by construction
and cannot see the loops in the step functions.

Analyzer pins. `tests/complexity.rs` pins, for each program: time class O(1),
the exact time (O(2), O(5), O(2)), the space class, the exact space (the same
values), cardinality 1, and that the input is not collected. Each
`<name>_canonical_class_is_not_representable` test reads the program file,
pins the cardinality of the range (9, 9 and 30) with `analyze_prefix(name,
None)` and of the fold (1) with `Some("fold")`, and asserts that the class
differs from the canonical O(n^2), O(n^3) and O(n^2) polynomial classes (the
final `assert_ne!` cannot fail while the sibling test pins O(1)).

Seeds and constants. Only the local search uses a random number generator. The
generator, seed and every constant are in the program text, and the results do
not depend on the runtime feature (`tokio`, `async-std` or none).
`program_embeds_*` in each module asserts the seed, the stage text and the
tie-break lines that the Python references rely on. The coordinates are
`[i32; 10]` arrays, and `programs_embed_the_shared_cities` in `src/tsp.rs`
parses them from all three program files and compares them with
`tsp::CITIES`.

Benches. `benches/algorithms_bench.rs` runs the three programs in the group
`tsp_constructive`, as `tsp_constructive/tsp_nearest_neighbour`,
`tsp_constructive/tsp_christofides` and `tsp_constructive/tsp_lkh`.

Mutation checks, run on the program files with `cargo test -p algorithms
--no-fail-fast` (default features), one edit at a time. Killed means at least
one test failed.

- Nearest neighbour, all killed by the pinned tour test
  (`matches_independent_python_reference`): tie-break `<` changed to `<=`,
  farthest city instead of nearest, `range(0, 9)` changed to `range(0, 8)` and
  to `range(0, 10)`, the initial visited mask 1 changed to 0, the closing edge
  dropped from the reported length, and city 1's x changed from 4 to 5. The
  tie-break and farthest-city mutants are also killed by the Rust reference and
  by the tie test, the coordinate mutant by `programs_embed_the_shared_cities`,
  and the range mutants by the complexity prefix test.
- Christofides, all killed: greedy first-pair matching (by the pinned values
  and the all-matchings test), maximum-weight matching, the odd test inverted,
  the matching weight accumulation removed, the shortcut keeping repeats
  (invalid tour), Prim picking the farthest edge, `range(0, 9)` changed to
  `range(0, 8)`, the `add_matching`, `euler_circuit` or `shortcut` stage
  removed, the reported MST weight forced to 0, and city 9's y changed. The
  Prim tie-break `<` changed to `<=` is killed by the pinned values and the
  test `program_embeds_the_prim_step_count_and_tie_breaks`. The Euler circuit
  taking the last neighbour instead of the lowest is killed only by the pinned
  Python tour: the tour stays valid and within 3/2, so the pin is what catches
  it.
- Local search at seed 982, killed by the pinned Python tour and by the Rust
  best-improvement reference (`matches_independent_python_reference` and
  `matches_reference_best_improvement_search_and_converges_before_the_round_cap`):
  Or-opt removed, 2-opt removed, Or-opt reversal removed, Or-opt gap range one
  short, 2-opt range `j` one short, Or-opt segments limited to 2 cities,
  seed 982 changed to 983, `range(0, 30)` changed to `range(0, 4)`, the 2-opt
  acceptance `<` changed to `<=`, city 1's y changed from 7 to 6 (also by
  `programs_embed_the_shared_cities`), and four edits to the start shuffle:
  the whole swap (three lines) removed, so the search starts from the identity
  tour and ends at `0 1 6 4 8 3 5 9 7 2`, which is the pinned tour in the
  opposite orientation, so this kill depends on the tests comparing the ordered
  sequence, not the cycle (see the orientation caveat above); the line
  `t[j] = tmp;` replaced by `t[j] = t[j];`; the line `let tmp = t[i];`
  replaced by `let tmp = t[j];`; and the line `t[i] = t[j];` replaced by
  `t[i] = t[i];`. The last three produce a non-permutation start, so they are
  also killed by `returns_every_city_exactly_once`.
- The `<=` mutant works through a plateau that is structural: at a local
  optimum the whole-tour reversal of positions 1 to 9 has exactly the same
  length, so with `<=` it is accepted every round and the tour flips
  orientation each round. Whether the output changes depends on the parity of
  the rounds left after the fifth improving step; at seed 982 there are 25
  (odd) and the output changes. At seed 224, with an even number left, the
  mutant survived. This parity effect is observed, not structural.
- Local search, not killed behaviourally (only text and analyzer checks fail),
  observed rather than structural: `range(0, 30)` changed to `range(0, 5)`
  produces the same tour because five rounds reach the fixed point; it is
  caught by the complexity prefix test (cardinality 30) and by the stage text
  in `program_embeds_the_seed_round_cap_and_move_neighbourhood`. Limiting
  Or-opt segments to 1 city (`while len <= 3` changed to `<= 1`) also gives the
  same tour at seed 982, and only the text guard fails. A Python
  re-implementation agrees on both. The swap lines also have a text guard in
  `program_embeds_the_seed_round_cap_and_move_neighbourhood`; it compares the
  program text with a literal in the test, not with the Rust copy of the
  shuffle. It fails on all four swap mutants too, so it is one of the killers;
  the behavioural tests kill them independently.
- Compile error, not a test kill: removing the `with_length` map leaves the
  output type mismatched (`E0308`).
- The complexity tests do not see mutations inside step functions, which the
  analyzer does not inspect. They do catch range edits.
