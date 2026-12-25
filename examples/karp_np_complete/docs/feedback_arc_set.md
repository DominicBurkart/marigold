# feedback_arc_set

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 8, Feedback arc set. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Feedback arc set](https://en.wikipedia.org/wiki/Feedback_arc_set).
- Question decided: can 5 arcs be removed from the directed graph in
  `programs/feedback_arc_set/arcs.csv` so that no directed cycle is left? When
  the graph has 5 or more arcs, this is the same as asking for at most 5.
- Output: one item, the ids of 5 such arcs, when the answer is yes; no item
  when it is no. Of all such sets the one with the lowest ids is returned.
- Limits: at most 8 vertices, numbered 0 to 7; no arc listed twice; and at
  least 5 arcs, since with fewer the program emits nothing.
- Canonical candidate count: C(m, k). Here m = 20 and k = 5, so 15,504.
- Analyzer, with the input bound to `m`: `C($m, 5)` items after
  `combinations(5)`, time class `O(C(n,5))`; the class always prints `n`,
  which here counts arcs.

## Program

```text
read_file("arcs.csv", csv, struct=Arc)
    .ok_or_panic()
    .combinations(5)
    .filter(breaks_every_cycle)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every set of 5 arcs is one item.
`breaks_every_cycle` judges one candidate. It clears the candidate's arcs from
the graph, then drops every vertex with no arc to a vertex still left, repeats
until none drops, and accepts the candidate if no vertex is left.
`lowest_ids` is a total order, so the witness does not depend on the build.

k is fixed at 5 in the program text, because `combinations` takes a literal
and the candidate type is `[Arc; 5]`.

## Instance

`arcs.csv` has one row per arc: `id`, `from`, `to` and `graph`. `graph` is the
whole graph, the same on every row, as a bit mask in which bit `8 * from + to`
is set for each arc. Ids are the row numbers from 0.

The instance has 8 vertices and 20 arcs, needs 5 removals and has 26 sets of
5 that work. It was made up for this example and is not taken from a
benchmark library: a one-off Python script, not kept in the repository, used
`random.Random(500)`, sampled 20 ordered pairs of distinct vertices, and drew
again until the graph had no set of 4 that works, between 2 and 40 sets of 5
that work, and none of those used arc 0.
`instance_has_distinct_arcs_and_every_row_holds_the_graph` checks the arcs
and the `graph` column.

## Tests

`tests/feedback_arc_set.rs`, built with the `io` feature.

- The oracle finds a cycle by depth-first search and branches on removing one
  of its arcs, to a depth of 5. It finds the lowest set by keeping each arc in
  id order if a solution still exists with it. It never enumerates subsets.
- `returns_the_lowest_set_that_cycle_branching_finds` compares the program
  with the oracle on the instance and asserts that the answer is yes.
- Fixed graphs run with `run_in` cover an acyclic graph, self-loops, 2-cycles
  with many equal answers, a graph where the lowest first id wins although
  another answer has lower later ids, and a graph that needs 6 removals.
- `matches_cycle_branching_on_random_graphs` runs the program on random graphs
  of 5 to 20 distinct arcs, self-loops included, over 8 vertices.
- `candidate_count_is_m_choose_k` binds the input size to `m` and asserts that
  the analyzer reports `C($m, 5)` after `combinations(5)`, that it evaluates
  to C(20, 5) for the instance, and that the time class is
  `OCombinatorial(5)`.

## Bench

`feedback_arc_set` in `karp_np_complete_bench` pushes 15,504 candidates per
run. Local Criterion median on 2026-12-25: 555 µs per run, 36 ns per
candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350, 1-minute load below 20).

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --features io --test feedback_arc_set
--no-fail-fast` and reverted. The test named is one fixed-input test that
failed.

- arcs added to the graph instead of cleared:
  `removes_every_self_loop`
- `8 * arc.to + arc.from`:
  `prefers_the_set_with_the_lowest_first_id`
- `8 * arc.from + arc.from`:
  `removes_every_self_loop`
- `fold(0u64, ...)` in place of the graph:
  `returns_nothing_when_six_arcs_are_needed`
- `removed[1..]`:
  `removes_every_self_loop`
- `0x7fu64` for the vertices:
  `removes_every_self_loop`
- `0xff` in place of `left` in the sink test:
  `removes_the_first_arcs_from_an_acyclic_graph`
- `left.count_ones() <= 1`:
  `removes_every_self_loop`
- `return true`:
  `returns_nothing_when_six_arcs_are_needed`
- `arc.id + 1` in `ids`:
  `removes_the_first_arcs_from_an_acyclic_graph`
- `filter` removed:
  `returns_nothing_when_six_arcs_are_needed`
- `permutations(5)`:
  `candidate_count_is_m_choose_k`
- `a.cmp(b)` in `lowest_ids`:
  `removes_the_first_arcs_from_an_acyclic_graph`
- `lowest_ids` skips the first id:
  `prefers_the_set_with_the_lowest_first_id`
- `keep_first_n(2, lowest_ids)`:
  `removes_the_first_arcs_from_an_acyclic_graph`
- `ok()` in place of `ok_or_panic()`:
  `candidate_count_is_m_choose_k`
- one digit changed in a `graph` value in the data:
  `instance_has_distinct_arcs_and_every_row_holds_the_graph`

## Missing abstractions

The extension numbers are those of
[#499](https://github.com/DominicBurkart/marigold/issues/499).

- A function sees only its candidate, so the whole graph is packed into one
  `u64` and repeated on every row, which caps the graph at 8 vertices. E4
  could build the graph once: fold the arcs into one row, and let `fold_each`
  hand that row to every candidate. E2, `orderings()`, with `fold_each` over
  the arcs, would instead count the arcs that point backwards, at the cost of
  enumerating vertex orderings.
- The loop in `breaks_every_cycle` is a graph algorithm inside a function.
  The E2 form above removes it. The proposed S11, `iterate`
  ([comment on #502](https://github.com/DominicBurkart/marigold/issues/502#issuecomment-8042729237)),
  would also replace the repetition, with the peeling round still a function.
- k is a literal, and the question is "exactly 5". E1, `subsets()`, with a
  size filter read through E4 would take k from the instance.
- The program reads every candidate after the first answer. E5, `take`, would
  stop there.
