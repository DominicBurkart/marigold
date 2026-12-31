# directed_hamiltonian_cycle

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 9, Directed Hamilton circuit. Reference: Richard M. Karp,
  "Reducibility among combinatorial problems", in Complexity of Computer
  Computations, 1972, and
  [Hamiltonian path problem][wiki].
- Question decided: does the directed graph in
  `programs/directed_hamiltonian_cycle/vertices.csv`, which has 8
  vertices, contain a cycle that visits every vertex exactly once?
- Output: one item, the vertex ids in the order the cycle visits them, when
  the answer is yes; no item when it is no. Of all such orders the
  lexicographically lowest is returned, so it starts at vertex 0.
- Canonical candidate count: n!. Here n = 8, so 40,320.
- Analyzer, with the input bound to `n`: `P($n, 8)` items after
  `permutations(8)`, time class `O(n!/(n-8)!)`. That is the falling factorial
  n (n - 1) ... (n - 7), which equals n! only at n = 8.

## Program

```text
read_file("vertices.csv", csv, struct=Vertex)
    .ok_or_panic()
    .permutations(8)
    .filter(is_hamiltonian_cycle)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every ordering of the 8 vertices is one item.
`is_hamiltonian_cycle` judges one candidate by testing for an arc from each
vertex to the next, including from the last to the first. `keep_first_n` keeps
one witness. `lowest_ids` is a total order, so the witness does not depend on
the build. Each cycle appears 8 times, once for each starting vertex.

The program decides the question only for a file with exactly 8 rows.
`permutations` takes a literal, so with more rows it would accept a cycle
that visits only 8 of them, and with fewer it returns nothing.

## Instance

`vertices.csv` has one row per vertex: `id`, and `successors`, a bit mask in
which bit `j` is set when there is an arc from the vertex to vertex `j`.
A candidate therefore carries its own links, and the check needs no data
from outside the stream. Ids are the row numbers from 0.

The instance has 8 vertices and 23 arcs. It was made up for this example and
is not taken from a benchmark library. A one-off Python script, not kept in
the repository, called `random.seed(528)` and added each ordered pair `u !=
v`, in order, when `random.random() < 0.3`. The seed is the first from 498 up
that gives a yes instance in which a lower ordering is a path that does not
close and the witness does not start 0, 1, 2. The program and the oracle both
read the file. `instance_has_eight_vertices_and_is_directed` checks that it
has 8 rows, no loops and at least one arc without its reverse.

## Tests

`tests/directed_hamiltonian_cycle.rs`, built with the `io` feature.

- The oracle is a depth-first search that extends a path one vertex at a time
  and checks that a full path closes. It never builds an ordering that has a
  missing link between neighbours.
- `returns_the_first_cycle_that_backtracking_finds` compares the program with
  the oracle on the instance and asserts that the answer is yes.
- `a_path_that_does_not_close_is_not_a_cycle` and
  `two_disjoint_cycles_are_not_one_cycle` run fixed no instances.
- `arcs_cannot_be_followed_backwards` runs a graph whose underlying
  undirected graph is one 8-cycle but which has no directed cycle.
- `follows_arcs_in_their_direction` runs the cycle 0, 7, 6, ..., 1.
- `matches_backtracking_on_random_graphs` runs the program with `run_in` on
  32 random graphs of 8 vertices.
- `candidate_count_is_the_falling_factorial_of_n` binds the input size to `n`
  and asserts that the analyzer reports `P($n, 8)` after `permutations(8)`,
  that it evaluates to 8! for the instance, and that the time class is
  `OPermutational(8)`.
- `time_class_is_unknown_when_the_input_size_is_not_named` pins what the
  analyzer reports when no size is bound: time class `Unknown`, exact time
  `O(? + 4n!/(n-8)!)`, space `O(?)`, cardinality `?`. A program cannot name
  the size in its own text, which is E10 in
  [#499](https://github.com/DominicBurkart/marigold/issues/499).

## Bench

`directed_hamiltonian_cycle` in `karp_np_complete_bench` pushes 40,320
candidates per run. Local Criterion median on 2026-12-25: 1.29 ms per run, 32
ns per candidate (`cargo bench --bench karp_np_complete_bench --features
tokio,io`, AMD Ryzen AI 7 350). The 1-minute load average was below 10 during
the run.

## Mutants

Each was applied to the program or the instance, run with `cargo test -p
karp_np_complete --features io --test directed_hamiltonian_cycle
--no-fail-fast` and reverted.

Killed by the tests on the instance, the fixed graphs and the random graphs:

- `& 1 == 0` in `has_arc`
- `>> from.id` in `has_arc`
- `(to.successors >> from.id)` in `has_arc`, which reverses every arc
- `skip(1)` without `cycle()` in `is_hamiltonian_cycle`
- `skip(2)` in place of `skip(1)`
- `all` changed to `any`
- `vertex.id ^ 1` in `ids`
- `a.cmp(b)` in `lowest_ids`

Also killed by the two analyzer tests:

- `combinations(8)` in place of `permutations(8)`
- `filter(is_hamiltonian_cycle)` removed

Killed by `candidate_count_is_the_falling_factorial_of_n`, and by tests that
compare the output:

- `keep_first_n(2, lowest_ids)`

Killed only by `candidate_count_is_the_falling_factorial_of_n`, because the
witness is unchanged:

- `ok()` in place of `ok_or_panic()`

Killed by `returns_the_first_cycle_that_backtracking_finds`:

- the arc from vertex 0 removed in `vertices.csv`

Killed by `instance_has_eight_vertices_and_is_directed`:

- a loop added to vertex 2

## Missing abstractions

- There is no stage for the orderings of a whole stream, E2 `orderings()`
  in [#499](https://github.com/DominicBurkart/marigold/issues/499). The
  analyzer has an `O(n!)` class, but no stage produces it: `permutations`
  takes a literal, so the count is a falling factorial. With E2 the program
  would not fix the vertex count at 8, the count would be n!, and orderings
  of `range(1, n)` would skip the repeated rotations.
- The check cannot read the arcs from a second stream, so each vertex
  carries its links packed into a `u64`, and the check loops over the
  candidate inside a function. E4 (`fold_each`) in #499 removes both.
- The whole stream is read after a witness is found. E5 (`take`) in #499
  would stop at the first one.
- `read_file` takes a literal path. `build.rs` resolves it against a
  directory argument to make `run_in` possible. No numbered extension covers
  this; #499 records it in its comments.

[wiki]: https://en.wikipedia.org/wiki/Hamiltonian_path_problem
