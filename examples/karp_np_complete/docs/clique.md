# clique

- Issue: [#498](https://github.com/DominicBurkart/marigold/issues/498)
- Karp's problem 3, Clique. Reference: Richard M. Karp, "Reducibility among
  combinatorial problems", in Complexity of Computer Computations, 1972, and
  [Clique problem](https://en.wikipedia.org/wiki/Clique_problem).
- Question decided: does the graph in `programs/clique/vertices.csv` contain
  4 vertices that are pairwise adjacent?
- Output: one item, the ids of such a clique, when the answer is yes; no item
  when it is no. Of all cliques the one with the lowest ids is returned.
- Canonical candidate count: C(n, k). Here n = 32 and k = 4, so 35,960.
- Analyzer, with the input bound to `n`: `C($n, 4)` items after
  `combinations(4)`, time class `O(C(n,4))`.

## Program

```text
read_file("vertices.csv", csv, struct=Vertex)
    .ok_or_panic()
    .combinations(4)
    .filter(is_clique)
    .map(ids)
    .keep_first_n(1, lowest_ids)
    .return
```

The search space is the stream: every 4-subset of the vertices is one item.
`is_clique` judges one candidate by testing its six pairs. `keep_first_n`
keeps one witness; `lowest_ids` is a total order, so the witness does not
depend on the build.

k is fixed at 4 in the program text, because `combinations` takes a literal
and the candidate type is `[Vertex; 4]`.

## Instance

`vertices.csv` has one row per vertex: `id`, and `neighbours`, a bit mask in
which bit `j` is set when the vertex is adjacent to vertex `j`. A candidate
therefore carries its own adjacency, and `is_clique` needs no data from
outside the stream. Ids are the row numbers from 0, and a mask holds at most
64 vertices.

The instance is a fixed graph with 32 vertices and 219 edges. It was made up
for this example and is not taken from a benchmark library: a one-off Python
script, not kept in the repository, called `random.seed(498)` and then added
each pair `i < j`, in order, as an edge when `random.random() < 0.42`. The
program and the oracle both read the file.
`instance_is_a_simple_undirected_graph` checks that it is symmetric and has
no loops.

## Tests

`tests/clique.rs`, built with the `io` feature.

- The oracle is a depth-first search that grows a clique one vertex at a time
  and stops at the first one of size 4. It never builds a 4-subset that
  contains a non-adjacent pair.
- `returns_the_first_clique_that_backtracking_finds` compares the program with
  the oracle on the instance and asserts that the answer is yes.
- `matches_backtracking_on_random_graphs` writes random graphs of 0 to 9
  vertices to a temporary directory and runs the program on each with
  `run_in`. These include graphs with no clique and with fewer than 4
  vertices.
- `candidate_count_is_n_choose_k` binds the input size to `n` and asserts
  that the analyzer reports `C($n, 4)` after `combinations(4)`, that it
  evaluates to C(32, 4) for the instance, and that the time class is
  `OCombinatorial(4)`.

## Bench

`clique` in `karp_np_complete_bench` pushes 35,960 candidates per run.
Local Criterion median on 2026-12-24: 674 µs per run, 19 ns per candidate
(`cargo bench --bench karp_np_complete_bench --features tokio,io`, AMD Ryzen
AI 7 350).

## Mutants

Each was applied to the program or the instance, run with
`cargo test -p karp_np_complete --features io --tests --no-fail-fast` and
reverted.

Killed by the instance test and the random-graph test:

- `& 1 == 0` in `adjacent`
- `candidate[i + 2..]` in `is_clique`
- either `all` in `is_clique` changed to `any`
- `>> a.id` in `adjacent`
- `vertex.id + 1` in `ids`
- `a.cmp(b)` in `lowest_ids`

Killed by those two and by `candidate_count_is_n_choose_k`:

- `filter(is_clique)` removed
- `keep_first_n(2, lowest_ids)`

Killed only by `candidate_count_is_n_choose_k`, because the witness is
unchanged:

- `permutations(4)` in place of `combinations(4)`
- `ok()` in place of `ok_or_panic()`

Killed by `instance_is_a_simple_undirected_graph`:

- a loop added to vertex 1 in `vertices.csv`
- an edge from vertex 2 to vertex 0 added in one direction only

## Missing abstractions

The extensions named E1 and E4 are proposals in [#499][i499], not part of the
language.

- `combinations` takes a literal size, so k is fixed. With E1 `subsets`, E4
  `fold_each` to count the edges inside each candidate and E4 `all_of` to read
  k from a one-row relation, k could be part of the instance, at 2^n * m for m
  edges.
- A function used in a stream sees one candidate and nothing else, so each
  vertex carries its adjacency as a bit mask. With E4 `fold_each`, the edges
  could be a second stream instead.
- `read_file` takes a literal path, so a program cannot be pointed at another
  instance. `build.rs` resolves the path against a directory argument to make
  `run_in` possible. No proposal in #499 or [#502][i502] covers this; it is
  recorded in a [comment on #499][gap].
- The program reads its input only with the `io` feature, and `read_file`
  needs a tokio runtime, so the crate enters one when it runs on async-std. No
  proposal in #499 or #502 covers this either; the same comment records it.

[i499]: https://github.com/DominicBurkart/marigold/issues/499
[i502]: https://github.com/DominicBurkart/marigold/issues/502
[gap]: https://github.com/DominicBurkart/marigold/issues/499#issuecomment-8043942812
