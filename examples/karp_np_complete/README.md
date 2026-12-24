# Karp's 21 NP-complete problems

Each program in `programs/` is one of [Karp's 21 NP-complete
problems][karp-21], from [Karp's 1972 paper][karp-paper], written as a
standalone `.marigold` file. The purpose is
the one stated in [#406][i406] and [#498][i498]: show what Marigold can
express, check the analyzer against canonical complexity, and give CI benches
that react to regressions in Marigold internals.

## The 21 problems

A problem is implemented when `programs/<program>.marigold` exists. The names
below are fixed, so adding a program does not edit this file. The pilot
([#498][i498]) implemented `clique` and `subset_sum`; list `programs/` for the
current set.

| No. | Karp's name                    | Program                        |
| --: | ------------------------------ | ------------------------------ |
|   1 | Satisfiability                 | `satisfiability`               |
|   2 | 0-1 integer programming        | `zero_one_integer_programming` |
|   3 | Clique                         | `clique`                       |
|   4 | Set packing                    | `set_packing`                  |
|   5 | Node cover                     | `vertex_cover`                 |
|   6 | Set covering                   | `set_cover`                    |
|   7 | Feedback node set              | `feedback_node_set`            |
|   8 | Feedback arc set               | `feedback_arc_set`             |
|   9 | Directed Hamilton circuit      | `directed_hamiltonian_cycle`   |
|  10 | Undirected Hamilton circuit    | `undirected_hamiltonian_cycle` |
|  11 | Satisfiability, 3 literals     | `three_sat`                    |
|  12 | Chromatic number               | `chromatic_number`             |
|  13 | Clique cover                   | `clique_cover`                 |
|  14 | Exact cover                    | `exact_cover`                  |
|  15 | Hitting set                    | `hitting_set`                  |
|  16 | Steiner tree                   | `steiner_tree`                 |
|  17 | 3-dimensional matching         | `three_dimensional_matching`   |
|  18 | Knapsack                       | `subset_sum`                   |
|  19 | Job sequencing                 | `job_sequencing`               |
|  20 | Partition                      | `partition`                    |
|  21 | Max cut                        | `max_cut`                      |

Karp's knapsack asks for a 0/1 vector `x` with `sum(a_j * x_j) = b`, which is
subset sum. The program is named for that, so it is not confused with the 0/1
knapsack optimisation in `examples/algorithms`.

## Layout

Adding a program adds these files and edits no existing file:

| File                       | Holds                                    |
| -------------------------- | ---------------------------------------- |
| `programs/<name>.marigold` | the program                              |
| `programs/<name>/`         | data the program reads with `read_file`  |
| `tests/<name>.rs`          | oracle, run tests and complexity tests   |
| `docs/<name>.md`           | documentation of the program             |

`build.rs` finds every `programs/*.marigold` and generates the rest:

- A module `karp_np_complete::<name>`. Every `struct`, `enum` and `fn` of the
  program is a public item of it, so a test calls the program's own functions
  and reads the fields of its structs.
- `run()`, which runs the stream and collects its items. The item type is the
  return type of the last `map`, `fold` or `filter_map` function in the
  stream; only `filter` and `keep_first_n` may follow that stage. A program
  has exactly one stream that ends in `.return`.
- `SOURCE`, the program text, for the analyzer.
- A Criterion benchmark named `<name>` in `karp_np_complete_bench`, with the
  default sample size.

A program that uses `read_file` is built only with the `io` feature, so its
test file starts with `#![cfg(feature = "io")]`. Its paths are relative to
`programs/<name>/`. `run_in(dir)` runs the same compiled stream on the files
in another directory, which is how a test runs the program on random
instances. `INSTANCE_DIR` is the path of `programs/<name>/`.

`tests/layout.rs` fails if a program is not in the table above or lacks its
test or documentation file.

The bench does not exercise the codegen of the runtime feature it is built
with: `build.rs` always emits the default (single-future) codegen, as in
`examples/algorithms`, so `--features tokio` changes the runtime the stream
runs on but not the generated code.

## Writing a program

1. The program implements the decision form Karp states. It returns a witness
   when the answer is yes and nothing when it is no. `docs/<name>.md` states
   the question it decides.
2. The search space is a stream: `range`, `read_file`, `combinations`,
   `permutations` or `permutations_with_replacement`. A function judges or
   scores one candidate. `filter`, `map`, `fold` and `keep_first_n` do the
   search. No function loops over the search space.
3. Where the language cannot express that, write the closest stream-native
   form, name the missing abstraction in `docs/<name>.md` and link an issue.
   Do not move the algorithm into a step function.
4. Candidates and state are Marigold `struct`s with named fields, not arrays
   addressed by literal offsets.
5. The instance has one definition that the program and its oracle share:
   either a file in `programs/<name>/` that both read, or a function of the
   program that the test calls. No test parses the program text or asserts
   that a line of source is present.
6. The complexity test asserts the canonical candidate count where the
   analyzer can express it. `marigold_analyze_with_sizes` gives symbolic
   counts such as `C($n, 4)` for a `read_file` input. Where the analyzer
   cannot express the class, the test pins what it reports, is named for the
   gap and carries the issue number. Do not write `assert_ne!` against a
   canonical class.
7. One run pushes at least 10,000 items through the stream and takes less
   than 100 ms, because the generated benchmark uses the default sample size.
   `docs/<name>.md` records the item count and the time per item, from the
   local Criterion median, with the date and the command.
8. The oracle is Rust, lives in `tests/<name>.rs` and uses a different method
   from the program, such as backtracking or a table. If the instance is a
   file, proptest runs the program on random instances with `run_in`. If it
   is a constant, proptest checks the program's functions against the oracle
   on random instances. No pinned value comes from a reference that is not in
   the repository.
9. The program is named for what it implements, using the name in the table.
10. Mutate the program, see a test fail, restore it, and list the mutants and
    the tests that killed them in `docs/<name>.md`.

Language notes:

- `map`, `filter` and `fold` take function names, not closures. A `filter`
  function takes the item by value. Functions are emitted as plain `fn`, so
  bodies may allocate and use iterators.
- `keep_first_n(n, compare)` keeps the `n` largest items by `compare`. Make
  `compare` a total order: the order of equal items depends on the build
  ([#452][i452]).
- There are no comments at top level of a `.marigold` file. References go in
  `docs/<name>.md`.
- Programs end in `.return` so tests can read their output. `marigold run`
  expects no output, so use `marigold analyze` or `marigold check` on these
  files.
- Keep Markdown within 80 columns, tables included.

## Running

```sh
cargo test -p karp_np_complete --all-features
cargo bench --bench karp_np_complete_bench --features tokio,io
```

Without `io`, the programs that read files are not built or tested.
`.github/workflows/bench.yaml` runs the bench with `--features tokio,io`.

## Reference

Karp, R. M. (1972). Reducibility among combinatorial problems. In R. E.
Miller & J. W. Thatcher (Eds.), *Complexity of computer computations*
(pp. 85-103). Plenum Press. <https://doi.org/10.1007/978-1-4684-2001-2_9>

[karp-21]: https://en.wikipedia.org/wiki/Karp%27s_21_NP-complete_problems
[karp-paper]: https://doi.org/10.1007/978-1-4684-2001-2_9
[i406]: https://github.com/DominicBurkart/marigold/issues/406
[i452]: https://github.com/DominicBurkart/marigold/issues/452
[i498]: https://github.com/DominicBurkart/marigold/issues/498
