# Algorithm examples

Each program in `programs/` is a standalone `.marigold` file. `build.rs` turns
it into Rust with the same parser the `m!` macro uses, so the same file is what
the run tests, the complexity analysis and the benches exercise. Programs end
in `.return` so tests can read their output; `marigold run` wraps a program in
a `main` that expects no output, so use `marigold analyze` or `marigold check`
on these files rather than `marigold run`.

The benches measure single-future (unbuffered) code. Under Cargo resolver 2,
`m!` emits it even with `tokio` or `async-std` on. `build.rs` does not forward
those features to `marigold-grammar`: that would change `m!` for other crates in
the same build, and the parallel `filter` they select does not compile
([#498](https://github.com/DominicBurkart/marigold/issues/498)).

Programs that use `read_file` need the `io` feature: without it their module,
tests and bench are compiled out, so add `--features io` to the commands below.

Every example has three checks:

- The program runs and returns the right answer, compared with an independent
  oracle: `src/<name>.rs` tests (`cargo test -p algorithms`). For a
  metaheuristic the oracle is a loop-based version of the same search.
- The analyzer estimate is pinned in `tests/complexity/<name>.rs`. Where it
  differs from the canonical class, the test is named for the gap and links it,
  so an analyzer fix shows up as a failing test.
- A benchmark in `benches/programs/<name>.rs`, run by
  `.github/workflows/bench.yaml` through the `algorithms_bench` target.

## Layout

A program named `<name>` owns these files in this crate:

| File                          | Content                                |
| ----------------------------- | -------------------------------------- |
| `programs/<name>.marigold`    | the program                            |
| `src/<name>.rs`               | `program!` and the run tests           |
| `tests/complexity/<name>.rs`  | the analyzer pins                      |
| `benches/programs/<name>.rs`  | the benchmark                          |
| `docs/<name>.md`              | references, complexity and notes       |
| `data/<name>/`                | instance files, if it has its own      |
| `tests/<name>*_inputs.rs`     | tests on other inputs, if it has any   |

It also owns one golden file outside the crate,
`marigold-grammar/tests/golden_analyze/algorithms__<name>.json`, because
the grammar's `analyze_default_golden` test reads every file in `programs/`.

There is no list of programs to keep in step. `build.rs` reads the
directories and writes the `mod` declarations into `OUT_DIR`:

- every `programs/<name>.marigold` becomes the public module
  `algorithms::<name>`, read from `src/<name>.rs`;
- every `tests/complexity/<name>.rs` becomes a module of the `complexity`
  test binary, whose shared helpers (`analyze_example`, `analyze_prefix`)
  are in `tests/complexity.rs`;
- every `benches/programs/<name>.rs` becomes a module of the
  `algorithms_bench` target, which calls its `bench` function. The modules
  run in alphabetical order.

The per-program notes are in [`docs/`](docs). Notes that cover several
programs get a file of their own there, such as
`docs/tsp_constructive_shared_notes.md`. Code shared by several programs,
such as the test fixture `src/tsp.rs`, is declared by hand in `src/lib.rs`.
The TSP programs share `data/tsp/cities.csv`.

A file in `tests/` whose name ends in `_inputs.rs` is its own test binary with
one test, because it changes the working directory to a temporary one to run
the program on files it writes.

`cargo fmt` follows `mod` declarations in the sources, so it does not reach
the discovered files. The pre-commit hook and the style workflow check them
with:

```sh
rustfmt --check --edition 2021 examples/algorithms/src/*.rs \
  examples/algorithms/benches/programs/*.rs \
  examples/algorithms/tests/complexity/*.rs
```

That command does not cover `tests/<name>_inputs.rs`, which `cargo fmt`
reaches.

## Changing a program

Edit that program's files. Elsewhere, the tests in `src/tsp.rs` run the three
metaheuristic TSP programs by name, and the grammar's `analyze_default_golden`
test names `gcd` and `tsp_brute_force`. If the analyzer output changes,
re-bless its golden file as in step 6 below and review the diff.

Keep the criterion ID in `benches/programs/<name>.rs` unless the change is
meant to drop the stored baseline: `.github/workflows/bench.yaml` compares
results by ID.

## Adding a program

1. Write `programs/<name>.marigold`, ending in `.return`.
2. Write `src/<name>.rs`. It starts with `program!("<name>" => Item);`,
   where `Item` is the type the program returns, and holds the run tests in
   a `tests` module.
3. Write `tests/complexity/<name>.rs`. It starts with `use super::*;` and
   holds the `#[test]` functions that pin the analyzer estimate.
4. Write `benches/programs/<name>.rs` with a
   `pub fn bench(c: &mut criterion::Criterion)`. Call `c.bench_function`
   for the ID `<name>`, or open `c.benchmark_group("<group>")` for the ID
   `<group>/<name>`. Several files may open a group of the same name; each
   sets its own `sample_size`.
5. Write `docs/<name>.md`, starting with the heading `# <name>`.
6. Create the golden file with
   `MARIGOLD_BLESS_ANALYZE_GOLDENS=1 cargo test -p marigold-grammar --test
   analyze_default_golden` and check that the only change under
   `marigold-grammar/tests/golden_analyze` is the new file.
7. Run `cargo test -p algorithms --all-features`,
   `cargo bench --bench algorithms_bench --features tokio,io -- --list` from
   this directory, the `rustfmt` command above and
   `npx --yes markdownlint-cli2 "examples/algorithms/**/*.md"` from the
   repository root.

A program without `src/<name>.rs` fails the build with the missing path.
After these steps `git status` shows six new files, plus any instance files
and `_inputs.rs` test, and no change to a tracked file.

## Writing a program

- `map`, `filter` and `fold` take function names, not closures. Functions are
  emitted as plain `fn`, so bodies may allocate and use iterators. Some older
  examples use fixed size arrays and `while` loops because they were written
  when functions were emitted as `const fn`. Array literals need an explicit
  element type when a method such as `.abs()` is called on their items.
- A `struct` is `Copy`, so it cannot hold a `Vec`. A fold state that needs
  lists is a boxed tuple of vectors of structs.
- A function parameter cannot be `&mut` or `mut`. Move a helper that needs
  one inside its caller.
- There are no comments at top level of a `.marigold` file. References live
  in the program's file in `docs/`.
- Put the iteration or search space in the stream, and read an instance as a
  stream input where the program can. The analyzer sees only the stream shape,
  so loops and inputs inside a function body are invisible to it.
- Keep this file and the files in `docs/` within 80 columns (markdownlint
  enforces it, tables included).
- The `program!` macro allows `clippy::clone_on_copy` because the default
  `filter` codegen calls `.clone()` on the item, which may be `Copy`.
