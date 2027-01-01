# Marigold

[![crates.io](https://img.shields.io/crates/v/marigold.svg)](https://crates.io/crates/marigold)
[![docs.rs](https://img.shields.io/docsrs/marigold.svg)](https://docs.rs/marigold)
[![website](https://img.shields.io/badge/-website-blue)](https://dominic.computer/marigold)
[![lines of code](https://raw.githubusercontent.com/DominicBurkart/marigold/main/development_metadata/badges/lines_of_code.svg)](https://github.com/DominicBurkart/marigold)
[![contributors](https://raw.githubusercontent.com/DominicBurkart/marigold/main/development_metadata/badges/contributors.svg)](https://github.com/DominicBurkart/marigold/graphs/contributors)
[![bench](https://github.com/DominicBurkart/marigold/workflows/bench/badge.svg)](https://github.com/DominicBurkart/marigold/actions/workflows/bench.yaml)
[![codecov](https://codecov.io/gh/DominicBurkart/nanna-coder/graph/badge.svg?token=47S7xzd3Ny)](https://codecov.io/gh/DominicBurkart/nanna-coder)
[![tests](https://github.com/DominicBurkart/marigold/workflows/tests/badge.svg)](https://github.com/DominicBurkart/marigold/actions/workflows/tests.yaml)
[![style](https://github.com/DominicBurkart/marigold/workflows/style/badge.svg)](https://github.com/DominicBurkart/marigold/actions/workflows/style.yaml)
[![wasm](https://github.com/DominicBurkart/marigold/workflows/wasm/badge.svg)](https://github.com/DominicBurkart/marigold/actions/workflows/wasm.yaml)
[![last commit](https://img.shields.io/github/last-commit/dominicburkart/marigold)](https://github.com/DominicBurkart/marigold)

Marigold is an imperative, domain-specific language for data pipelining and
analysis using async streams. It can be used as a standalone language or within
Rust programs.

```rust
use marigold::m;

let odd_digits = m!(
  fn is_odd(i: i32) -> bool {
    i.wrapping_rem(2) == 1
  }

  range(0, 10)
    .filter(is_odd)
    .return
).await.collect::<Vec<_>>().await;

println!("{:?}", odd_digits); // [1, 3, 5, 7, 9]
```

## Quickstart

### Install

```sh
curl --proto '=https' --tlsv1.2 -sSf https://raw.githubusercontent.com/DominicBurkart/marigold/main/install.sh | sh
```

Or via cargo:

```sh
cargo install marigold -F cli
```

Or from source:

```sh
git clone https://github.com/DominicBurkart/marigold.git
cd marigold
cargo install --path marigold -F cli
```

### Hello World

Create `hello_world.marigold`:

```marigold
range(0, 5).write_file("/dev/stdout", csv)
```

Run it:

```sh
marigold run hello_world.marigold
```

Output:

```text
0
1
2
3
4
```

### Returning results

A program that ends in `.return` hands its items to the command line:
`marigold run` prints each one on its own line as JSON (JSON Lines), then exits.

```marigold
fn double(x: i32) -> i32 { x * 2 }

range(0, 4).map(double).return
```

```sh
marigold run double.marigold
```

Output:

```text
0
2
4
6
```

Numbers print as plain numbers, strings as quoted JSON strings, arrays as JSON
arrays (`[1,2]`) and structs as JSON objects (`{"x":0,"y":1}`). Use `write_file`
with `csv` when a program should produce CSV rows. A program may mix `.return` and
`write_file` streams: the returned items are printed and the files are written.
When a program has several `.return` streams, their items are interleaved as
they arrive, so the order across streams is unspecified.

`marigold run` builds the program against the published `marigold` crate that
matches the installed CLI version. To build against a local checkout instead,
set `MARIGOLD_WORKSPACE_PATH` to the checkout's `marigold` crate directory.

### Compile errors

`marigold run` and `marigold build` write the Rust that `marigold emit` prints
to `~/.marigold/<program>/src/gen.rs`, compile it with cargo, and report what
the compiler says in terms of your program: the Marigold line and column, the
construct it is in, and the next command to get more detail. `build` compiles
without running the program. Given this `prog.marigold`:

```text
fn double(x: i32) -> i32 { x * 2 }

range(0, 4).map(twice).return
```

```sh
marigold build --unoptimized prog.marigold
```

```text
error[E0425]: function `twice` is not defined
 --> prog.marigold:3:17 [d1]
  |
3 | range(0, 4).map(twice).return
  |                 ^^^^^ not found in this scope
  = in `.map(twice)` of the returned stream at 3:1
  = help: define `fn twice(...)` in this program, or fix the name used in
          `.map(...)`
  = more: marigold build --unoptimized prog.marigold --only d1 --detail context

1 error shown
```

(cargo's own progress lines come first. Cargo's closing `error: could not
compile ...` line is left out when this report explains the failure, because
it names the generated package.) `marigold check` does not replace this: a
program that `check` accepts can still fail here, because an undefined
function is only information for `check` (the function may be a Rust item in
scope inside `m!()`), while a build needs every function to exist. Use `-u`
(`--unoptimized`) for quick feedback: an optimized build takes about two
minutes from scratch, an unoptimized one under one.

Stdout belongs to the program, so both commands work in pipes: `run` prints only
what the program prints (when its reader stops early, as in
`marigold run prog.marigold | head -2`, the program ends at once with status 0
and any other output of the same program, such as a `write_file`, is left
incomplete), and `build --format json` prints exactly one JSON document, or
nothing (if cargo failed without a diagnostic about your program, or if the
program has a syntax error, which is reported on stderr as `marigold check`
reports it with the source line and what was expected; no build starts). The
report goes to stderr next to cargo's progress lines. Exit status 0 means the
program compiled (and, for `run`, exited with 0), 1 that it does not compile, 2
that the input could not be read or cargo failed for another reason. `run`
returns the program's own exit status, `128 + N` when it died from signal `N`,
so a program that itself exits with 1 or 2 is indistinguishable from the tool's
statuses. A compile error used to exit with cargo's 101, which is also what a
panicking program exits with.

The built program is at `~/.marigold/<program>/target/debug/<program>`
(`release` without `-u`), or under `CARGO_TARGET_DIR` when that is set;
`marigold install` puts a binary on cargo's install path instead.

Runtime panics are not mapped back to your program: a panic prints a position
in `src/gen.rs` (for example `src/gen.rs:12:5`) and the program exits with 101.
Only compile errors and lints are mapped.

The compiler is stricter than `m!()` was for these programs: lints that are
deny-by-default now stop the build, for example `overflowing_literals`
(`range(3000000000, 3000000003)` over `i32`) or `unconditional_panic` (an
index that is always out of bounds, a division by a literal zero). The report
points at the Marigold construct that holds the code. The lints of the code
marigold itself generates (`unused_imports`, `unused_mut`) are allowed, so
`RUSTFLAGS="-D warnings" marigold run prog.marigold` works for a clean program.
The same allow covers the functions you write: your own `unused_imports` and
`unused_mut` inside a `fn` body stay silent under `build` and `run`, as they
were under `m!()`. Other lints, such as `unused_variables`, are shown.

Comments work in every command: `// ...` to the end of the line and `/* ... */`
(which nest, as in Rust) may stand wherever whitespace may, outside function
bodies, where the comments are Rust's own. Write the opening parenthesis of
`range(`, `.map(` and the other stream functions right after the name: a space
or a comment there (`range (0, 3)`) is a syntax error in every command, and
`run` used to accept it because `m!()` re-spaces the tokens.

Flags, for `build` and `run`: `--detail summary|snippet|context|raw` (or
`0`-`3`), `--only d1,d3`, `--limit N`, `--show-noise` (also show diagnostics
about generated glue code) and `--color auto|always|never`. `build` also takes
`--format human|json`. Each detail level adds to the one before: `summary` is
one line per diagnostic, `snippet` the source line with marks and the
construct, `context` the notes, suggestions and the generated Rust, and `raw`
rustc's own text. The default is `snippet` (`summary` for `--format json`). The
hints name the file; for a program read from stdin they name `FILE`, so save
the program to a file to run them. The width is read from `COLUMNS` (clamped
to 60..400, default 80; a shell usually does not export it, so use `export
COLUMNS`). Set `CARGO` to use another cargo for `build`, `run`, `install` and
`uninstall`.

### Static Analysis

Marigold can statically analyze your program's complexity:

```sh
marigold analyze hello_world.marigold
```

```json
{
  "streams": [
    {
      "description": "input.write_file(...)",
      "cardinality": "5",
      "time_class": "O(1)",
      "exact_time": "O(1)",
      "space_class": "O(1)",
      "exact_space": "O(1)",
      "collects_input": false
    }
  ],
  "program_time": "O(1)",
  "program_exact_time": "O(1)",
  "program_space": "O(1)",
  "program_exact_space": "O(1)",
  "program_cardinality": "5"
}
```

### Editor and Agent Integration

Marigold ships an optional language server, `marigold-lsp`, that reports
diagnostics for `.marigold` files and supports go-to-definition, references,
rename, symbols and hover (with a complexity estimate). None of it is needed to
build or run Marigold programs.

Install the server from a clone of this repository:

```sh
cargo install --path marigold-lsp
```

Then connect your tool using the matching directory under
[integrations/](https://github.com/DominicBurkart/marigold/tree/main/integrations):
Claude Code (plugin), opencode (`lsp` config), Codex (MCP server and
`AGENTS.md`) and pi (extension). `marigold-lsp mcp` serves the same checks,
symbols and complexity estimates as MCP tools for agents without an LSP client.

For tools that can only run shell commands, build the CLI with `-F cli` and run:

```sh
marigold check hello_world.marigold
marigold check --format json hello_world.marigold
```

Diagnostics have three levels. Errors make the program invalid and the command
exit 1. Warnings flag likely mistakes, such as a stream variable read before it
is declared. Information covers names that may be Rust items in scope inside
`m!()`, such as an undeclared function, and can be ignored in that case; but
`marigold build` and `marigold run` do not ignore it, so an undeclared
function that `check` lets through fails the build. Warnings and information
leave the exit code at 0, so read them as well.

Opt-in telemetry annotations (observed inputs, runs and errors per stream
node) are described in
[integrations/telemetry](https://github.com/DominicBurkart/marigold/tree/main/integrations/telemetry).

## Runtimes

By default, Marigold works in a single future and can work with any runtime.

The `tokio` and `async-std` features allow Marigold to spawn additional tasks,
enabling parallelism for multithreaded runtimes.

Marigold supports async tracing, e.g. with tokio-console.

## Platforms

The `tests` workflow builds and tests these targets on every push.

| Target | How CI tests it | Limits |
| --- | --- | --- |
| `x86_64-unknown-linux-gnu` | native | |
| `aarch64-apple-darwin` | native | |
| `aarch64-pc-windows-msvc` | native | |
| `riscv64gc-unknown-linux-musl` | QEMU | `otel-otlp` is built, not tested |
| `wasm32-wasip2` | Wasmtime | no `async-std`, `otel-otlp` |
| `wasm64-unknown-emscripten` | Node, nightly | no `async-std`, `otel-otlp` |

CI also builds armv7 Linux, aarch64 Linux, x86_64 Windows (GNU) and
`wasm32-unknown-unknown`.

### Windows

Windows gives a program's main thread 1 MiB of stack. Parsing the most deeply
nested size notation needs about 1.1 MiB, so parse untrusted notation on a
thread with at least 2 MiB.

### WebAssembly

On both WebAssembly targets in the table:

- Programs run on one thread. Use a current-thread tokio runtime.
- `read_file` and `write_file` block that thread.
- The `marigold` CLI offers `analyze`, `check` and `emit` (`--format rust`,
  `json` or `html`). The other commands need cargo.
- `marigold-lsp` is not supported.
- Metric readers that start a thread, such as `PeriodicReader`, do not work.

To build and run the CLI for `wasm32-wasip2`:

```sh
cargo build --target wasm32-wasip2 -p marigold --features cli
wasmtime run --dir=. target/wasm32-wasip2/debug/marigold.wasm \
  check hello_world.marigold
```

Add `-W max-wasm-stack=8388608` if you analyze deeply nested input.

`wasm64-unknown-emscripten` is a Rust tier 3 target. Build it with a nightly
toolchain and `-Zbuild-std`, and add this to your project's `.cargo/config.toml`:

```toml
[target.wasm64-unknown-emscripten]
rustflags = [
    "-C", "link-arg=-sMALLOC=mimalloc",
    "-C", "link-arg=-sNODERAWFS=1",
    "-C", "link-arg=-sSTACK_SIZE=8388608",
    "-C", "link-arg=-sALLOW_MEMORY_GROWTH=1",
]
```

Emscripten's default allocator returns pointers with less alignment than Rust's
standard library expects on this target, which aborts the program; mimalloc
fixes that. `NODERAWFS` gives `read_file` and `write_file` the real filesystem
under Node. Without it, they see an in-memory one.
