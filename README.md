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

### gRPC

`std.net.grpc.serve` makes a program a gRPC server. At the start of a stream it
serves one method, and every request message becomes an item; at the end of a
stream it serves a server-streaming method that sends the items to its callers.

```marigold
struct Reading {
    sensor: u32 = 1,
    value: i64 = 2
}

std.net.grpc.serve(":50051/demo.Collector/Push", struct=Reading, max_calls=100)
    .ok_or_panic()
    .std.net.grpc.serve("0.0.0.0:50052/demo.Collector/Watch")
```

`= N` is the protobuf number of a field. Callers use a `.proto` file with the
same numbers:

```proto
syntax = "proto3";
package demo;

message Reading {
  uint32 sensor = 1;
  int64 value = 2;
}

message Empty {}

service Collector {
  rpc Push(Reading) returns (Empty);
  rpc Watch(Empty) returns (stream Reading);
}
```

Every field of a struct sent over gRPC needs a number, including the fields of
nested structs. A missing number is a compile error, and the order in which
fields are declared never changes what is sent. Numbers are 1 to 536870911,
without 19000 to 19999, and each is used once per struct. Enum values in a
message are numbered the same way, as in `enum Level { Low = 0, High = 1 }` or
`Low = "low" = 0` for an enum which is also read from CSV; one of them has to be
0, and the enum cannot have a `default` variant. Structs which are not sent over
gRPC need no numbers. A Rust type declared outside the program is sent by
implementing `marigold::marigold_impl::protobuf::Message`.

The target is `host:port/package.Service/Method`; `:port` alone listens on
loopback. Durations are in milliseconds.

| Option | Source | Sink | Default |
| --- | --- | --- | --- |
| `struct` (required on a source) | yes | | |
| `max_calls`: end the stream after this many calls | yes | | no limit |
| `subscribers`: callers to wait for before starting | | yes | 1 |
| `idle_timeout_ms`: stop after this long with no caller | yes | yes | never |
| `send_timeout_ms`: disconnect a caller that does not read | | yes | 30000 |
| `timeout_ms`: deadline of each call | yes | yes | 30000 |
| `max_message_bytes` | yes | yes | 65536 |
| `max_in_flight`: concurrent calls | yes | yes | 1024 |
| `buffer`: queued messages | yes | yes | 64 |
| `tls_cert`, `tls_key`: PEM files, to serve TLS | yes | yes | plaintext |

A source without `max_calls` or `idle_timeout_ms` serves until the program is
stopped. A source's items are `Request<Struct>` values from
`marigold::marigold_impl::net::grpc`: they dereference to the struct and are
written by `write_file` and `.return` as the struct, and a function passed to
`map` or `filter` takes `Request<Struct>`. Network failures do not panic: a
source that cannot start yields an `Err` item, and a sink reports on standard
error. Callers are not authenticated.

`marigold run` enables the `net-grpc` feature for programs that need it; with
the `m!` macro, enable it on the `marigold` dependency. It needs a Tokio runtime
and is not available on WebAssembly targets.

#### Calling a server

`std.net.grpc.call` calls a unary or server-streaming method and yields each
reply, and `std.net.grpc.send` sends a stream as one client-streaming call.

```marigold
struct Reading {
    sensor: u32 = 1,
    value: i64 = 2
}

std.net.grpc.call("http://localhost:50052/demo.Collector/Watch", struct=Reading)
    .ok_or_panic()
    .std.net.grpc.send("https://collector.example:443/demo.Collector/PushAll")
```

A target starts with `http://` or `https://`, and a server's certificate is
always verified. `request=name` names a function without arguments that makes the
request message; without it an empty message is sent. The other options are
`timeout_ms` (30000, for the whole call), `max_message_bytes` (65536),
`ca_cert` (a PEM file of extra certificates to trust) and, on `send`, `buffer`
(64). The replies, the request and the items sent are protobuf messages, so
their fields are numbered as above. A call's replies are `Result` items, calls are not retried, and `send`
reports a failure on standard error.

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
`m!()`, such as an undeclared function, and can be ignored in that case.
Warnings and information leave the exit code at 0, so read them as well.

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
- The `marigold` CLI offers `analyze`, `check` and `emit`. The other commands
  need cargo.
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
