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

### HTTP server

Everything which touches the network lives under `std.net` and is written with
its full path. `marigold run` enables what a program uses; with the `m!` macro,
use the `net-http-server` feature of `marigold` and a Tokio runtime. There are no
sockets on WebAssembly, where enabling the feature is a compile error.

```marigold
struct Greeting {
    name: string_64,
}

struct Reply {
    letters: usize,
}

fn count(g: Greeting) -> Reply { Reply { letters: g.name.len() } }

std.net.http.serve("127.0.0.1:8080")
    .post("/count", json<Greeting>)
    .map(count)
    .respond(json)
```

```sh
curl -d '{"name":"marigold"}' http://127.0.0.1:8080/count
```

`std.net.http.serve(address, ...)` listens, and `.post(path, codec)`, `.put` or
`.patch` chooses the requests to consume. The codec is `bytes`, `json<Type>` or
`csv<Type>`. There are two ways to continue:

* **Answer each caller.** Each request is one item, which may go through `map`
  stages and must end in `.respond(json)` or `.respond(bytes)`, optionally with
  `status=201`. Other stages are errors, because they would leave a request
  without an answer.
* **Acknowledge and process.** After `.ack()` each caller gets `200` once its
  body is queued, and the items are ordinary `Result`s which any stage and output
  accept. A `csv` body (with a header row) gives one item per record, and a `json`
  body one per element of an array, or the single value. `csv` needs `.ack()`.

`.std.net.http.publish(address, format, ...)` is an output which serves the
stream as the response body of a `GET` request, as `bytes`, `csv` rows or one
`json` array. It consumes nothing until its callers are connected, sends each of
them every item, and stops when the stream ends. Later callers get `409`.

| option | where | meaning | default |
| --- | --- | --- | --- |
| `tls=std.net.tls.cert_files("c.pem", "k.pem")` | `serve`, `publish` | serve `https` | plain `http` |
| `version=1.1`, `2` or `3` | `serve`, `publish` | require that HTTP version | 1.1, and 2 where enabled |
| `max_requests=N` | `serve` | end the stream after N requests | never ends |
| `max_in_flight=N` | `serve` | requests handled at once | 1024 |
| `timeout=30s` | `serve` | deadline for each request (`s` or `ms`) | 30 s |
| `max=64kb` | route | largest body (`kb`, `mb` or bytes) | 64 KiB |
| `path="/x"` | `publish` | the only path served | `/` |
| `callers=N` | `publish` | callers to wait for before starting | 1 |

A body which does not decode gets `400` and none of it is used; a body which is
too large gets `413`, another path `404`, another method `405`, a missed
deadline `408` or `504`, and requests after the last one `503`.

The address is a `host:port` to bind; `:8080` means every IPv4 interface. There
is no authentication. `version=2` needs the `net-http2` feature, which `marigold run` enables for a
program that asks for it. Over TLS it is negotiated by ALPN; without TLS the
caller must already know (`curl --http2-prior-knowledge`). With the feature on
and no `version`, a server accepts both.

`version=3` needs `tls=` and the `net-http3` feature, and listens on the UDP
port only (`curl --http3-only`, with a curl built for HTTP/3). QUIC does not
report when a response has arrived, so a server which is ending closes a
connection once it has sent nothing for a second.

A server which cannot start (the port is taken, or the
certificate does not load) prints why to standard error and ends its stream.

### HTTP client

```marigold
struct Reading {
    celsius: i32,
}

std.net.http.get("http://127.0.0.1:8080/readings", csv<Reading>)
    .ok()
    .std.net.http.post("http://127.0.0.1:8081/readings", json)
```

`std.net.http.get(url, codec, ...)` is a stream input and needs the `net-http`
feature, as does the output `.std.net.http.post(url, format, ...)`, which sends
the whole stream as the body of one request while it is produced.

A read gives `Result` items: the whole body for `bytes`, one per record for
`csv<Type>`, and one per element of a top-level array, or the single value, for
`json<Type>`. A connection failure, a status other than 2xx, or a body which is
cut off or does not decode is an `Err` item. A failed `post` prints why to
standard error.

| option | where | meaning | default |
| --- | --- | --- | --- |
| `version=1.1`, `2` or `3` | `get`, `post` | require that HTTP version | negotiated: 1.1, or 2 where enabled |
| `tls=std.net.tls.ca_file("ca.pem")` | `get`, `post` | also trust this certificate | the platform's |
| `timeout=30s` | `get`, `post` | limit on connecting and on each wait | 30 s |
| `max=64kb` | `get` | largest body, record or element | 64 KiB |

Certificates are always verified. A `get` follows redirects, but not from
`https` to `http`; a `post` follows none. `version=3` needs an `https` URL,
follows no redirects and does not use a proxy; other requests take proxies from
the environment. Request headers and authentication are not supported.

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
