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

### Vortex files

`read_file` and `write_file` also handle [Vortex](https://vortex.dev), a
compressed columnar format, with one column per struct field:

```marigold
struct Reading {
    sensor: string_16,
    celsius: Option<i32>
}

read_file("readings.vortex", vortex, struct=Reading)
    .ok_or_panic()
    .write_file("copy.vortex", vortex)
```

`marigold run` and `marigold install` turn the `vortex` cargo feature on for
programs that use it. With the `m!` macro, turn it on yourself; it needs a Tokio
runtime and is not available on wasm targets.

- Rows are read and written in batches of at most 8192.
- Vortex compresses internally, so `write_file` rejects `compression=gz` and
  paths ending in `.gz`.
- Items written must be structs that implement `serde::Serialize` and
  `serde::Deserialize` (marigold structs do). `u128`, `i128` and the value of an
  enum's `default` variant with a payload, like `Other(string_8)`, can't be
  written.

`marigold run` builds the program against the published `marigold` crate that
matches the installed CLI version. To build against a local checkout instead,
set `MARIGOLD_WORKSPACE_PATH` to the checkout's `marigold` crate directory.

### JSON:API

`read_file` and `write_file` also take `jsonapi`, for
[JSON:API 1.1](https://jsonapi.org/format/1.1/) documents:

```marigold
struct Article {
    id: u64,
    title: string_64,
}

read_file("articles.json", jsonapi, struct=Article)
    .ok_or_panic()
    .write_file("copy.json", jsonapi, type="articles")
```

Each resource in `data` is one item: `id` and `type` fill the fields of the same
name, and so does each member of `attributes`. Reading streams `data` one
resource at a time, and an errors document is one `Err` item. Writing requires an
`id` field. A resource's `type` is the item's `type` field, else the `type="..."`
argument, else the struct's name. A `.gz` path is compressed, as with CSV.
`relationships`, `included`, `links` and `meta` are not read or written.
### Parquet

Read and write [Apache Parquet](https://parquet.apache.org/) files with the
`parquet` format:

```marigold
struct Reading {
    sensor: string_8,
    value: i32,
}

read_file("readings.parquet", parquet, struct=Reading)
    .ok_or_panic()
    .write_file("copy.parquet", parquet)
```

`marigold run` and `marigold install` enable the `parquet` feature when a program
needs it. With the `m!` macro, enable it on the `marigold` dependency.

- Columns are matched to struct fields by name. Other columns are ignored, and an
  `Option` field without a column is `None`.
- Each row is a `Result`: a value that does not fit its field is an error for that
  row. A file that is not Parquet is a single error.
- Rows are decoded 1024 at a time. The compressed columns of one row group are
  held in memory while it is read.
- A written struct has one column per field, and so does an array or tuple.
  Any other item goes in a column named `value`.
- A stream with no items still produces a file with its columns. The file is
  complete only once the stream has ended.
- Pages are compressed with Snappy; `compression=gz` and `compression=none` are
  the alternatives. A path ending in `.gz` is rejected.
- `char` is stored as its code point. `u128`, `i128` and bounded types that need
  them cannot be written.
- Not available on WebAssembly.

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
0, and the enum cannot have a `default` variant. The same holds for Kafka's
`protobuf` format. Structs which are not sent as protobuf need no numbers. A Rust type declared outside the program is sent by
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

## Files

`read_file` and `write_file` support CSV (`csv`) and [JSON
Lines](https://jsonlines.org/) (`jsonl`, one JSON value per line). They need the
`io` feature, which `marigold run` enables.

```text
struct Ship { class: string_8, crew: u32 }

read_file("ships.jsonl", jsonl, struct=Ship)
    .ok_or_panic()
    .write_file("out/ships.jsonl.gz", jsonl)
```

`read_file` yields a `Result` per record, so follow it with `.ok()` to skip bad
records or `.ok_or_panic()` to stop at the first one. A path ending in `.gz` is
read and written gzipped; override this with `infer_compression=false` when
reading and `compression=none` or `compression=gz` when writing. `write_file`
creates missing parent directories.

With `jsonl`, blank lines are skipped, unknown keys are ignored and a line
longer than 16 MiB is an error. `NaN` and infinite floats are written as `null`.
An enum value of a `default Name(string_N)` variant is written as
`{"Name":"value"}`, which cannot be read back into the enum.
## Kafka

Built with the `net-kafka` feature, programs can read from and write to Apache
Kafka. `marigold run` enables it when a program needs it. It needs a Tokio
runtime, and building it needs a C compiler, `make` and the OpenSSL headers.

```marigold
fn reversed(v: Vec<u8>) -> Vec<u8> { v.into_iter().rev().collect() }

std.net.kafka.consume("localhost:9092", "orders,returns", bytes, group="billing")
    .ok()
    .map(reversed)
    .std.net.kafka.produce("localhost:9092", "reversed", bytes, compression=zstd)
```

- `std.net.kafka.consume(brokers, topics, format, ...)` yields a `Result` for each
  item of each message's payload. `consume_records` yields
  `marigold_impl::net::kafka::Record` values, which add the key, headers, topic,
  partition, offset and timestamp.
- The source runs until the program stops, unless it has `until=end` (the end
  of the topics when it started), `max_messages=N` or `idle_timeout=5s`.
- `start=earliest` (default), `latest`, `offset(N)` or `timestamp(MILLIS)`.
- With `group="name"` the group resumes where it left off. `commit=taken`
  (default) commits a message once the pipeline has taken it; stages which work
  on several items at once may not have finished, so use `commit=manual` and
  `Record::commit` if a crash must not lose any. `commit=never` commits nothing.
- `std.net.kafka.produce(brokers, topic, format, ...)` sends one message per item,
  in order, and flushes before it finishes. `key=f` names a function from `&T`
  to bytes or a string. Failures are reported on standard error.
- `tls=std.net.tls.system_roots()` or `tls=std.net.tls.ca_file("ca.pem")`,
  `client_cert=std.net.tls.cert_files("cert.pem", "key.pem")`, and
  `sasl=plain` (or `scram_sha_256`, `scram_sha_512`) with `username="name"` and
  `password_env="VARIABLE"`.
- Also: `compression=gzip|snappy|lz4|zstd`, `max_bytes=1mb` (the default),
  `timeout=30s`, `max_in_flight=1024`.

#### Payload formats

| Format | A message holds | `consume` | `produce` |
|---|---|---|---|
| `bytes` | arbitrary bytes | `bytes` | `bytes` |
| JSON | a value, or an array of items | `json<T>` | `json` |
| JSON Lines | an item per line | `jsonl<T>` | `jsonl` |
| CSV | a header row and rows | `csv<T>` | `csv` |
| JSON:API | a document | `jsonapi<T>` | `jsonapi` |
| Protobuf | one message | `protobuf<T>` | `protobuf` |
| Parquet | a whole file | `parquet<T>` | `parquet` |
| Vortex | a whole file | `vortex<T>` | `vortex` |

```marigold
struct Order { id: i32, total: i32 }

std.net.kafka.consume("localhost:9092", "orders", json<Order>, until=end)
    .ok()
    .std.net.kafka.produce("localhost:9092", "orders-parquet", parquet, batch=1000)
```

- `protobuf` needs a number on every field, as gRPC does: `struct Order { id:
  i32 = 1, total: i32 = 2 }`.
- `batch=N` puts up to N consecutive items with the same key in a message, for
  every format but `bytes` and `protobuf`. A message waits until it is full or
  the stream ends, with no time limit.
- A payload which cannot be decoded, including a null payload (tombstone), is an
  `Err` item; the source carries on. A tombstone is an empty item with `bytes`.
- `max_bytes` bounds the payload. Parquet and Vortex payloads are compressed, so
  their rows can take much more memory than that.
- `produce(..., jsonapi, type="orders")` sets the resource type; it defaults to
  the struct's name.
- Protobuf needs the `protobuf` feature, Parquet `parquet` and Vortex `vortex`,
  next to `net-kafka`. `marigold run` enables them.
- `Record::commit`, and `commit=taken`, work on whole messages: committing one
  item of a batch commits the others with it.

Kafka connections use librdkafka and OpenSSL, not the rustls used elsewhere in
`std.net`.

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
