# Marigold network stack: roadmap

Status: design (milestone M0). Nothing described here is implemented. Every
Marigold program in these documents is proposed syntax and does not parse
today.

## Goal

Make Marigold usable as a server language.

- Almost every user needs a simple, semantic HTTP server and client, with JSON
  and gRPC on top. This is the main surface.
- A few users need to build their own protocols. They get a standard library
  at the TCP, TLS and QUIC level.
- A program that uses no network or file features builds for a wasm target
  without WASI. A program that uses them fails at build time with a Marigold
  diagnostic. This needs a capability system.

## Decisions taken

1. **Standard library depth: Marigold over intrinsics.** HTTP, JSON, gRPC
   framing and routing are Marigold source. TCP sockets, TLS and QUIC are thin
   Rust intrinsics (tokio, rustls, quinn) wrapped as Marigold types. No
   cryptography is written in Marigold.
2. **Invariants: per-request bounds.** A listener is an explicitly unbounded
   source. The analyzer reports time and space per request. A body has a
   declared maximum size; larger input is rejected.

3. **One namespace for networking.** Everything network-specific lives under
   `std.net`, so the whole of it can be turned on or off as one capability.
   `std.json` is outside it, because file input and output use it too.

## Documents

- [language-gaps.md](language-gaps.md): the 40 language gaps, with evidence.
- [capabilities.md](capabilities.md): capability set, inference, targets.
- [stream-model.md](stream-model.md): unbounded sources, per-request analysis.
- [http-json.md](http-json.md): HTTP and JSON server and client interface.
- [grpc.md](grpc.md): gRPC server and client interface.
- [transport.md](transport.md): `std.net.tcp`, `std.net.tls`, `std.net.quic`.

## Layers

```text
user program                 http.serve, http.get, grpc services
std.net.http std.net.grpc    Marigold source, shipped with the compiler
std.json                     Marigold source, no network needed
std.net.tcp std.net.tls
std.net.quic std.net.udp     Marigold types over intrinsics
intrinsics                   marigold-impl: tokio net, rustls, quinn
capabilities                 inferred per program, checked against the target
```

The standard library source is embedded in `marigold-grammar`, so the `m!`
macro, the CLI, the language server and the playground read the same files
and none of them fetches anything.

## Shared implementation rules

These apply to every piece of work that adds network or format support,
including the format work running alongside this roadmap.

1. **Codecs are separate from transports.** A format turns bytes into items
   and back. A transport moves bytes. There is one codec per format, whether
   the bytes come from a file or a socket: `marigold_impl::json` serves
   `.json`, `.jsonl`, JSON:API and HTTP bodies, with one element splitter and
   one size bound.
2. **Network code lives under `marigold_impl::net`** (`net::http`,
   `net::grpc`, `net::tls`, `net::tcp`). Protobuf is a codec and stays
   outside it. There is one TLS configuration module and one crypto provider.
3. **Cargo features:** `net` is the base. `net-http`, `net-http-server`,
   `net-grpc`, `net-tls` and `net-quic` each imply it.
4. **Source names are namespaced before modules exist.** A built-in is spelled
   with its full path, such as `std.net.http.serve(":8080")`. When gap 1
   lands, `use std.net.http` allows the short form. No flat names such as
   `read_http_server` are added to the language.
5. **A request carries its reply handle.** A server runtime yields each item
   with a responder, so `respond` can be added without replacing the runtime.
   Acknowledging on receipt is one sink behaviour, not the only one.
6. **Network errors never panic.** Reads and writes yield errors.
7. **Limits are always set:** body size (default 64 KiB), requests in flight
   (1024) and a deadline (30 s), each configurable.
8. **Capabilities:** each network source or sink adds a variant and a rule in
   `marigold-grammar/src/capabilities.rs`, and its runtime carries the same
   kind of bound as `HostReads` so that a wasm build fails with a message.

## Existing issues this work depends on

No issue or pull request framed Marigold as a server language before this
roadmap. All 560 issues and pull requests were listed on 2027-01-01 and their
titles filtered for server, HTTP, gRPC, network, TCP, TLS, QUIC, capability,
WASI, standard library, module and JSON. These are the related ones:

- #499 and #502 (design, undecided) define invariants I1 to I6 and the stages
  `scan`, `chunks`, `flatten`, `chain` and `zip`. Servers amend I3 and I5 and
  need those stages for framing. Their decisions block M3.
- #180 and #179 ask for JSON and JSONL file input and output. `std.json` must
  use the same codec. Draft PR #181 has writers only and has stalled.
- #445: named streams require `Copy` items. Blocks non-`Copy` items.
- #482: comments are a syntax error outside `fn` bodies.
- #526: `async-std` with `io` spawns on Tokio.
- #488, #504 and #519: `marigold check` accepts programs rustc rejects.
- #415: symbolic input sizes; relevant to per-request analysis.
- #494 (merged) set today's wasm behaviour. PR #547 adds `marigold build`,
  which `--target` builds on.

## Milestones

Gap numbers refer to [language-gaps.md](language-gaps.md).

### M0: design

The documents above and one design issue per document. Exit: every design
issue has a decision from the owner.

### M1: capabilities

Gaps 19, 20 and 36. `read_file` and `write_file` move onto `fs.read` and
`fs.write`. Exit: a `read_file` program fails to build for
`wasm32-unknown-unknown` with a Marigold diagnostic, and `range(0, 5).return`
still builds there.

### M2: language core

Gaps 1, 2, 6, 7, 11, 12, 13 and 18. Exit: a module in the style of the
standard library compiles, and non-`Copy` items flow through named streams.

### M3: server streams

Gaps 21, 22, 27, 28, 29 and 34. Exit: a loopback echo pipeline with a timeout,
a concurrency limit and a clean shutdown, and `marigold analyze` reports its
cost per request.

### M4: HTTP and JSON

`std.net.http` server and client over HTTP/1.1, `std.json`, TLS for both.
Issues #180 and #179 close here. Exit: an example server and client pass a
conformance suite on native targets, and the build for
`wasm32-unknown-unknown` is refused.

### M5: transport library

`std.net.tcp`, `std.net.tls`, `std.net.quic`. Gaps 8, 23, 24, 25, 31 and 33.
Exit: a user-written line protocol runs over TCP with TLS and over QUIC.

### M6: native standard library

Gaps 4, 5, 9, 14, 15 and 16. The HTTP/1.1 codec is rewritten in Marigold.
Exit: the M4 conformance suite passes on the Marigold-source codec.

### M7: HTTP/2, gRPC, HTTP/3

`std.net.grpc` server and client, HTTP/2, and HTTP/3 over `std.net.quic`. Exit:
interoperation with a reference gRPC client and server.

### M8: hardening

Fuzzing, benchmarks, documentation, examples, release.

## Sequencing decisions

Taken by the owner on 2027-01-02.

- **hyper for the first release.** The HTTP codec sits behind the final
  Marigold interface and is `hyper` until M6, when a codec written in Marigold
  replaces it. One conformance suite covers both.
- **Effect boundary before release.** All effects (tasks, clock, entropy,
  channels, sockets) go through one runtime interface with a simulated
  implementation (#566, R1 and R2). It does not block merging the first
  runtimes, and it is required before the first release that ships `std.net`.

## Verification for later milestones

Each milestone's exit test runs in CI on a native target, `wasm32-wasip2` and
`wasm32-unknown-unknown`, with the checks the project already enforces
(`cargo fmt`, `cargo clippy --all-features -- -D warnings`,
`cargo test --all-features`).
