# Capabilities

Status: design. Proposed syntax; none of it parses today.

## Problem

A program that reads a file builds for `wasm32-unknown-unknown` today and
fails when it runs: on wasm, `marigold-impl` replaces `tokio::fs` with
`blocking_fs.rs`, which calls `std::fs`, and that target has no file system.
Network features would behave the same way.

Required behaviour:

- a program that uses no file or network feature builds for a wasm target
  without WASI;
- a program that uses one fails at build time, with a diagnostic that names
  the Marigold construct and the missing capability.

## The capability set

Every network capability is a child of `net`, and `net` corresponds to the
`std.net` namespace: a program needs `net` exactly when it uses something under
`std.net`. Turning `net` off (a target without it, or `--deny net`) rejects all
of it at once. Nothing outside `std.net` may reach the network.

| Capability | Granted by use of |
| --- | --- |
| `fs.read` | `read_file` |
| `fs.write` | `write_file` |
| `net.tcp.connect` | TCP client, HTTP and gRPC clients |
| `net.tcp.listen` | TCP listener, HTTP and gRPC servers |
| `net.udp` | UDP sockets, QUIC |
| `net.dns` | connecting to a host name |
| `net.tls` | TLS client or server |
| `net.quic` | QUIC endpoints |
| `clock` | timeouts, `now()` |
| `entropy` | TLS, QUIC, random values |
| `env` | `env(...)`, command-line arguments |
| `foreign` | an `extern fn` with a Rust body |

`stdout` is not a capability: `.return` hands items to the host.

## Declaration

Only intrinsics declare capabilities. Only standard-library modules declare
intrinsics.

```marigold
// std/net/tcp.marigold
intrinsic fn connect(addr: socket_addr) -> Result<TcpStream, NetError>
  needs net.tcp.connect
  = "marigold_impl::net::tcp_connect"
```

Users never write a capability. They can read the inferred set.

## Inference

The capability set of a program is the union of the capabilities of every
intrinsic reachable from its streams, through stages, functions and modules.
An imported module that is not used contributes nothing.

```sh
marigold check --capabilities server.marigold
```

```text
net.tcp.listen  http.serve at 6:1
clock           http.serve at 6:1 (request timeout)
```

## Targets

| Target | Capabilities |
| --- | --- |
| native (Linux, macOS, Windows) | all |
| `wasm32-wasip2` | `fs.*`, `clock`, `entropy`, `env`; network: see below |
| `wasm32-unknown-unknown` | none |
| `wasm64-unknown-emscripten` | `fs.*`, `clock`, `entropy`, `env` |

WASI 0.2 defines TCP and UDP sockets, but whether Tokio's network types work
on `wasm32-wasip2` is not verified here. M1 ships that target without network
capabilities. A later change adds each one with a test that exercises it in
wasmtime.

## Enforcement

Two layers, because Marigold is used both through the CLI and through `m!`.

### In the Marigold compiler

`marigold check`, `build` and `run` take `--target`. The default is the host.

```text
error[capability]: `http.serve` needs `net.tcp.listen`
  --> server.marigold:6:1
  = target `wasm32-unknown-unknown` does not provide it
```

### In the Rust build

The `m!` macro cannot see the target, and the generated code is the same for
every target. The guard is in `marigold-impl`: the functions of the wasm file
shim require the `HostReads` or `HostWrites` trait, which bare wasm targets do
not implement, so the build fails with the message:

```text
marigold: `read_file` needs `fs.read`, which this target does not provide
```

Network intrinsics use the same technique.

Each capability group also maps to a `marigold-impl` cargo feature. `net` is
the switch for the whole of `std.net`; the others build on it:

| Feature | Capabilities | Dependencies |
| --- | --- | --- |
| `io` (exists) | `fs.*` | csv-async, async-compression |
| `net` | `net.tcp.*`, `net.udp`, `net.dns`, `clock` | tokio `net`, `time` |
| `net-tls` (implies `net`) | `net.tls`, `entropy` | rustls |
| `net-quic` (implies `net-tls`) | `net.quic` | quinn |

`marigold run` and `marigold build` write only the inferred features into the
generated `Cargo.toml`. Today `marigold_dependency` in `marigold/src/main.rs`
always writes `tokio` and `io`. A program that uses `m!` with a capability
whose feature is off fails with a message that names the feature.

## Rust function bodies

A `fn` with a Rust body can do anything, so no claim about it can be checked.

- A function with a Rust body is `extern fn` and carries `foreign`.
- Until the native expression language exists (gap 4), every user function is
  one. To keep today's programs building, all targets grant `foreign`; the
  check is off by default.
- `--deny foreign` turns it on. The standard library is built with it once
  M6 lands.

So before M6 the guarantee covers Marigold constructs (sources, sinks, stages
and library calls), not the Rust inside function bodies.

## Migration of `read_file` and `write_file` (M1)

1. Tag `read_file` with `fs.read` and `write_file` with `fs.write`.
2. Guard the wasm file shim with the `HostReads` and `HostWrites` bounds.
3. Keep `blocking_fs.rs` for the WASI and Emscripten targets.
4. Infer the `io` feature in `marigold run` instead of always enabling it.

Exit test: on `wasm32-unknown-unknown`, `range(0, 5).return` builds and a
`read_file` program fails with the diagnostic above. Both cases go into
`.github/workflows/wasm.yaml`.

## Open questions

1. Should `net.tcp.connect` carry an allow-list of hosts, as WASI and Deno
   do? Proposed: no, not in this roadmap; the granularity above leaves room.
2. Should the capability set be written in the program (`needs net`), so a
   reader sees it without running a tool? Proposed: no; inferred only, and
   shown by the language server on hover.
3. Is turning the `foreign` check off by default acceptable until M6?
