# Language gaps for a Marigold-native network library

Status: design. This lists what Marigold lacks today for a standard library,
written in Marigold, that exposes TCP, TLS and QUIC and builds HTTP, JSON and
gRPC on them. Each gap gives the evidence, a proposal and the milestone that
closes it (see [README.md](README.md)). **Critical** marks the path to the
HTTP release in M4.

All syntax below is proposed. None of it parses today.

## What the language is today

- Five top-level forms: stream, stream variable, struct, enum, fn (`expr` in
  `marigold-grammar/src/marigold.pest`).
- A `fn` body is opaque Rust text (`fn_body`) pasted into the generated code.
  rustc is the only type checker.
- `map`, `filter`, `filter_map` and `fold` take a function name.
- Structs derive `Copy`. Strings are `string_N`. Enums have unit variants and
  one optional `default` variant.
- Sources: `range`, `read_file`, `select_all`. Sinks: `return`, `write_file`.
- Error handling: `ok()` and `ok_or_panic()`.
- Features are `cfg` attributes in the generator (`nodes.rs`,
  `pest_ast_builder.rs`). `marigold run` always enables `tokio` and `io`.

## A. Program structure

### 1. Modules and `use` (critical, M2)

Evidence: `program = { SOI ~ expr* ~ EOI }`; there is no import form and a
program is one file.

Proposal: `use std.net.http` brings a module into scope; names are reached as
`http.serve`. A module is a file. Items are private unless marked `pub`. The
standard library is a set of modules embedded in `marigold-grammar`. User
modules resolve relative to the program file. Third-party packages are out of
scope for this roadmap.

### 2. Comments outside fn bodies (critical, M2)

Evidence: #482. Comment rules exist only inside `fn_body_content`.

Proposal: `//` line comments anywhere, and `///` documentation comments that
the language server shows on hover. A standard library cannot ship without
them.

### 3. Constants and configuration (M3)

Evidence: no constant form; literals are inline (`free_text_literal`).

Proposal: `const MAX_BODY: usize = 4096` at the top level, and
`env("PORT", default=8080)` as a typed read that needs the `env` capability.
Secrets (TLS keys) are read by path or environment variable, never written in
source.

## B. Expression language and types

### 4. A checked expression language for fn bodies (M6)

Evidence: `fn_body` is balanced-brace text. A Rust body can call
`std::net::TcpStream::connect`, so no capability claim about a program with
Rust bodies can be verified.

Proposal: a native body language with `let`, `if`, `match`, bounded loops,
arithmetic, field access and calls. Rust bodies stay available, marked
`extern fn`, and carry the `foreign` capability (see
[capabilities.md](capabilities.md)). This is the largest item on the list.

### 5. A Marigold type checker (M6, partly M2)

Evidence: #488, #504 and #519 are programs `marigold check` accepts and rustc
rejects. Types are strings passed through (`fn_param_type`, `type_expr`).

Proposal: check stage input and output types in Marigold from M2 (signatures
only), and bodies from M6. Diagnostics then point at Marigold source without
going through the rustc remapper.

### 6. Generic types (critical, M2)

Evidence: `Option<T>` is special-cased in `field_type`; other generics are
passed through as text.

Proposal: `Option<T>` and `Result<T, E>` as language types, and type
parameters on structs, enums and functions. Required for `Result` and for a
codec such as `json<T>`.

### 7. Enums with payloads and pattern matching (critical, M2)

Evidence: `enum_variant` is a name and an optional string value. Only
`default_variant` may hold a type.

Proposal: variants with fields, and `match` (part of gap 4; before M6,
matching is available through stages such as `route`). Protocol states and
error types need them.

### 8. Interfaces (M5)

Evidence: none exist; the set of sources and sinks is fixed in the grammar.

Proposal: `interface` declarations for `Reader`, `Writer`, `Duplex`, `Codec`
and `Transport`. TCP, TLS and QUIC streams then share one type for the code
above them, and an in-memory transport can replace them in tests.

### 9. Closures (M6)

Evidence: `map_fn = { "map(" ~ free_text_identifier ~ ")" }`.

Proposal: `map(x -> x + 1)` and stage arguments that are expressions. The
grammar comments already describe this form; it was never implemented.

### 10. Tuples and async functions (M5)

Evidence: functions are synchronous Rust. A function cannot await.

Proposal: tuple types, and functions that perform I/O through intrinsics. A
function is asynchronous when it reaches an asynchronous intrinsic; the user
does not write `async`.

## C. Data

### 11. Bounded bytes and strings (critical, M2)

Evidence: `string_type = @{ "string_" ~ ASCII_DIGIT+ }` is the only text
type. There is no byte type.

Proposal: `bytes[N]` and `string[N]`, each a length and up to N bytes,
following `int[min, max]`. `string_N` stays as an alias. The size is what
makes per-request space a static fact.

### 12. Non-`Copy` items (critical, M2)

Evidence: #445. `MultiConsumerStream` requires `T: Send + Copy + 'static`, and
`StructDeclarationNode` derives `Copy` for every struct.

Proposal: items move by default; a stream variable with several consumers
clones. A 64 KiB body must not be copied at every stage. Borrowed views
(`bytes` slices) stay inside a function and cannot be stream items.

### 13. Bounded maps and lists (critical, M2)

Evidence: no collection types.

Proposal: `list<T>[N]` and `map<K, V>[N]`. Headers and query parameters need
them. The bound is part of the type.

### 14. Binary layout (M6)

Evidence: none.

Proposal: big- and little-endian integer reads and writes on `bytes`,
variable-length integers, and struct declarations with an explicit wire
layout. HTTP/2 frames and protobuf need them.

### 15. Bitwise and checked arithmetic (M6)

Evidence: arithmetic exists only in bound expressions (`bound_expr`).

Proposal: part of gap 4. Overflow is an error or explicitly wrapping; it is
never silent.

### 16. Text encodings (M6, intrinsics in M4)

Proposal: UTF-8 validation, percent, base64 and hex encoding. Intrinsics
first, Marigold source once gap 4 lands.

### 17. Time, addresses and URLs (M3)

Proposal: `duration` and `instant` (literals such as `30s`), `ip`,
`socket_addr` and `url` as parsed, validated types. A malformed literal is a
compile-time error.

## D. Errors and effects

### 18. Errors (critical, M2)

Evidence: `ok_fn`, `ok_or_panic_fn`; generated code calls
`.expect("Marigold could not open file")`.

Proposal: `Result<T, E>` items; stages `or_else(handler)` and
`errors_to(sink)` to route failures; a `?` operator inside native bodies. A
server never panics on I/O failure.

### 19. Capability inference (critical, M1)

See [capabilities.md](capabilities.md).

### 20. Intrinsic declarations (critical, M1)

Evidence: built-in stages are hard-coded in the grammar and generator.

Proposal: `intrinsic fn` in a standard-library module binds a Marigold
signature to a Rust path in `marigold-impl` and names its capabilities. Only
standard-library modules may declare intrinsics.

## E. Stream model

Gaps 21, 22, 27, 28, 29 and 34 are specified in
[stream-model.md](stream-model.md).

### 21. Unbounded sources (critical, M3)

Evidence: invariant I3 in #499: every source is finite.

### 22. Request and response correlation (critical, M3)

Evidence: an item has no identity; a sink cannot know which request an item
answers.

### 23. Streams of streams (M5)

Evidence: `select_all` is the only way to combine streams and takes a fixed
list.

Proposal: `each(conn -> pipeline)` runs one sub-pipeline per item of an outer
stream, with a concurrency limit. A TCP listener yields connections; each
connection is a duplex byte stream.

### 24. Duplex streams (M5)

Proposal: a value with a source half and a sink half, closed together. TCP
connections and QUIC bidirectional streams are duplex.

### 25. User-defined sources and sinks (M5)

Evidence: `input_function` and `output_function` are closed sets.

Proposal: a module may declare a source or sink in terms of an interface
(gap 8). `http.serve` and `respond` are then library code.

### 26. Stateful and framing stages (M3)

Evidence: #502 proposes S1 `scan`, S3 `chunks`, S5 `flatten`, S6 `chain` and
S7 `zip`. A length-prefixed frame decoder is a `scan` over bytes.

### 27. Concurrency limits and backpressure (critical, M3)

Evidence: `map` parallelism is chosen by the generator from the runtime
feature (`pest_ast_builder.rs`, lines near 891); the user cannot set it.

### 28. Timeouts and cancellation (critical, M3)

Evidence: none.

### 29. Graceful shutdown (critical, M3)

Evidence: a program ends when its sources end; there are no signals.

### 30. Shared bounded state (M5)

Proposal: a declared, bounded store (`state cache: map<K, V>[1024]`) that
stages read and write. Its size enters the program's space bound.

### 31. Resource lifetimes (M5)

Proposal: handles (sockets, files) are closed when the stream that owns them
ends or is cancelled. A handle cannot be copied.

## F. Runtime

### 32. Runtime selection (M3)

Evidence: #526. `async_runtime.rs` picks Tokio when both features are on, and
`io` requires Tokio regardless.

Proposal: network intrinsics require Tokio and say so. A program that needs
the `net` feature with `async-std` alone is rejected with a diagnostic.

### 33. Transport intrinsics (M5, a subset in M4)

See [transport.md](transport.md).

## G. Analyzer

### 34. Per-request complexity (critical, M3)

Evidence: `marigold analyze` reports `program_time` and
`program_cardinality`; both are meaningless for an unbounded source.

### 35. Space for bounded types (M3)

Evidence: #501 (bounded state reported as O(1) with no size).

Proposal: per-request space is the sum of the item sizes alive at once, times
the concurrency limit for the whole server.

## H. Tooling

### 36. Build targets (critical, M1)

See [capabilities.md](capabilities.md). Builds on PR #547.

### 37. Language server across modules (M2)

Go-to-definition, hover and rename into standard-library modules, and source
maps that cover more than one file.

### 38. Deterministic network tests (M3)

An in-memory transport and a virtual clock, so tests of timeouts and
shutdown do not depend on wall-clock time (#510 and #543 show why).

### 39. Telemetry per request (M4)

One span per request, extending `marigold-grammar/src/instrument.rs`.

### 40. Playground (M1)

Show the inferred capability set and the diagnostic for a target without it.
