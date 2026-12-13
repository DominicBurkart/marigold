# marigold-playground

The client-side half of the Marigold playground: Marigold source goes in, and
the generated Rust, diagnostics, stream complexities and highlight tokens come
out. Nothing is sent to a server.

```rust
let result = marigold_playground::inspect("range(0, 3).return");

assert!(result.rust.is_some());
assert_eq!(result.streams[0].cardinality, "3");
```

## JavaScript interface

`inspect(source: string): string` returns JSON:

```json
{
  "rust": "string or null",
  "diagnostics": [
    {
      "severity": "error or warning",
      "code": "string",
      "message": "string",
      "start": 0,
      "end": 0,
      "line": 1,
      "column": 1
    }
  ],
  "streams": [
    { "label": "string", "cardinality": "string", "time": "string", "space": "string" }
  ],
  "program": { "time": "string", "space": "string" },
  "tokens": [{ "start": 0, "end": 0, "class": "keyword" }]
}
```

`program` is null when there is no stream. Offsets and columns count UTF-16 code
units, so they index JavaScript strings. Lines and columns start at 1. Tokens are
sorted, do not overlap, and are one of `keyword`, `function`, `type`, `number`,
`string`, `operator`, `comment`, `variable` or `punctuation`.

`build_info(): string` returns `{"version": string, "features": [string]}`.

## Limits

| Condition | Diagnostic code |
| --- | --- |
| Source over 64 KiB (no tokens are returned) | `input-too-large` |
| Over 256 of `(`, `[`, `{`, `<` or 4000 words and symbols | `too-complex` |
| Very large combinatoric sizes (warning, no streams) | `analysis-skipped` |

If a call throws, discard the WebAssembly instance and load a new one.

## Features of the generated Rust

The WebAssembly build always enables the grammar's `io` feature, so the Rust
matches what `cargo install marigold -F cli` produces with `marigold emit` and
`marigold run`. An `m!` user without the `io` feature gets the code for structs
and enums without the `serde` parts.

The playground cannot compile Rust. A program with `rust` set can still fail to
build, for example when it calls a function that is never declared.

## Build the web bundle

The `wasm-bindgen` command line tool must have the same version as the
`wasm-bindgen` dependency. From the repository root:

```sh
rustup target add wasm32-unknown-unknown
cargo install wasm-bindgen-cli --version 0.2.130 --locked
cargo build --release --target wasm32-unknown-unknown -p marigold-playground
wasm-bindgen --target web --out-dir target/marigold-playground-web \
  target/wasm32-unknown-unknown/release/marigold_playground.wasm
node marigold-playground/smoke.mjs target/marigold-playground-web
```
