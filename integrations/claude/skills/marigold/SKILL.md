---
name: marigold
description: Write, fix, and analyze Marigold (.marigold) stream-processing programs. Use when creating or editing .marigold files or when marigold diagnostics appear after an edit.
---

# Marigold

Marigold is a streaming DSL that compiles to async Rust. A program is a
sequence of declarations (`struct`, `enum`, `fn`) and streams such as
`range(0, 10).map(f).filter(g).return`.

## Diagnostics

After you edit a `.marigold` file, the language server reports diagnostics on
your next turn. Fix every error, fix every warning, and read every information
diagnostic before finishing.

Error: the program is invalid.

- `syntax-error`: the text does not match the grammar. While a file has one,
  no other diagnostics are reported, so check again after fixing it.
- `redeclared-stream-variable`: a stream variable is declared more than once.
  It is reported at each later declaration; rename that declaration.
- `undefined-enum`: `range(Name)` names an enum that is not declared.
- `undefined-type`: a bound expression such as `Name.len()` refers to an
  unknown enum or field.
- `bounds-violation`: an `int[min, max]` or `uint[min, max]` field has
  min > max, or a negative min for `uint`.
- `cyclic-bound`: bound expressions refer to each other in a cycle.
- `bound-division-by-zero`: a bound expression divides by zero.
- `input-too-large`: the file is over 10 MiB and was not checked.
- `invalid-program` and `codegen-error`: the program parses but cannot be
  turned into code; the message says why.
- `invalid-bound-operation`: reserved; nothing emits it today.

Warning: does not make a file invalid, but is almost always a real mistake.

- `undefined-stream-variable`: a stream variable is read before the line that
  declares it, or by its own declaration.

Information: the name may be a Rust item in scope inside `m!()`, because fns and
structs normally live in the Rust code around the program.

- `undefined-stream-variable`: a stream variable is used but not declared in
  this program. It may be a Rust binding with a `get()` method returning a
  stream.
- `undefined-fn`: a function named in `map`, `filter`, `fold` and the like is
  not declared with `fn` in this program.
- `undefined-struct`: `struct=T` names a struct that is not declared.
- `resolver-diagnostics-truncated`: more than 50 redeclaration or
  undefined-name diagnostics were found; only the first 50 of that kind are
  reported. Fix those and check again.

Ignore these information diagnostics only when the name is a Rust item
in scope inside `m!()`; otherwise fix it. `marigold check` exits 0 for
warnings and information and 1 on any error, and, if the MCP server is
registered, `marigold_check` returns `ok: true` with `error_count`,
`warning_count` and `info_count`, so read the diagnostics, not just the ok or
error counts.

## Complexity

Run `marigold analyze <file>` to get JSON with each stream's cardinality and
time/space complexity before choosing between `permutations`, `combinations`,
and filters on large inputs.

## Generated Rust and source map

Run `marigold emit <file>` to print the Rust code the `m!` macro generates for
a program, and `marigold emit --format json <file>` for a JSON document that
maps each top-level Marigold expression to the generated code (byte offsets,
1-based lines, columns in Unicode scalar values, the `source` and `rust` texts
embedded), or `marigold emit --format html <file> > page.html` for one
self-contained web page (no network, no other file) that shows the program next
to the generated Rust with syntax highlighting: pointing at, selecting or
clicking code on one side marks the code it came from or produced on the other,
and `#seg=N`, `#src=A-B` and `#gen=A-B` in the address link to a segment or a
byte range, so the page can be shared. If the program does not compile, stdout
stays empty and the errors go to stderr as `marigold check` prints them. Offsets
refer to the file as it is on disk, not to the text `m!()` sees. The output of
the `cargo install marigold -F cli` build matches `marigold run`; a build with
`-F cli,tokio` generates different code. UNVERIFIED: no test runs
`marigold run` or compiles the emitted code, so neither claim is proven.
