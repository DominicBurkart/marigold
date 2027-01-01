# Marigold config for OpenAI Codex CLI

Codex has no LSP client as of v0.125.0 (a third-party report; re-check before
relying on it), so this optional integration exposes Marigold's checks as an
MCP tool instead. Marigold itself never needs it.

## Tools

The config below runs `marigold-lsp mcp`, a read-only MCP server over stdio
that exposes these tools. Lines and columns are 1-based and counted in
characters. Only `.marigold` files up to 10 MiB can be read.

- `marigold_check`: diagnostics for a file or a source string.
- `marigold_symbols`: declarations and references in a file.
- `marigold_definition`: the declaration for the symbol at a position.
- `marigold_references`: every reference to the symbol at a position.
- `marigold_complexity`: cardinality, time and space for each stream.

There is no hover tool, over MCP or otherwise: `marigold-lsp mcp` does not
offer one, and Codex 0.163.0 listed no LSP tool to the model. Use
`marigold_complexity` for the figures that hover shows in an editor.

## Diagnostic codes

Errors (`ok` is false):

- `syntax-error`: the text does not match the grammar. While a file has one,
  no other diagnostics are reported.
- `redeclared-stream-variable`: a stream variable is declared more than once.
  It is reported at each later declaration; rename that declaration.
- `undefined-enum`, `undefined-type`, `bounds-violation`, `cyclic-bound` and
  `bound-division-by-zero`: an unknown enum or an invalid bounded type.
- `input-too-large`: the file is over 10 MiB and was not checked.
- `invalid-program` and `codegen-error`: the program parses but cannot be
  turned into code; the message says why.
- `invalid-bound-operation`: reserved; nothing emits it today.

Warning: `undefined-stream-variable` for a variable read before it is
declared.

Information: `undefined-stream-variable` for a name that is not declared,
`undefined-fn`, `undefined-struct`, and `resolver-diagnostics-truncated` (more
than 50 redeclaration or undefined-name diagnostics; only the first 50 of that
kind are reported).

An `undefined-fn` can be a Rust item in scope inside `m!()`, but
`marigold build` fails on an undefined function either way, so `ok` does not
mean the program builds.

## Prerequisites

- The `marigold-lsp` binary on your `PATH`, built from a version that includes
  the `mcp` subcommand.

## Install

Append `config.toml` from this directory to `~/.codex/config.toml`:

```toml
[mcp_servers.marigold]
command = "marigold-lsp"
args = ["mcp"]
```

Then copy the contents of `AGENTS.md` into your project's `AGENTS.md` (or into
`~/.codex/AGENTS.md` to apply it everywhere). It tells the agent to call
`marigold_check` after editing `.marigold` files.

## Binary not on the PATH

Use an absolute path in `command`:

```toml
[mcp_servers.marigold]
command = "/home/you/.cargo/bin/marigold-lsp"
args = ["mcp"]
```

## Windows

UNVERIFIED: this integration was not tested on Windows. Build with
`cargo install --path marigold-lsp` and, if the bare command is not found, use
the full path to `marigold-lsp.exe` in `command`, with single-quoted TOML
literal strings or escaped backslashes.

## Uninstall

Delete the `[mcp_servers.marigold]` table from `~/.codex/config.toml` and the
text you copied from `AGENTS.md`.

## Schema

Per the Codex docs, `[mcp_servers.<name>]` requires `command` and accepts
`args`, `env`, `env_vars`, `cwd`, `startup_timeout_sec`, `tool_timeout_sec`,
`enabled`, `required`, `enabled_tools`, and `disabled_tools`. Codex reads
`~/.codex/config.toml` (the `[mcp_servers.marigold]` snippet from this
directory was accepted unchanged on Codex 0.163.0; see Version notes), and
the docs also mention a project-scoped `.codex/config.toml`.

## AGENTS.md convention

Per the Codex docs (not tested here), the global file is
`~/.codex/AGENTS.override.md` if present, otherwise `~/.codex/AGENTS.md`. Each
directory from the Git root down to the working directory is then checked for
`AGENTS.override.md`, then `AGENTS.md`, then any
`project_doc_fallback_filenames`. The files are concatenated, closer ones
winning, and the combined size is capped at 32 KiB by default
(`project_doc_max_bytes`).

## Verify

Ask the agent to add `x.map(undefined_fn)` to a `.marigold` file and check
that it calls `marigold_check` and reports the diagnostic. That is an
information diagnostic, `undefined-fn`, and `ok` stays true. A stream variable
that is never declared, such as `nothing.return`, is also information,
`undefined-stream-variable`, because it may be a Rust binding with a `get()`
method. To get a warning, add `a = a` to the file: reading a variable before
its declaration gives `undefined-stream-variable` as a warning; `ok` is still
true, with a nonzero `warning_count`. Information shows in `info_count`.

## Version notes

- Sources: Codex MCP and AGENTS.md docs, read 2026-10-05 via
  learn.chatgpt.com (redirected from developers.openai.com/codex).
- Verified on Codex 0.163.0 in an isolated container with a scripted model:
  the shipped `config.toml` snippet is accepted unchanged with `marigold-lsp`
  on the `PATH`, and `codex mcp list` shows the server enabled (its Auth
  column reads Unsupported, which is harmless). `AGENTS.md` is picked up from
  a project directory that is not a git repository and is sent to the model as
  a user message. Codex shows the model the tool as namespace
  `mcp__marigold`, tool `marigold_check`. The server's JSON arrives as text in
  the next request's tool output (prefixed `Wall time: ...` and `Output:`),
  including `"code":"undefined-fn"` with `"severity":"information"` and
  `"code":"undefined-enum"` with `"severity":"error"`.
- Also verified on 0.163.0: `marigold_definition` returns the declaration's
  line and column, and `marigold_complexity` returns cardinality, time and
  space for each stream. `marigold_symbols` and `marigold_references` have not
  been called from Codex.
- Minimum Codex CLI version: UNVERIFIED.
- Behaviour with a real model: UNVERIFIED.
- Project-scoped `.codex/config.toml` is honored only for trusted projects,
  per learn.chatgpt.com/docs/extend/mcp (UNVERIFIED).
- The `AGENTS.md` lookup order above comes from a search snippet of the Codex
  AGENTS.md guide and was not read in full or tested.
- The server implements MCP revision 2025-11-25 and answers older
  handshake-based revisions. It has been tested against its own test suite,
  against a running Codex CLI only as listed above (0.163.0, scripted model).
