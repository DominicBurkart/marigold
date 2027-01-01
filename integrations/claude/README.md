# Marigold LSP plugin for Claude Code

This optional plugin connects Claude Code to `marigold-lsp`, so Claude is
shown diagnostics after it edits a `.marigold` file and can use
go-to-definition and hover through the built-in `LSP` tool. Diagnostics arrive
on the model's next turn, not in the edit result (see Verify). Marigold itself
never needs this plugin.

## Prerequisites

- Claude Code with plugin LSP support (see Version notes).
- The `marigold-lsp` binary on the `PATH` of the shell that starts `claude`.
  Build it from this repository with `cargo install --path marigold-lsp`.

## Install

From a clone of this repository, inside Claude Code:

```text
/plugin marketplace add ./
/plugin install marigold-lsp@marigold
```

Or from a shell:

```bash
claude plugin marketplace add ./
claude plugin install marigold-lsp@marigold
```

To try the plugin for one session without installing it:

```bash
claude --plugin-dir ./integrations/claude
```

The marketplace manifest is `.claude-plugin/marketplace.json` at the
repository root. It lists one plugin, sourced from `./integrations/claude`.

## What it configures

`.lsp.json` maps the `.marigold` extension to the `marigold` language id and
starts `marigold-lsp` over stdio. It deliberately sets none of the optional
tuning fields (`restartOnCrash`, `shutdownTimeout`, and similar), so the
defaults apply.

## Verify

Ask Claude to add `x.map(undefined_fn)` to a `.marigold` file and then to keep
working, for example by reading the file back. That yields an information
diagnostic, `undefined-fn`. To see a warning, add `a = a`, a variable read
before it is declared, which yields `undefined-stream-variable`. A stream
variable that is never declared yields the same code as information. Claude
Code is
documented to
show a line reading `Found N new diagnostic issues`, with Ctrl+O to expand it;
both are UNVERIFIED here. To check the plugin without relying on that line,
run `claude plugin details marigold-lsp`, open `/plugin` and read the Errors
tab (an `Executable not found in $PATH` message means `marigold-lsp` is not on
the `PATH`), and run `claude plugin validate ./integrations/claude`.

Diagnostics arrive on the model's next turn, not in the edit result (observed
on Claude Code 2.1.289). Whether a model that ends its turn immediately after
the edit acts on them is UNVERIFIED. As a backstop, have the agent run
`marigold check` before it finishes.

Diagnostics have three severities.

Errors mean the program is invalid:

- `syntax-error`: the text does not match the grammar. While a file has one,
  no other diagnostics are reported, including `redeclared-stream-variable`.
- `redeclared-stream-variable`: a stream variable is declared more than once.
  It is reported at each later declaration; fix it by renaming that
  declaration.
- `undefined-enum`, `undefined-type`, `bounds-violation`, `cyclic-bound` and
  `bound-division-by-zero`: an unknown enum or an invalid bounded type.
- `input-too-large`: the file is over 10 MiB and was not checked.
- `invalid-program` and `codegen-error`: the program parses but cannot be
  turned into code; the message says why.
- `invalid-bound-operation`: reserved; nothing emits it today.

The only warning is `undefined-stream-variable` for a variable read before it
is declared, which is almost always a real mistake. An undeclared stream
variable (`undefined-stream-variable` again; a Rust binding with a `get()`
method can satisfy it), `undefined-fn` and `undefined-struct` are
information, because Marigold fns and structs normally live in Rust code
surrounding the program inside `m!()`; the message says the name may be a Rust
item in scope and can be ignored in that case. `marigold build` does not
ignore it: a `check` that exits 0 does not mean the program compiles, so
`marigold build -u --format json <file>` is how to find out (follow the
`disclosure.next` commands of its report for more detail).
`resolver-diagnostics-truncated` is also information: more than 50
redeclaration or undefined-name diagnostics were found, and only the first 50
of that kind are reported. Fix those and check again.

`marigold check` exits 0 for warnings and information and 1 on any error, and,
if the MCP server is registered, `marigold_check` returns `ok: true` when
there are no errors, with `error_count`, `warning_count` and `info_count`. The
Claude Code LSP client shows information diagnostics at information level; how
Claude Code surfaces them to the model is UNVERIFIED. The plugin ships a
`marigold` skill that tells Claude this.

## Go-to-definition and hover

Verified on Claude Code 2.1.289 in the container harness, with a scripted model
and the plugin loaded with `--plugin-dir`. The built-in `LSP` tool was in the
tool list without extra settings. For
`y = range(0, 2)`, `x = range(0, 7)`, `x.return`, `y.return` on four lines,
`goToDefinition` at line 3, character 1 returned
`Defined in hello_world.marigold:2:1`, and `hover` there returned
`x = range(0, 7)` with `cardinality: 7`, time and space. Whether a real model
chooses to call the tool: UNVERIFIED.

## Checking from the command line and MCP

`marigold check` needs the CLI built with the `cli` feature:
`cargo install marigold -F cli` (or `cargo install --path marigold -F cli`
from a clone).

`marigold emit <file>` prints the Rust code that `m!` generates for the
program, and `marigold emit --format json <file>` prints a JSON document that
also maps each top-level expression to the code generated for it. Offsets are
byte offsets into the file; lines are 1-based and columns count Unicode scalar
values. `marigold emit --format html <file>` prints the same information as one
self-contained web page that shows the program next to the generated Rust and
marks the matching code on the other side when you point at, select or click
code. Errors go to stderr, stdout is a complete document or empty.
`marigold build` and `marigold run` compile exactly this output, and a build
with `-F cli,tokio` prints different (parallel) code;
`marigold/tests/claims_cli.rs` tests both claims against a real rustc.

The `marigold_check` tool is exposed only by `marigold-lsp mcp`. This plugin
registers the language server, not the MCP server. To add the MCP server to
Claude Code as well, run:

```bash
claude mcp add marigold -- marigold-lsp mcp
```

Add `--scope project` or `--scope user` before the server name to change where
the registration is stored. On Claude Code 2.1.289, with a scripted model, the
first command (default scope) made `mcp__marigold__marigold_definition` and
`mcp__marigold__marigold_complexity` callable, and both returned the expected
declaration and cardinality. The model received the server's JSON
(`structuredContent`). The MCP server has no hover tool;
`marigold_complexity` is how it reports complexity. The `--scope` options were
checked against the Claude Code MCP docs only.

## Binary not on the PATH

If `marigold-lsp` is not on the `PATH`, put its absolute path in `command` in
`integrations/claude/.lsp.json`. The docs say `command` may contain spaces
only when it starts with `/`.

```json
{
  "marigold": {
    "command": "/home/you/.cargo/bin/marigold-lsp",
    "extensionToLanguage": {
      ".marigold": "marigold"
    }
  }
}
```

For `claude mcp add`, use the same absolute path after `--`.

## Windows

UNVERIFIED: this integration was not tested on Windows. Build with
`cargo install --path marigold-lsp`, which should place `marigold-lsp.exe` in
`%USERPROFILE%\.cargo\bin`. If Claude Code does not resolve the bare
command, put the full path to the `.exe` in `command`, with forward slashes or
escaped backslashes in the JSON.

## Uninstall

```bash
claude plugin uninstall marigold-lsp@marigold
claude plugin marketplace remove marigold
```

If you registered the MCP server, also run `claude mcp remove marigold`
(documented at <https://code.claude.com/docs/en/mcp>).

## Version notes

- Sources: the Claude Code plugin reference and plugin marketplace docs at
  code.claude.com, and the Claude Code CHANGELOG, all read 2026-10-05.
- Plugin LSP servers predate 2.1.31 (the first changelog mention); the exact
  introduction version is not documented. `requestTimeout` needs 2.1.288 or
  later. This plugin sets neither. Minimum version: UNVERIFIED.
- Diagnostics were observed arriving on the model's next turn with Claude Code
  2.1.289, loaded with `--plugin-dir`.
- Current documentation lists `restartOnCrash` and `shutdownTimeout` as valid
  optional fields. The claim that older versions skip a whole server when they
  are set is UNVERIFIED; the fields are omitted to stay safe.
- The plugin version in `.claude-plugin/plugin.json` equals the
  `marigold-lsp` crate version; a test in the `tests` crate fails when they
  differ. Because `version` is set, installed users stay pinned to it until it
  changes (per the plugin manifest reference), so a plugin change reaches them
  with the next crate version, after they run `claude plugin update`
  (documented in the plugin CLI reference,
  <https://code.claude.com/docs/en/plugins/cli-reference>).
