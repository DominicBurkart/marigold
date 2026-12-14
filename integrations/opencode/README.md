# Marigold LSP config for opencode

This optional snippet registers `marigold-lsp` as a custom language server in
opencode. Marigold itself never needs it.

## Prerequisites

- The `marigold-lsp` binary on your `PATH`. Build it from this repository with
  `cargo install --path marigold-lsp`.

## Install

Merge the `lsp` block from `opencode.json` in this directory into your
project's `opencode.json` (or your global opencode config):

```json
{
  "lsp": {
    "marigold": {
      "command": ["marigold-lsp"],
      "extensions": [".marigold"]
    }
  }
}
```

opencode starts the server the first time it touches a file whose extension
matches.

Then copy the contents of `AGENTS.md` into your project's `AGENTS.md` (or
your global opencode `AGENTS.md`). opencode 1.19.3 loads `AGENTS.md` from the
project directory (verified in an isolated container). The text tells the
agent that opencode reports only errors, so it must check by hand for the
warnings and information it never sees.

## Go-to-definition and hover

opencode 1.19.3 does not offer the model a navigation tool by default: with
the `lsp` block above and `bash` and `webfetch` denied by permission, the tool
list was `edit`, `glob`, `grep`, `read`, `skill`, `task`, `todowrite` and
`write`. There are two ways to get one.

Start opencode with `OPENCODE_EXPERIMENTAL_LSP_TOOL=true` to add its
experimental `lsp` tool:

```bash
OPENCODE_EXPERIMENTAL_LSP_TOOL=true opencode
```

With a scripted model in the container harness, `goToDefinition` returned the
declaration's location and `hover` returned the signature with cardinality,
time and space. The flag is experimental in opencode and may change.

Or register the MCP server next to the `lsp` block:

```json
{
  "mcp": {
    "marigold": {
      "type": "local",
      "command": ["marigold-lsp", "mcp"],
      "enabled": true
    }
  }
}
```

The model then has `marigold_marigold_definition` and
`marigold_marigold_complexity`, both verified the same way. The MCP server has
no hover tool.

Whether a real model chooses to call any of these: UNVERIFIED.

## Binary not on the PATH

Use an absolute path as the first element of `command`:

```json
{
  "lsp": {
    "marigold": {
      "command": ["/home/you/.cargo/bin/marigold-lsp"],
      "extensions": [".marigold"]
    }
  }
}
```

## Windows

UNVERIFIED: this integration was not tested on Windows. Build with
`cargo install --path marigold-lsp` and, if the bare command is not found, use
the full path to `marigold-lsp.exe` in `command`, with escaped backslashes or
forward slashes.

## Uninstall

Delete the `lsp.marigold` block from your `opencode.json` and remove the text
you copied from `AGENTS.md`.

## Schema

Each entry under `lsp` accepts these keys, per the opencode docs:

- `command`: array of strings, the command that starts the server.
- `extensions`: array of strings, the file extensions the server handles.
- `env`: object of environment variables for the server process.
- `initialization`: object sent as the LSP initialization options.
- `disabled`: boolean, set to true to turn the server off.

## Verify

Ask the agent to write a `.marigold` file that uses an undeclared enum. On
opencode 1.19.3, with a scripted model writing the file through the `write`
tool, the tool result read `Wrote file successfully.` followed by
`LSP errors detected in this file, please fix:` and a `<diagnostics>` block
with an entry such as `ERROR [1:7] range(Colour): 'Colour' is not a declared
enum...`. The `edit` tool behaved the same way.

Only error diagnostics reached the model. Information (`undefined-fn`) and
warning (a variable read before it is declared) diagnostics were not shown,
even when mixed with an error in the same file, and the diagnostic code was
never shown, only the message. `opencode debug lsp diagnostics <file>` shows
what the server reports.

## Warnings and information

Because opencode does not show warnings or information to the model, have the
agent run the `marigold check` CLI on the file for those. It needs the CLI
built with the `cli` feature: `cargo install marigold -F cli`. Alternatively
register the MCP server (see Go-to-definition and hover): its
`marigold_marigold_check` tool returned warnings and information to the model
on opencode 1.19.3.

## Version notes

- Source: opencode LSP docs at opencode.ai/docs/lsp, read 2026-10-05.
- With opencode 1.19.3 in an isolated container and a scripted model, a
  `write` of a `.marigold` file returned only error-severity diagnostics to the
  model (see Verify), and so did an `edit`. Behaviour with real models:
  UNVERIFIED.
- The `lsp.marigold` snippet was checked with opencode 1.3.17 under isolated
  XDG directories: the server starts and reported `undefined-fn` with
  severity 2 (warning). That observation was made before the severity change;
  `undefined-fn` is now severity 3 (information) and has not been re-run on
  1.3.17.
- Minimum opencode version: UNVERIFIED.
