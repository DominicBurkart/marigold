# Marigold

This project uses Marigold, a stream-processing language. Source files have the
`.marigold` extension.

After you create or edit any `.marigold` file, call the `marigold_check` tool
from the `marigold` MCP server on that file before you finish. Fix every error
it reports and call it again until it reports no errors. Fix every warning
(the only warning is `undefined-stream-variable` for a variable read before it
is declared, which is almost always a real mistake) even though the result
still says `ok: true`. Also read the information diagnostics:
`undefined-stream-variable` (an undeclared name), `undefined-fn` and
`undefined-struct` mean the name may be a Rust item in scope inside `m!()`, or
for a stream variable a Rust binding with a `get()` method. Ignore them only in
that case; otherwise they usually mean a typo, so fix them. The result reports
`error_count`, `warning_count` and `info_count`.

Error codes:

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
- `missing-capability`: reported only by `marigold check --target`; the program
  reads or writes files and the target has no file system.

`resolver-diagnostics-truncated` is information: more than 50 redeclaration or
undefined-name diagnostics were found, and only the first 50 of that kind are
reported. Fix those and check again.
