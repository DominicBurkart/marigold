# Lean proofs

`MarigoldProofs/Generated.lean` is Aeneas output; do not edit it.
The other files are hand-written theorems about it.

<!-- markdownlint-disable MD013 -->

| File | Proves |
| --- | --- |
| `Cardinality.lean` | `falling_factorial_u64` (in `marigold-grammar/src/complexity.rs`) returns the falling factorial, or `None` only when it does not fit in a `u64`. |

<!-- markdownlint-enable MD013 -->

The analyzer itself uses the `BigUint` version. Tests, not these proofs, connect
the two.

## Check

Needs the toolchain in `lean-toolchain`.

```bash
lake build
```

Lake may try to download Mathlib's prebuilt files. If it cannot, it builds the
modules it needs from source, which takes about ten minutes.

## Regenerate

```bash
./generate.sh && git diff --exit-code MarigoldProofs/Generated.lean
```

A difference means the Rust changed and the proof must be checked again.
