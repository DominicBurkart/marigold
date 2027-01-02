#!/usr/bin/env bash
# Regenerate MarigoldProofs/Generated.lean from the Rust source.
# Needs `charon` and `aeneas` on PATH, at the Aeneas revision in lakefile.toml.
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT

(cd "$here/../../../marigold-grammar" &&
    charon cargo --preset=aeneas \
        --start-from crate::complexity::falling_factorial_u64 \
        --dest-file "$out/generated.llbc")
aeneas -backend lean "$out/generated.llbc" -dest "$out/lean"
cp "$out"/lean/*.lean "$here/MarigoldProofs/Generated.lean"
