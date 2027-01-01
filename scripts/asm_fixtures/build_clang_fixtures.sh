#!/bin/sh
# Regenerate the clang-produced fixtures (marigold-grammar/tests/fixtures/asm/clang.*.s).
#
# usage: build_clang_fixtures.sh OUTDIR
#
# The source is clang/ex.c, compiled from a directory with a space in its name so that the
# `.file 0` entry has a quoted directory. The scratch path is rewritten to /work/clangfx.
# Recorded with Ubuntu clang version 18.1.3 (1ubuntu1) from a longer scratch directory, then
# rewritten with sed. Re-running gives the same instructions, .file and .loc lines but not the
# same bytes: the string-table offsets and comment alignment in the debug_str comments follow
# the length of the scratch path. The committed files are therefore frozen test inputs, not
# build outputs; the oracle JSON next to them was made from the committed text.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
out=${1:?usage: build_clang_fixtures.sh OUTDIR}
work=$(mktemp -d)
mkdir -p "$work/dir with space" "$out"
cp "$here/clang/ex.c" "$work/dir with space/ex.c"
for target in x86_64-linux-gnu aarch64-linux-gnu armv7-linux-gnueabihf riscv64-linux-gnu mips-linux-gnu \
    wasm32 bpf x86_64-apple-darwin arm64-apple-darwin i686-windows-gnu; do
  (cd "$work" && clang --target=$target -O2 -gdwarf-5 -fno-unwind-tables -fno-asynchronous-unwind-tables \
    -S "dir with space/ex.c" -o "$out/clang.$target.s")
  sed -i "s|$work|/work/clangfx|" "$out/clang.$target.s"
done
