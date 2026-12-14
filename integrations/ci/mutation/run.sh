#!/usr/bin/env bash
set -uo pipefail

HERE=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
HARNESS=${1:?usage: run.sh claude|codex|opencode}
STATUS=0

case "$HARNESS" in
  claude)
    EXPECTED=(
      "Defined in hello_world" "No definition found"
      "cardinality: 7" "No hover information available"
      '"definition":' "nothing found"
      '"cardinality":"7"' "nothing found"
    )
    ;;
  codex)
    EXPECTED=(
      '"definition":' "nothing found"
      '"cardinality":"7"' "nothing found"
    )
    ;;
  opencode)
    if [ "${OPENCODE_MARIGOLD_MCP:-0}" = 1 ]; then
      EXPECTED=(
        "hello_world.marigold:2:1: definition" "nothing found"
        "2:1: x: analyzer estimate" "nothing found"
      )
    else
      EXPECTED=(
        '"uri": "file:' "No results found for goToDefinition"
        "cardinality: 7" "null"
      )
    fi
    ;;
  *)
    echo "unknown harness $HARNESS" >&2
    exit 2
    ;;
esac

OUTPUT=$(MARIGOLD_LSP_BIN="$HERE/empty-server.mjs" bash "$HERE/../$HARNESS/run.sh" 2>&1)
printf '%s\n' "$OUTPUT"

echo
echo "=== mutation check ($HARNESS) ==="
for ((i = 0; i < ${#EXPECTED[@]}; i += 2)); do
  needle=${EXPECTED[i]}
  answer=${EXPECTED[i + 1]}
  failure=$(grep -m1 -A4 -F "FAIL: no request after turn 3 contains \"$needle" <<<"$OUTPUT")
  if grep -qF "$answer" <<<"$failure"; then
    echo "PASS  rejected \"$answer\": $needle"
  else
    echo "FAIL  not rejected, or the server never answered: $needle"
    STATUS=1
  fi
done
exit "$STATUS"
