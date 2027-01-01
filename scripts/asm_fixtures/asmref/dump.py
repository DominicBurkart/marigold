"""Canonical JSON of asmref.parse for a .s file (the oracle the Rust tests compare with).

usage: python3 -I dump.py FILE.s > FILE.oracle.json
Row layout: [asm_line, symbol_index_or_-1, loc_or_null], loc = [file, line, col, is_stmt,
prologue_end, epilogue_begin, basic_block, discriminator, isa, directive_line].
"""
import json, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import asmref


def canon(parsed, full=True):
    rows = []
    for r in parsed["rows"]:
        l = r["loc"]
        loc = None if l is None else [l["file"], l["line"], l["col"], int(l["is_stmt"]), int(l["prologue_end"]),
                                      int(l["epilogue_begin"]), int(l["basic_block"]), l["discriminator"], l["isa"], l["loc_line"]]
        rows.append([r["line"], -1 if r["symbol"] is None else r["symbol"], loc])
    st = parsed["stats"]
    canon_rows = json.dumps(rows, separators=(",", ":")).encode()
    h = 0xCBF29CE484222325
    for b in canon_rows:
        h = ((h ^ b) * 0x100000001B3) & 0xFFFFFFFFFFFFFFFF
    return {
        "rows_fnv64": "%016x" % h,
        "rows_count": len(rows),
        "files": [dict(id=k, dir=v["dir"], name=v["name"], path=v["path"], md5=v["md5"]) for k, v in sorted(parsed["files"].items())],
        "symbols": [[s["name"], s["line"], s.get("first_row"), s.get("last_row")] for s in parsed["symbols"]],
        "rows": rows if full else None,
        "stats": {k: st[k] for k in ("lines", "instructions", "locs", "bad_locs", "bad_files", "conflicting_files", "unrecognized_lines")},
        "dialect": "code_view" if st["cv"] else "gas",
    }


if __name__ == "__main__":
    text = open(sys.argv[1], "rb").read().decode("utf-8", errors="replace")
    json.dump(canon(asmref.parse(text), full="--compact" not in sys.argv), sys.stdout, separators=(",", ":"), ensure_ascii=False)
