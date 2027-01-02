"""Independent composition oracle: asm rows -> generated (file,line,col bytes) -> innermost segment.

compose(parse_result, emit_json, is_generated(path)->bool) -> dict:
  buckets: counts of rows by bucket name (conservation: they sum to len(rows))
  per_row: [ (bucket, segment_index|None) ]
  exclusive: {segment_index: n}, inclusive: {segment_index: n}
Buckets: mapped | glue (in generated file, no segment) | wrapper (other file of the user crate)
         | foreign (library / other crates) | compiler (line 0) | noloc | unknown_file | outside (line past eof)
"""
import bisect


def line_starts(rust_bytes):
    starts = [0]
    for i, b in enumerate(rust_bytes):
        if b == 10:
            starts.append(i + 1)
    return starts


def compose(parsed, emit, is_generated, is_user_crate=lambda p: False):
    rust = emit["rust"].encode("utf-8")
    ls = line_starts(rust)
    segs = emit["segments"]
    n_lines = len(ls) if not rust.endswith(b"\n") else len(ls) - 1
    buckets = {k: 0 for k in ("mapped", "glue", "line", "invalid", "wrapper", "foreign", "compiler", "noloc", "unknown_file", "outside")}
    per_row = []
    excl, incl = {}, {}

    def innermost(off):
        best = None
        for i, s in enumerate(segs):
            g = s["generated"]
            if g["start"] <= off < g["end"]:
                if best is None:
                    best = i
                else:
                    bg = segs[best]["generated"]
                    if (g["end"] - g["start"]) < (bg["end"] - bg["start"]) or (
                        (g["end"] - g["start"]) == (bg["end"] - bg["start"]) and i > best
                    ):
                        best = i
        return best

    def line_classes(line):
        a = ls[line - 1]
        b = ls[line] - 1 if line < len(ls) else len(rust)
        return a, b

    for row in parsed["rows"]:
        loc = row["loc"]
        if loc is None:
            buckets["noloc"] += 1; per_row.append(("noloc", None)); continue
        f = parsed["files"].get(loc["file"])
        if f is None:
            buckets["unknown_file"] += 1; per_row.append(("unknown_file", None)); continue
        if loc["line"] == 0:
            buckets["compiler"] += 1; per_row.append(("compiler", None)); continue
        if not is_generated(f["path"]):
            b = "wrapper" if is_user_crate(f["path"]) else "foreign"
            buckets[b] += 1; per_row.append((b, None)); continue
        if loc["line"] > n_lines:
            buckets["outside"] += 1; per_row.append(("outside", None)); continue
        a, b = line_classes(loc["line"])
        if loc["col"] == 0:
            buckets["line"] += 1
            per_row.append(("line", None))
            continue
        off = a + loc["col"] - 1
        if loc["col"] - 1 > b - a or (off < len(rust) and 0x80 <= rust[off] < 0xC0):
            buckets["invalid"] += 1; per_row.append(("invalid", None)); continue
        seg = innermost(off) if off < len(rust) else None
        if seg is None and off > 0:
            seg = innermost(off - 1)
        if seg is None:
            buckets["glue"] += 1; per_row.append(("glue", None)); continue
        buckets["mapped"] += 1
        per_row.append(("mapped", seg))
        excl[seg] = excl.get(seg, 0) + 1
        k = seg
        while k is not None:
            incl[k] = incl.get(k, 0) + 1
            k = segs[k]["parent"]
    return {"buckets": buckets, "per_row": per_row, "exclusive": excl, "inclusive": incl}
