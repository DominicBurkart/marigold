"""Trim a raw rustc .s to function blocks that matter, keeping it a faithful excerpt.

usage: trim.py RAW.s OUT.s [--budget BYTES] [--extras N] [--keep-substr SUBSTR ...]

Keeps: the header (up to the first function), every function block that has an instruction
located in a user file (`marigold_gen.rs` / `src/main.rs`) or whose symbol contains one of the
--keep-substr, and up to N more blocks, preferring those that touch the most distinct files and
are small. `.file` directives of dropped blocks are re-emitted right after the header so that
every kept `.loc` still resolves. Dropped: data sections, debug sections, other functions.
"""
import os, re, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "asmref"))
import asmref

DIRECTIVE_HEAD = re.compile(r"^\t\.(section|globl|hidden|type|p2align|prefalign|weak|private_extern|alt_entry|functype|text|balign)\b")


def blocks_of(lines, macho):
    starts = []
    for i, l in enumerate(lines):
        m = re.match(r"^([^\s.\"][^\s:]*|\"[^\"]*\"):\s*$", l)
        if not m:
            continue
        name = m.group(1)
        if name.startswith(".L") or (macho and (name.startswith("L") or name.startswith("l"))):
            continue
        if any(lines[j].lstrip().startswith(".cfi_startproc") or lines[j].lstrip().startswith(".loc") for j in range(i + 1, min(i + 14, len(lines)))) or any(
            lines[j].lstrip().startswith((".functype", "end_function")) for j in range(max(0, i - 2), min(i + 4, len(lines)))
        ):
            s = i
            while s > 0 and DIRECTIVE_HEAD.match(lines[s - 1]):
                s -= 1
            e = i
            while e < len(lines):
                t = lines[e].strip()
                if t.startswith(".cfi_endproc") or t == "end_function" or t.startswith(".seh_endproc"):
                    break
                e += 1
            starts.append((s, i, min(e, len(lines) - 1), name))
    out, last_end = [], -1
    for s, i, e, name in starts:
        if s <= last_end:
            continue
        out.append((s, i, e, name))
        last_end = e
    return out


def main():
    a = sys.argv[1:]
    raw, out = a[0], a[1]
    budget, extras, keep = 60000, 6, []
    k = 2
    while k < len(a):
        if a[k] == "--budget": budget = int(a[k + 1]); k += 2
        elif a[k] == "--extras": extras = int(a[k + 1]); k += 2
        elif a[k] == "--keep-substr": keep.append(a[k + 1]); k += 2
        else: raise SystemExit("bad arg " + a[k])
    text = open(raw, encoding="utf-8").read()
    lines = text.split("\n")
    if lines and lines[-1] == "": lines.pop()
    parsed = asmref.parse(text)
    macho = any(re.match(r"^[ \t]*(\.subsections_via_symbols|\.build_version)", l) for l in lines)
    blocks = blocks_of(lines, macho)
    user_files = {i for i, f in parsed["files"].items() if f["path"].endswith(("marigold_gen.rs", "src/main.rs", "/lib.rs", "marigold_fns.rs"))}
    rows_by_line = {r["line"]: r for r in parsed["rows"]}
    selected, rest = [], []
    for b in blocks:
        s, i, e, name = b
        touches_user = False
        files = set()
        for ln in range(s + 1, e + 2):
            r = rows_by_line.get(ln)
            if r and r["loc"]:
                files.add(r["loc"]["file"])
                if r["loc"]["file"] in user_files:
                    touches_user = True
        size = sum(len(x) + 1 for x in lines[s:e + 1])
        info = (touches_user or any(sub in name for sub in keep), len(files), size, name, b)
        (selected if info[0] else rest).append(info)
    rest.sort(key=lambda t: (-t[1], t[2], t[3]))
    total = sum(t[2] for t in selected)
    for t in rest[:extras * 3]:
        if len([x for x in selected if not x[0]]) >= extras: break
        if total + t[2] > budget: continue
        selected.append((False, t[1], t[2], t[3], t[4]))
        total += t[2]
    keep_blocks = sorted(selected, key=lambda t: t[4][0])
    first = blocks[0][0] if blocks else len(lines)
    header = lines[:first]
    kept_idx = set()
    for t in keep_blocks:
        s, i, e, name = t[4]
        kept_idx.update(range(s, e + 1))
    carried = []
    for ln, l in enumerate(lines):
        if ln < first or ln in kept_idx:
            continue
        if re.match(r"^\t\.(file|cv_file)\s", l) and not l.startswith('\t.file\t"'):
            carried.append(l)
    outl = list(header) + carried
    for t in keep_blocks:
        s, i, e, name = t[4]
        outl.extend(lines[s:e + 1])
        outl.append("")
    for _ in range(len(keep_blocks) + 1):
        p2 = asmref.parse("\n".join(outl) + "\n")
        raw_by_sym = {}
        for r in parsed["rows"]:
            if r["symbol"] is not None and r["loc"] is not None:
                raw_by_sym.setdefault(parsed["symbols"][r["symbol"]]["name"], []).append(r["loc"]["is_stmt"])
        fixed = False
        seen = set()
        for r in p2["rows"]:
            if r["symbol"] is None or r["loc"] is None:
                continue
            n = p2["symbols"][r["symbol"]]["name"]
            if n in seen:
                continue
            seen.add(n)
            want = raw_by_sym[n][0]
            if r["loc"]["is_stmt"] != want:
                ln = r["loc"]["loc_line"] - 1
                text_line = outl[ln]
                assert "is_stmt" not in text_line, text_line
                outl[ln] = text_line + " is_stmt %d" % int(want)
                fixed = True
                break
        if not fixed:
            break
    open(out, "w", encoding="utf-8", newline="").write("\n".join(outl) + "\n")
    # fidelity: per kept symbol, same (loc) sequence in raw and trimmed parses
    p2 = asmref.parse(open(out, encoding="utf-8").read())
    def seqs(p):
        d = {}
        for r in p["rows"]:
            if r["symbol"] is None: continue
            n = p["symbols"][r["symbol"]]["name"]
            l = r["loc"]
            key = None if l is None else (p["files"][l["file"]]["path"], l["line"], l["col"], l["is_stmt"], l["prologue_end"], l["epilogue_begin"], l["basic_block"], l["discriminator"], l["isa"])
            d.setdefault(n, []).append((r["text"], key))
        return d
    s1, s2 = seqs(parsed), seqs(p2)
    for n, v in s2.items():
        if s1[n] != v:
            for x,(p,q) in enumerate(zip(s1[n],v)):
                if p!=q: print("DIFF",n[:50],x,p,q); break
            else: print("LEN",len(s1[n]),len(v))
            raise SystemExit(1)
    print(f"{os.path.basename(out)}: {os.path.getsize(out)} bytes, {len(keep_blocks)} blocks, {len(p2['rows'])} rows, {len(carried)} carried .file")


main()
