"""Cross-check asmref's per-instruction locations against the DWARF line table that LLVM's
assembler builds from the same .s (llvm-mc + ld + llvm-dwarfdump + objdump). x86_64 ELF only.

usage: python3 -I xcheck.py FILE.s WORKDIR
FILE.s must be a RAW rustc output: the trimmed fixtures in the repository dropped the data sections
the functions refer to and cannot be assembled.
exit 0: every comparable symbol agrees; prints a summary. Loud-skips (exit 77) when a tool is missing.
"""
import os, re, shutil, subprocess, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import asmref

TOOLS = ["llvm-mc", "ld", "llvm-dwarfdump", "objdump"]


def main(s_path, work):
    for t in TOOLS:
        if shutil.which(t) is None:
            print(f"SKIP: {t} not found", file=sys.stderr)
            return 77
    os.makedirs(work, exist_ok=True)
    text = open(s_path, encoding="utf-8", errors="replace").read()
    clean = "\n".join(l for l in text.split("\n") if not l.lstrip().startswith(".prefalign"))
    open(f"{work}/x.s", "w").write(clean)
    subprocess.run(["llvm-mc", "-filetype=obj", "-triple=x86_64-unknown-linux-gnu", f"{work}/x.s", "-o", f"{work}/x.o"], check=True)
    subprocess.run(["ld", "-shared", "-o", f"{work}/x.so", f"{work}/x.o", "--unresolved-symbols=ignore-all", "-z", "notext"], check=True)
    dump = subprocess.run(["llvm-dwarfdump", "--debug-line", f"{work}/x.so"], check=True, capture_output=True, text=True).stdout
    dirs, fnames = {}, {}
    cur = None
    seqs = []  # list of (addr,line,col,file,is_stmt,end)
    for l in dump.split("\n"):
        m = re.match(r'include_directories\[\s*(\d+)\] = "(.*)"', l)
        if m: dirs[int(m.group(1))] = m.group(2)
        m = re.match(r'file_names\[\s*(\d+)\]:', l)
        if m: cur = int(m.group(1)); fnames[cur] = {}
        m = re.match(r'\s+name: "(.*)"', l)
        if m and cur is not None: fnames[cur]["name"] = m.group(1)
        m = re.match(r'\s+dir_index: (\d+)', l)
        if m and cur is not None: fnames[cur]["dir"] = int(m.group(1))
        m = re.match(r'0x([0-9a-f]+)\s+(\d+)\s+(\d+)\s+(\d+)\s+\d+\s+\d+\s+\d+\s*(.*)$', l)
        if m:
            fl = m.group(5)
            seqs.append((int(m.group(1), 16), int(m.group(2)), int(m.group(3)), int(m.group(4)), "is_stmt" in fl, "end_sequence" in fl))
    def fpath(i):
        f = fnames[i]
        d = dirs.get(f.get("dir", 0))
        return asmref.join_path(d, f["name"]) if d else f["name"]
    rows_by_addr = []
    i = 0
    while i < len(seqs):
        j = i
        while not seqs[j][5]:
            j += 1
        rows_by_addr.append(seqs[i:j + 1])
        i = j + 1
    import bisect
    starts = sorted((s[0][0], s) for s in rows_by_addr)
    keys = [k for k, _ in starts]
    def lookup(a):
        k = bisect.bisect_right(keys, a) - 1
        if k < 0: return None
        seq = starts[k][1]
        if a >= seq[-1][0]: return None
        best = None
        for r in seq[:-1]:
            if r[0] <= a: best = r
            else: break
        return best
    dis = subprocess.run(["objdump", "-d", "--no-show-raw-insn", f"{work}/x.so"], check=True, capture_output=True, text=True).stdout
    insns = {}
    sym = None
    for l in dis.split("\n"):
        m = re.match(r'^[0-9a-f]+ <(.*)>:$', l)
        if m: sym = m.group(1); continue
        m = re.match(r'^\s+([0-9a-f]+):\t(.*)$', l)
        if m and sym:
            insns.setdefault(sym, []).append((int(m.group(1), 16), m.group(2).strip()))
    ref = asmref.parse(open(s_path, encoding="utf-8", errors="replace").read())
    by_sym = {}
    for r in ref["rows"]:
        if r["symbol"] is None: continue
        by_sym.setdefault(ref["symbols"][r["symbol"]]["name"], []).append(r)
    NOP = re.compile(r"^((data16|cs|ds|es|ss|fs|gs|rep)\s+)*(nop\w*|xchg\s+%ax,\s*%ax)(\s|$)")
    def isnop(t): return NOP.match(t) is not None
    compared = skipped = mism = rows_cmp = 0
    problems = []
    for name, rs in by_sym.items():
        if name not in insns:
            skipped += 1; continue
        a = [r for r in rs if not isnop(r["text"])]
        b = [x for x in insns[name] if not isnop(x[1])]
        if len(a) != len(b):
            skipped += 1; continue
        compared += 1
        for r, (addr, _) in zip(a, b):
            row = lookup(addr)
            want = None if r["loc"] is None else (ref["files"][r["loc"]["file"]]["path"], r["loc"]["line"], r["loc"]["col"], r["loc"]["is_stmt"])
            got = None if row is None else (fpath(row[3]), row[1], row[2], row[4])
            rows_cmp += 1
            if want != got and not (want and want[1] == 0 and (got is None or got[1] == 0)):
                mism += 1
                if len(problems) < 10: problems.append((name[:40], r["line"], want, got))
    print(f"symbols compared={compared} skipped={skipped} rows={rows_cmp} mismatches={mism}")
    for p in problems: print("MISMATCH", p)
    return 0 if mism == 0 and compared > 0 else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1], sys.argv[2]))
