"""Cross-check asmref's per-instruction locations against the line table llvm-mc builds, for a
non-x86 target (BPF, MIPS, AArch64, ...), using llvm-objdump to list the instructions (BPF addresses are printed as decimal 8-byte slot numbers).
Not for x86: alignment padding makes objdump list more instructions than the listing has (xcheck.py
handles x86).

usage: python3 -I xcheck_target.py FILE.s TRIPLE
exit 0: instruction k of the listing has the (line, column) of the line-table row in force at its
address, for every k; and the number of instructions agrees. Loud-skips (exit 77) without tools.
"""
import os, re, shutil, subprocess, sys, tempfile
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import asmref

TOOLS = ["llvm-mc", "llvm-dwarfdump", "llvm-objdump"]


def main(path, triple):
    for t in TOOLS:
        if shutil.which(t) is None:
            print(f"SKIP: {t} not found", file=sys.stderr)
            return 77
    text = open(path, encoding="utf-8", errors="replace").read()
    with tempfile.TemporaryDirectory() as work:
        open(f"{work}/x.s", "w").write(text)
        subprocess.run(["llvm-mc", "-filetype=obj", f"-triple={triple}", f"{work}/x.s", "-o", f"{work}/x.o"], check=True)
        dump = subprocess.run(["llvm-dwarfdump", "--debug-line", f"{work}/x.o"], check=True, capture_output=True, text=True).stdout
        seqs, cur = [], []
        for ln in dump.splitlines():
            m = re.match(r"0x([0-9a-f]+)\s+(\d+)\s+(\d+)\s+\d+\s+\d+\s+\d+\s+\d+\s*(.*)", ln)
            if m:
                cur.append((int(m[1], 16), int(m[2]), int(m[3])))
                if "end_sequence" in m[4]:
                    seqs.append(cur)
                    cur = []
        dis = subprocess.run(["llvm-objdump", "-d", "--no-show-raw-insn", f"{work}/x.o"], check=True, capture_output=True, text=True).stdout
        unit = 8 if triple.startswith("bpf") else 1
        sections = []
        for l in dis.splitlines():
            if l.startswith("Disassembly of section"):
                sections.append([])
                continue
            m = re.match(r"\s*([0-9a-f]+):\s+\S", l)
            if m and sections:
                sections[-1].append(unit * int(m[1], 10 if unit == 8 else 16))
    sections = [s for s in sections if s]
    if len(sections) != len(seqs):
        print(f"INCONCLUSIVE: {len(sections)} sections with code, {len(seqs)} line-table sequences")
        return 1
    addrs, tables = [], []
    for sec, seq in zip(sections, seqs):
        addrs += sec
        tables += [seq] * len(sec)
    rows = asmref.parse(text)["rows"]
    if len(rows) != len(addrs):
        print(f"DISAGREE: {len(rows)} rows, {len(addrs)} instructions in the object")
        return 1
    bad = 0
    for k, (row, addr, table) in enumerate(zip(rows, addrs, tables)):
        have = None
        for a, line, col in table:
            if a <= addr:
                have = (line, col)
        want = None if row["loc"] is None else (row["loc"]["line"], row["loc"]["col"])
        if want != have:
            bad += 1
            print(f"DISAGREE row {k} (asm line {row['line']}): parser {want}, llvm-mc {have}")
    print(f"{len(rows)} rows, {bad} disagree")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1], sys.argv[2]))
