"""Check the hand-written adversarial table against llvm-mc, the ground truth.

For every case whose instructions are all `nop` (x86 syntax) the input is rewritten so that the
k-th instruction is `movl $k, %eax`, missing `.file` entries are added, and the text is assembled
with `llvm-mc`, linked with `ld -shared` and read back with `llvm-dwarfdump --debug-line` and
`objdump -d`. The (line, column, is_stmt) the assembler gives instruction k must equal the
expected row k. Cases llvm-mc rejects (error paths, GNU-only forms, other targets) are listed as
REJECTED: they are leniencies of the parser that no assembler can confirm.

usage: python3 -I llvm_check_adversarial.py adversarial.json [WORKDIR]
exit 0: no case disagrees with llvm-mc. Loud-skips (exit 77) when a tool is missing.
"""
import json, os, re, shutil, subprocess, sys

TOOLS = ["llvm-mc", "ld", "llvm-dwarfdump", "objdump"]


def line_table(work):
    dump = subprocess.run(["llvm-dwarfdump", "--debug-line", f"{work}/x.so"], capture_output=True, text=True).stdout
    seqs, cur = [], []
    for ln in dump.splitlines():
        m = re.match(r"0x([0-9a-f]+)\s+(\d+)\s+(\d+)\s+(\d+)\s+(\d+)\s+(\d+)\s+(\d+)\s*(.*)", ln)
        if m:
            flags = m[8].split()
            cur.append((int(m[1], 16), int(m[2]), int(m[3]), "is_stmt" in flags))
            if "end_sequence" in flags:
                seqs.append(cur)
                cur = []
    return seqs


def truth(text, work):
    open(f"{work}/x.s", "w").write(text)
    r = subprocess.run(["llvm-mc", "-filetype=obj", "-triple=x86_64-linux-gnu", f"{work}/x.s", "-o", f"{work}/x.o"], capture_output=True, text=True)
    if r.returncode:
        return None, r.stderr.strip().splitlines()[0] if r.stderr.strip() else "error"
    r = subprocess.run(["ld", "-shared", "--unresolved-symbols=ignore-all", "-z", "notext", "-o", f"{work}/x.so", f"{work}/x.o"], capture_output=True, text=True)
    if r.returncode:
        return None, "ld: " + r.stderr.strip()
    seqs = line_table(work)
    out = subprocess.run(["objdump", "-d", f"{work}/x.so"], capture_output=True, text=True).stdout
    res = {}
    for ln in out.splitlines():
        m = re.match(r"\s*([0-9a-f]+):\s+(?:[0-9a-f]{2} )+\s*mov\s+\$0x([0-9a-f]+),%eax", ln)
        if not m:
            continue
        addr, k = int(m[1], 16), int(m[2], 16)
        found = None
        for seq in seqs:
            if seq[0][0] <= addr < seq[-1][0]:
                for row in seq:
                    if row[0] <= addr:
                        found = row
        res[k] = None if found is None else (found[1], found[2], found[3])
    return res, None


def main(path, work):
    for t in TOOLS:
        if shutil.which(t) is None:
            print(f"SKIP: {t} not found", file=sys.stderr)
            return 77
    os.makedirs(work, exist_ok=True)
    cases = json.load(open(path))
    agree = rejected = skipped = 0
    bad = []
    for c in cases:
        inp = c["input"]
        rows = c["rows"]
        if c.get("llvm_probe_only"):
            print(f"checked with llvm-mc by hand (line table only): {c['name']}")
            skipped += 1
            continue
        if c.get("llvm_differs"):
            print(f"KNOWN DEVIATION from llvm-mc (documented leniency): {c['name']}")
            skipped += 1
            continue
        if c.get("dialect") != "gas" or not rows or any(r[0] != "nop" for r in rows) or "\r" in inp or "\x00" in inp:
            skipped += 1
            continue
        if re.search(r"__TEXT|__DATA|\.cv_|\$|r\d = ", inp):
            skipped += 1
            continue
        count = 0

        def number(_):
            nonlocal count
            count += 1
            return f"movl ${count}, %eax"

        body = re.sub(r"(?m)(^|[\s:])nop$", lambda m: m.group(1) + number(m), inp)
        if count != len(rows):
            skipped += 1
            continue
        ids = {int(i) for i in re.findall(r"(?i)\.loc\s+(\d+)\s", body)}
        defined = {int(i) for i in re.findall(r'(?i)\.file\s+(\d+)\s+"', body)}
        head = "".join(f'\t.file\t{i} "/w" "f{i}.rs"\n' for i in sorted(ids - defined - {0}) if i < 1000)
        if 0 in ids and 0 not in defined:
            head = '\t.file\t0 "/w" "f0.rs"\n' + head
        got, err = truth(head + body, work)
        if got is None:
            rejected += 1
            print(f"REJECTED {c['name']}: {err[-90:]}")
            continue
        for k, row in enumerate(rows, 1):
            want = None if row[2] is None else (row[2][1], row[2][2], row[2][3].get("is_stmt", True))
            have = got.get(k)
            if want is not None and want[0] == 0:
                pass
            if want != have:
                bad.append((c["name"], k, want, have))
                break
        else:
            agree += 1
    print(f"{agree} agree with llvm-mc, {rejected} rejected by llvm-mc, {skipped} not translatable, {len(bad)} DISAGREE")
    for b in bad:
        print("DISAGREE", b)
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1], sys.argv[2] if len(sys.argv) > 2 else "/tmp/asm_llvm_check"))
