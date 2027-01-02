"""Measure where the instructions of assembly listings come from, with the independent composition.

usage:
  measure.py PROGRAMS_DIR ASM_DIR                 print one line per listing
  measure.py --json OUT.json PROGRAMS_DIR ASM_DIR write the totals that coverage.json holds

PROGRAMS_DIR holds the programs and their frozen emit documents (PNN_x.emit.json, as in
marigold-grammar/tests/fixtures/asm/programs); ASM_DIR holds NAME.CONFIG.s listings of
PROGRAMS_DIR/NAME.mg. No marigold binary is needed.

coverage.json are the totals of the UNTRIMMED listings: the files of the repository are
excerpts (trim.py) and would give totals that are too small. The untrimmed ones are what
`build_fixtures.py OUTDIR --configs release,debug,aarch64,i686,armv7,macho` writes to OUTDIR
before they are trimmed, so regenerate like this:

  build_fixtures.py RAW --configs release,debug,aarch64,i686,armv7,macho   (see its docstring)
  measure.py --json ../../marigold-grammar/tests/fixtures/asm/coverage.json \\
      ../../marigold-grammar/tests/fixtures/asm/programs RAW

Only the listings that have a composition oracle (compose/*.json) belong in it.
"""
import json, os, sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import asmref, compose

KEYS = {"mapped": "mapped", "glue": "glue", "line": "line", "invalid": "invalid", "wrapper": "wrapper",
        "library": "foreign", "compiler": "compiler", "noloc": "noloc"}


def measure(programs, asm_path):
    name = os.path.basename(asm_path)[:-2]
    emit = json.load(open(os.path.join(programs, name.split(".")[0] + ".emit.json"), encoding="utf-8"))
    parsed = asmref.parse(open(asm_path, encoding="utf-8").read())
    res = compose.compose(parsed, emit, lambda p: p.endswith("src/marigold_gen.rs"), lambda p: p.endswith("src/main.rs"))
    return name, parsed, emit, res


def listings(programs, asm_dir):
    for f in sorted(os.listdir(asm_dir)):
        if f.endswith(".s") and not f.startswith(("standalone", "clang")) and os.path.exists(os.path.join(programs, f.split(".")[0] + ".emit.json")):
            yield measure(programs, os.path.join(asm_dir, f))


if __name__ == "__main__":
    args = sys.argv[1:]
    out = None
    if args[:1] == ["--json"]:
        out, args = args[1], args[2:]
    programs, asm_dir = args
    doc = {}
    for name, parsed, emit, res in listings(programs, asm_dir):
        n = len(parsed["rows"])
        b = res["buckets"]
        if out:
            doc[name] = {k: b[v] for k, v in KEYS.items()}
            doc[name]["total"] = n
            continue
        kinds = {}
        for seg, c in res["exclusive"].items():
            kinds[emit["segments"][seg]["kind"]] = kinds.get(emit["segments"][seg]["kind"], 0) + c
        print(name, n, {k: v for k, v in b.items() if v}, "mapped%%=%.2f" % (100 * b["mapped"] / n), kinds)
    if out:
        with open(out, "w", encoding="utf-8", newline="") as fh:
            json.dump(doc, fh, sort_keys=True, indent=1)
