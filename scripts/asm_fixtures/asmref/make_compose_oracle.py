"""usage: make_compose_oracle.py MARIGOLD_BIN PROGRAMS_DIR ASM_DIR OUT_DIR
For every fixture NAME.CONFIG.s whose program PNN_x.mg exists, write OUT_DIR/NAME.CONFIG.json
with the per-row class string and segment indexes from the independent composition."""
import json, os, subprocess, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import asmref, compose

CH = {"mapped": "m", "glue": "g", "line": "l", "invalid": "i", "wrapper": "w", "foreign": "f", "compiler": "c", "noloc": "n", "unknown_file": "u", "outside": "o"}

def main(mg, progs, asmdir, out):
    os.makedirs(out, exist_ok=True)
    cache = {}
    for f in sorted(os.listdir(asmdir)):
        if not f.endswith(".s") or f.startswith("standalone"):
            continue
        name = f[:-2]
        prog = name.split(".")[0] + ".mg"
        if prog not in cache:
            cache[prog] = json.loads(subprocess.run([mg, "emit", "--format", "json", os.path.join(progs, prog)], capture_output=True, text=True, check=True).stdout)
        emit = cache[prog]
        parsed = asmref.parse(open(os.path.join(asmdir, f), encoding="utf-8").read())
        res = compose.compose(parsed, emit, lambda p: p == "/work/proj/src/marigold_gen.rs", lambda p: p == "/work/proj/src/main.rs")
        classes = "".join(CH[b] for b, _ in res["per_row"])
        segs = {i: s for i, (b, s) in enumerate(res["per_row"]) if b == "mapped"}
        doc = dict(program=prog, classes=classes, segments={str(k): v for k, v in segs.items()}, counts=res["buckets"],
                   exclusive={str(k): v for k, v in sorted(res["exclusive"].items())}, inclusive={str(k): v for k, v in sorted(res["inclusive"].items())})
        json.dump(doc, open(os.path.join(out, name + ".json"), "w"), separators=(",", ":"))
        print(name, res["buckets"]["mapped"], len(classes))

main(*sys.argv[1:5])
