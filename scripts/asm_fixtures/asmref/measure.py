import sys, json, subprocess, os
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import asmref, compose
MG = os.environ["MARIGOLD"]
def run(prog, s):
    emit = json.loads(subprocess.run([MG, "emit", "--format", "json", prog], capture_output=True, text=True, check=True).stdout)
    parsed = asmref.parse(open(s, encoding="utf-8").read())
    res = compose.compose(parsed, emit, lambda p: p.endswith("src/marigold_gen.rs"), lambda p: p.endswith("src/main.rs"))
    return parsed, emit, res
if __name__ == "__main__":
    for prog, s in zip(sys.argv[1::2], sys.argv[2::2]):
        parsed, emit, res = run(prog, s)
        n = len(parsed["rows"]); b = res["buckets"]
        kinds = {}
        for seg, c in res["exclusive"].items():
            kinds[emit["segments"][seg]["kind"]] = kinds.get(emit["segments"][seg]["kind"], 0) + c
        print(os.path.basename(prog), n, {k: v for k, v in b.items() if v}, "mapped%%=%.2f" % (100 * b["mapped"] / n), kinds)
