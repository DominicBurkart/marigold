"""Check asmref against the hand-authored adversarial table (the Rust test reads the same file)."""
import json, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import asmref

def check(case):
    p = asmref.parse(case["input"])
    errs = []
    got_rows = []
    for r in p["rows"]:
        l = r["loc"]
        loc = None
        if l:
            fl = {}
            if not l["is_stmt"]: fl["is_stmt"] = False
            for k in ("prologue_end", "epilogue_begin", "basic_block"):
                if l[k]: fl[k] = True
            if l["discriminator"]: fl["discriminator"] = l["discriminator"]
            if l["isa"]: fl["isa"] = l["isa"]
            loc = [l["file"], l["line"], l["col"], fl]
        got_rows.append([r["text"], None if r["symbol"] is None else p["symbols"][r["symbol"]]["name"], loc])
    if got_rows != case["rows"]:
        errs.append(f"rows\n  got  {got_rows}\n  want {case['rows']}")
    files = {str(k): [v["path"], v["md5"]] for k, v in p["files"].items()}
    if files != case["files"]:
        errs.append(f"files got {files} want {case['files']}")
    if [s["name"] for s in p["symbols"]] != case["symbols"] and case["symbols"] != [] or (case["symbols"] == [] and p["symbols"] and False):
        errs.append(f"symbols got {[s['name'] for s in p['symbols']]} want {case['symbols']}")
    for k, v in case["stats"].items():
        if k == "notes_total":
            continue
        if p["stats"].get(k) != v:
            errs.append(f"stats[{k}] got {p['stats'].get(k)} want {v}")
    if "notes" in case:
        got_notes = [k for k, _ in p["notes"]]
        if got_notes != case["notes"]:
            errs.append(f"notes got {got_notes} want {case['notes']}")
    if "note_lines" in case:
        got_lines = [l for _, l in p["notes"]]
        if got_lines != case["note_lines"]:
            errs.append(f"note_lines got {got_lines} want {case['note_lines']}")
    for k, v in case.get("symbol_rows", {}).items():
        sym = [s for s in p["symbols"] if s["name"] == k][0]
        if [sym.get("first_row"), sym.get("last_row")] != v:
            errs.append(f"symbol_rows[{k}] got {[sym.get('first_row'), sym.get('last_row')]} want {v}")
    dialect = "code_view" if p["stats"]["cv"] else "gas"
    if dialect != case["dialect"]:
        errs.append(f"dialect {dialect}")
    return errs

if __name__ == "__main__":
    cases = json.load(open(sys.argv[1]))
    bad = 0
    for c in cases:
        e = check(c)
        if e:
            bad += 1
            print("FAIL", c["name"]); [print("  ", x) for x in e]
    print(len(cases) - bad, "ok,", bad, "failed")
    sys.exit(1 if bad else 0)
