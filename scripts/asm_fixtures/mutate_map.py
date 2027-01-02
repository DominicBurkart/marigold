"""Mutation harness for marigold-grammar/src/asm_map.rs (slice 2 of T8), like mutate.py is for asm.rs.

Applies each mutant (an exact source-text replacement, optionally of the n-th occurrence) to the
file it names, runs the hermetic asm_map tests, and reports killed / SURVIVED / COMPILE ERROR /
PATTERN NOT FOUND. Files and the proptest seeds are restored after every mutant. Never edit the
repository while it runs.

usage: CARGO_TARGET_DIR=/scratch/target python3 -I mutate_map.py [name-prefix ...]
"""
import os, subprocess, sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
MAP = os.path.join(ROOT, "marigold-grammar", "src", "asm_map.rs")
ENV = dict(os.environ, CARGO_INCREMENTAL="0", CARGO_PROFILE_DEV_DEBUG="0")
if "CARGO_TARGET_DIR" not in ENV:
    sys.exit("set CARGO_TARGET_DIR to a scratch directory outside the checkout")
SEEDS = os.path.join(ROOT, "marigold-grammar", "tests", "asm_map.proptest-regressions")

M = []
EQUIVALENT = {
    "U04": "the memo key (file, column, line) is a permutation of (file, line, column): the same distinct locations share a key",
    "C23": "Remapper::locate treats a column of Some(0) and None alike (column.unwrap_or(0)), so passing None for column 0 is only the explicit spelling",
}


def m(name, old, new, nth=1):
    M.append((name, old, new, nth))


m("C01 columns read as characters", "            TraceColumnUnit::Bytes,\n", "            TraceColumnUnit::Chars,\n")
m("C02 no memo", "        if let Some(hit) = memo.get(&key) {\n            return hit.clone();\n        }", "")
m("C03 line 0 is not compiler generated", "        if loc.line == 0 {\n            return (RowClass::CompilerGenerated, None);\n        }", "")
m("C04 wrapper and library swapped", "if (self.is_wrapper)(&file.path) {\n                    (RowClass::Wrapper, None)\n                } else {\n                    (RowClass::Library, None)\n                }", "if (self.is_wrapper)(&file.path) {\n                    (RowClass::Library, None)\n                } else {\n                    (RowClass::Wrapper, None)\n                }")
m("C05 inclusive computed parents-first", "for i in (0..n).rev() {", "for i in 0..n {")
m("C06 unmapped generated rows counted as mapped too", "                    counts.generated_unmapped += 1;", "                    counts.generated_unmapped += 1;\n                    counts.mapped += 1;")
m("C07 unmapped reasons not recorded", "                    match reasons.iter_mut().find(|u| u.reason == reason) {\n                        Some(u) => u.instructions += 1,\n                        None => reasons.push(UnmappedCount {\n                            reason,\n                            instructions: 1,\n                        }),\n                    }", "                    let _ = reason;")
m("C08 column off by one", "let column = (loc.column != 0).then_some(loc.column as usize);", "let column = (loc.column != 0).then_some(loc.column as usize + 1);")
m("C09 runs merge across symbols", "Some(last) if last.last_row + 1 == i && last.symbol == row.symbol => {", "Some(last) if last.last_row + 1 == i => {")
m("C09b exclusive runs merge across symbols", "Some(last) if last.last_row + 1 == i && last.symbol == row.symbol => {", "Some(last) if last.last_row + 1 == i => {", 2)
m("C10 within is exclusive at the end", "SourceMatch::Within => range.start <= r.start && r.end <= range.end,", "SourceMatch::Within => range.start <= r.start && r.end < range.end,")
m("C11 unknown file counted as library", "            return (RowClass::UnknownFile, None);", "            return (RowClass::Library, None);")
m("C12 document swaps exclusive and inclusive", "                exclusive: count.exclusive,\n                inclusive: count.inclusive,", "                exclusive: count.inclusive,\n                inclusive: count.exclusive,")
m("C13 runs ignore row adjacency", "Some(last) if last.last_row + 1 == i && last.symbol == row.symbol => {", "Some(last) if last.symbol == row.symbol => {")
m("C13b exclusive runs ignore row adjacency", "Some(last) if last.last_row + 1 == i && last.symbol == row.symbol => {", "Some(last) if last.symbol == row.symbol => {", 2)
m("C14 inclusive runs stop at the first parent", "                match program.map.parent(at) {\n                    Some(p) => at = p,\n                    None => return false,\n                }", "                return false;")
m("C15 foreign files are all library", "                if (self.is_wrapper)(&file.path) {", "                if false {")
m("C16 overlapping ignores zero-width rows", "                    if r.start == r.end {\n                        q_start <= r.start && r.start < q_end\n                    } else {", "                    if r.start == r.end {\n                        false\n                    } else {")
m("C17 a zero-width query selects nothing", "(range.start, range.start.saturating_add(1))", "(range.start, range.start)")
m("C18 overlapping is inclusive at the end", "r.start < q_end && q_start < r.end", "r.start <= q_end && q_start <= r.end")
m("C19 the memo ignores the column", "let key = (loc.file, loc.line, loc.column);", "let key = (loc.file, loc.line, 0);")
m("C20 the memo ignores the file", "let key = (loc.file, loc.line, loc.column);", "let key = (0, loc.line, loc.column);")
m("C21 line 0 is looked up before the file table", "        let Some(file) = listing.file(loc.file) else {\n            return (RowClass::UnknownFile, None);\n        };\n        if loc.line == 0 {\n            return (RowClass::CompilerGenerated, None);\n        }", "        if loc.line == 0 {\n            return (RowClass::CompilerGenerated, None);\n        }\n        let Some(file) = listing.file(loc.file) else {\n            return (RowClass::UnknownFile, None);\n        };")
m("C22 a no-location row is a library row", "                None => (RowClass::NoLocation, None),", "                None => (RowClass::Library, None),")
m("C23 the locate of a column 0 line gets a column", "let column = (loc.column != 0).then_some(loc.column as usize);", "let column = Some(loc.column as usize);")
m("D01 viewer lines have no range", "                    .map(|s| s.generated.start..s.generated.end);", "                    .map(|_| 0..0);")
m("D02 viewer lines carry the range of the source", "                    .map(|s| s.generated.start..s.generated.end);", "                    .map(|s| s.source.start..s.source.end);")
m("D03 viewer lines are given to rows that are not mapped", "        let mapped = self.rows.get(row)?;\n        if mapped.class != RowClass::Mapped {\n            return None;\n        }\n        mapped.located.as_ref()?.segment.as_ref().map(|s| s.index)", "        let mapped = self.rows.get(row)?;\n        mapped.located.as_ref()?.segment.as_ref().map(|s| s.index)")
m("D04 viewer lines lose the text", "                AsmLine::new(row.text, generated)", "                AsmLine::new(\"\", generated)")
m("D05 viewer lines start one byte late", "                    .map(|s| s.generated.start..s.generated.end);", "                    .map(|s| s.generated.start + 1..s.generated.end);")
m("E01 for_segments does not dedup", "        listed.dedup();\n", "")
m("E02 for_segments never sees a listed ancestor", "                if listed.binary_search(&p).is_ok() {", "                if false {")
m("E03 for_segments sums inclusive into exclusive", "            total.exclusive += self.segments[i].exclusive;", "            total.exclusive += self.segments[i].inclusive;")
m("E04 for_segments keeps indexes outside the report", "            .filter(|&i| i < self.segments.len())\n", "")
m("E05 for_segments counts a covered segment too", "            if !covered {\n                total.inclusive += self.segments[i].inclusive;\n            }", "            total.inclusive += self.segments[i].inclusive;")
m("E06 for_segments follows only the first ancestor", "                above = program.map.parent(p);", "                above = None;")
m("F01 the run precision is the best of its rows", ".max_by_key(|p| precision_rank(*p))", ".min_by_key(|p| precision_rank(*p))")
m("F02 the run precision is the first row's", ".max_by_key(|p| precision_rank(*p))", ".next()")
m("F03 symbol mapped counts every class", "            if let (Some(s), RowClass::Mapped) = (row.symbol, mapped.class) {", "            if let (Some(s), _) = (row.symbol, mapped.class) {")
m("F04 the document has version 2", "            version: 1,", "            version: 2,")
m("F05 the document swaps target and profile", "            target: target.map(str::to_string),\n            profile: profile.map(str::to_string),", "            target: profile.map(str::to_string),\n            profile: target.map(str::to_string),")
m("F06 segments without instructions are listed", "            if count.inclusive == 0 {\n                continue;\n            }", "")
m("F07 the document lists the inclusive runs", "            let runs = all_runs[i]", "            let runs = report.runs(listing, program, i, true)\n                .iter()\n                .map(|r| *r)\n                .collect::<Vec<_>>()\n                .into_iter()\n                .collect::<Vec<_>>();\n            let runs = runs")
m("F08 run texts are cut short", "                        text: listing.rows[run.first_row..=run.last_row]", "                        text: listing.rows[run.first_row..run.last_row.max(run.first_row + 1) - 0]")
m("F09 exclusive runs are not counted by the linear pass", "        for (i, row) in listing.rows.iter().enumerate() {\n            visit(1);\n            let Some(runs)", "        for (i, row) in listing.rows.iter().enumerate() {\n            let Some(runs)")
m("F10 the document lists the reasons in reverse", "            unmapped_reasons: report.unmapped_reasons.clone(),", "            unmapped_reasons: report.unmapped_reasons.iter().rev().cloned().collect(),")
m("G01 a mapped row past the segment table is counted", "                    if let Some(slot) = index.and_then(|i| exclusive.get_mut(i)) {\n                        *slot += 1;\n                    }", "                    if let Some(slot) = index.and_then(|i| exclusive.get_mut(i)) {\n                        *slot += 2;\n                    }")
m("G02 the segment count of the report is shifted", "        let segments = exclusive\n            .iter()\n            .zip(&inclusive)", "        let segments = exclusive\n            .iter()\n            .skip(1)\n            .zip(&inclusive)")
m("A05 all reasons merge under the first", "match reasons.iter_mut().find(|u| u.reason == reason) {", "match reasons.iter_mut().find(|_| true) {")
m("A07 a first reason counts two", "                        None => reasons.push(UnmappedCount {\n                            reason,\n                            instructions: 1,", "                        None => reasons.push(UnmappedCount {\n                            reason,\n                            instructions: 2,")
m("U04 the memo key swaps line and column", "let key = (loc.file, loc.line, loc.column);", "let key = (loc.file, loc.column, loc.line);")
m("T01 the report forgets that the listing was cut", "            truncated: listing.stats.truncated,", "            truncated: false,")
m("T02 the document forgets that the listing was cut", "            truncated: report.truncated,", "            truncated: false,")
m("T03 the document forgets the bad locs", "                bad_locs: listing.stats.bad_locs,", "                bad_locs: 0,")
m("T04 the document gives the source as the generated range", "                generated: EmitRange::new(segment.generated, &rust_index),", "                generated: EmitRange::new(segment.source, &index),")
m("T05 reasons are kept last seen first", "                        None => reasons.push(UnmappedCount {", "                        None => reasons.insert(0, UnmappedCount {")
m("T06 for_segments does not sort", "        listed.sort_unstable();\n", "")
m("G03 the located answer is dropped for unmapped generated rows", "                (RowClass::GeneratedUnmapped { reason }, Some(located))", "                (RowClass::GeneratedUnmapped { reason }, None)")
m("P01 a document with bad locs says it was cut", "            truncated: report.truncated,", "            truncated: report.truncated || listing.stats.bad_locs > 0,")
m("P02 a document with unrecognized lines says it was cut", "            truncated: report.truncated,", "            truncated: report.truncated || listing.stats.unrecognized_lines > 0,")
m("P03 locs and bad locs are swapped", "                locs: listing.stats.locs,\n                bad_locs: listing.stats.bad_locs,", "                locs: listing.stats.bad_locs,\n                bad_locs: listing.stats.locs,")
m("P04 the document forgets the conflicting files", "                conflicting_files: listing.stats.conflicting_files,", "                conflicting_files: 0,")
m("P05 the document forgets the unrecognized lines", "                unrecognized_lines: listing.stats.unrecognized_lines,", "                unrecognized_lines: 0,")
m("P06 bad files are the conflicting files", "                bad_files: listing.stats.bad_files,", "                bad_files: listing.stats.conflicting_files,")
m("P07 unrecognized lines are the bad files", "                unrecognized_lines: listing.stats.unrecognized_lines,", "                unrecognized_lines: listing.stats.bad_files,")
m("P08 a document needs a mapped row to say it was cut", "            truncated: report.truncated,", "            truncated: report.truncated && report.counts.mapped > 0,")

TESTS = [
    "cargo test --no-fail-fast -p marigold-grammar --test asm_map",
    "cargo test --no-fail-fast -p marigold-grammar --lib -- asm_map",
    "cargo test --no-fail-fast -p marigold-grammar --doc -- asm_map",
]


def run_tests():
    out = ""
    ok = True
    for cmd in TESTS:
        r = subprocess.run(cmd, shell=True, cwd=ROOT, env=ENV, capture_output=True, text=True, timeout=1800)
        out += r.stdout + r.stderr
        ok = ok and r.returncode == 0
    return ok, out


if __name__ == "__main__":
    only = tuple(sys.argv[1:])
    results = []
    for name, old, new, nth in M:
        if only and not name.startswith(only):
            continue
        src = open(MAP, encoding="utf-8").read()
        if src.count(old) < nth:
            print("PATTERN NOT FOUND:", name, flush=True)
            results.append((name, "NOT FOUND"))
            continue
        parts = src.split(old)
        mutated = old.join(parts[:nth]) + new + old.join(parts[nth:])
        seeds = open(SEEDS, "rb").read() if os.path.exists(SEEDS) else None
        open(MAP, "w", encoding="utf-8").write(mutated)
        try:
            ok, out = run_tests()
            if "error[" in out or "error: could not compile" in out:
                status = "COMPILE ERROR"
            elif ok:
                status = "SURVIVED"
            else:
                failed = sorted({l.split()[1] for l in out.split("\n") if l.startswith("test ") and l.endswith("FAILED")})
                status = "killed by " + ", ".join(failed[:4])
        finally:
            open(MAP, "w", encoding="utf-8").write(src)
            if seeds is not None:
                open(SEEDS, "wb").write(seeds)
            elif os.path.exists(SEEDS):
                os.remove(SEEDS)
        print(f"{name}: {status}", flush=True)
        results.append((name, status))
    killed = sum(1 for _, s in results if s.startswith("killed"))
    survived = [n for n, s in results if s == "SURVIVED" and n.split()[0] not in EQUIVALENT]
    for n, s in results:
        if s == "SURVIVED" and n.split()[0] in EQUIVALENT:
            print("EQUIVALENT:", n, "-", EQUIVALENT[n.split()[0]])
    other = [(n, s) for n, s in results if s != "SURVIVED" and not s.startswith("killed")]
    print(f"{killed} killed, {len(survived)} survived {survived}, other {other}")
