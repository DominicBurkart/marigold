"""Mutation harness for marigold-grammar/tests/asm_dwarf_crosscheck.rs (slice 3 of T8).

Two groups.

H: mutants of the helpers in the test file itself (the readers of the llvm-dwarfdump and objdump
   text, the nop filter, the comparison, the skip gate). They must die in the hermetic tests of the
   file, which need no tool; the end-to-end test is not run for them.
E: mutants of the parser (asm.rs, the patterns of mutate.py) that only the end-to-end test is asked
   to catch: it runs alone with T8_REQUIRE_LLVM=1, so a missing tool is a failure and cannot pass
   for a kill. A mutant of this group that survives is listed with the reason.

usage: CARGO_TARGET_DIR=/scratch/target python3 -I mutate_xcheck.py [name-prefix ...]
"""
import os, subprocess, sys

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(HERE, "..", ".."))
XC = os.path.join(ROOT, "marigold-grammar", "tests", "asm_dwarf_crosscheck.rs")
ASM = os.path.join(ROOT, "marigold-grammar", "src", "asm.rs")
ENV = dict(os.environ, CARGO_INCREMENTAL="0", CARGO_PROFILE_DEV_DEBUG="0")
if "CARGO_TARGET_DIR" not in ENV:
    sys.exit("set CARGO_TARGET_DIR to a scratch directory outside the checkout")

CMD = "cargo test --no-fail-fast -p marigold-grammar --test asm_dwarf_crosscheck"
E2E = "rows_agree_with_the_line_table_llvm_builds_from_the_same_assembly"

M = []


def h(name, old, new):
    M.append((name, "H", XC, old, new))


def e(name, path, old, new):
    M.append((name, "E", path, old, new))


h("H01 flags are read from a later column", "let flags = &f[4..];", "let flags = &f[8..];")
h("H02 is_stmt flag never set", 'flags.contains(&"is_stmt")', "false")
h("H03 end_sequence flag never set", 'flags.contains(&"end_sequence")', "false")
h("H05 the address is decimal", "from_str_radix(f[0].strip_prefix(\"0x\")?, 16)", "from_str_radix(f[0].strip_prefix(\"0x\")?, 10)")
h("H06 line and column swapped", "line: f[1].parse().ok()?,\n        col: f[2].parse().ok()?,", "line: f[2].parse().ok()?,\n        col: f[1].parse().ok()?,")
h("H07 a sequence is not closed by end_sequence", "            if end {\n                seqs.push(Vec::new());\n            }", "")
h("H08 an empty sequence is kept", "    seqs.retain(|s| !s.is_empty());\n", "")
h("H09 the directory is never joined", "format!(\"{dir}/{n}\")", "n")
h("H10 an absolute name is joined to its directory", "if dir.is_empty() || n.starts_with('/') {", "if dir.is_empty() {")
h("H11 the directory index is not read", "names.get_mut(&cur.unwrap()).unwrap().1 = rest.parse().unwrap();", "let _ = rest;")
h("H12 the end of a sequence is inside it", "if addr < first || addr >= last {", "if addr < first || addr > last {")
h("H13 the first row at or after the address", "seq.iter().rfind(|r| r.addr <= addr)", "seq.iter().find(|r| r.addr >= addr)")
h("H15 only the first sequence is searched", "            continue;\n        }\n        let row = seq", "            return None;\n        }\n        let row = seq")
h("H16 the is_stmt of the place is dropped", "            row.col,\n            row.is_stmt,\n        ));", "            row.col,\n            true,\n        ));")
h("H17 the disassembly keeps the first symbol only", "sym = Some(name.to_string());", "sym = sym.or(Some(name.to_string()));")
h("H18 the disassembly does not trim", "rest.trim().to_string()", "rest.to_string()")
h("H19 an instruction without a tab is read", 'split_once(":\\t")', 'split_once(":")')
h("H20 nop padding is compared", "Some(m) if m.starts_with(\"nop\") ||", "Some(m) if m == \"never\" ||")
h("H21 every xchg is padding", "m == \"xchg\" && text.contains(\"%ax,%ax\")", "m == \"xchg\"")
h("H22 prefixes are not skipped", '"data16" | "cs" | "ds" | "es" | "ss" | "fs" | "gs" | "rep"', '"never"')
h("H23 line 0 on our side matches anything", "line_zero(got) && (line_zero(want) || want.is_none())", "line_zero(got)")
h("H24 line 0 on LLVM's side matches anything", "want == got || line_zero(got) && (line_zero(want) || want.is_none())", "want == got || line_zero(got) && (line_zero(want) || want.is_none()) || line_zero(want)")
h("H25 every place matches", "want == got || line_zero(got)", "true || line_zero(got)")
h("H26 symbols of another length are compared", "        if mine.len() != theirs.len() {\n            continue;\n        }", "")
h("H27 the count of compared symbols is not kept", "        tally.compared += 1;\n", "")
h("H28 rows with a location are not counted", "            tally.with_loc += usize::from(got.is_some());\n", "")
h("H29 a disagreement is not an error", "            if !same_place(&want, &got) {", "            if false {")
h("H30 enough takes two symbols", "t.compared >= 3", "t.compared >= 2")
h("H31 enough takes fewer rows", "t.rows >= 40", "t.rows >= 4")
h("H32 enough takes a quarter placed", "t.with_loc * 2 >= t.rows", "t.with_loc * 4 >= t.rows")
h("H33 0 requires the cross-check", 'Some(v) if !v.is_empty() && v != "0"', "Some(v) if !v.is_empty()")
h("H34 the empty string requires the cross-check", 'Some(v) if !v.is_empty() && v != "0"', 'Some(v) if v != "0"')
h("H35 the host is judged after the tools", '    if !host_ok {\n        return Err("the host is not x86_64 Linux".to_string());\n    }\n    for t in TOOLS {', '    for t in TOOLS {')
h("H36 a missing tool is not named", '"{t} is not installed (needs {} on x86_64 Linux)"', '"is not installed (needs {} on x86_64 Linux)"')
h("H37 the last tool is not needed", "    for t in TOOLS {", "    for t in &TOOLS[..4] {")
h("H38 a required cross-check skips", "        Err(reason) if require => {", "        Err(reason) if require && false => {")
h("H39 an optional cross-check fails", "        Err(reason) => Some(reason),", '        Err(reason) => panic!("{reason}"),')
h("H40 a skip is silent", 'let _ = writeln!(out, "{}", skip_message(reason));', "let _ = (out, reason);")
h("H41 only the optimised build is compared", 'const BUILDS: [&[&str]; 2] = [&["-O"], &["-C", "opt-level=0"]];', 'const BUILDS: [&[&str]; 2] = [&["-O"], &["-O"]];')
h("H42 the prefalign lines stay", '.filter(|l| !l.trim_start().starts_with(".prefalign"))', ".filter(|_| true)")
h("H42b prefalign is found only at the start of a line", '.filter(|l| !l.trim_start().starts_with(".prefalign"))', '.filter(|l| !l.starts_with(".prefalign"))')
h("H42c the listing loses its last newline", 'kept.join("\\n") + "\\n"', 'kept.join("\\n")')
h("H43 the skip text names another switch", "{reason}; set {REQUIRE}=1", "{reason}; set {REQUIRE}=2")
h("H44 the skip text does not say SKIP", '"SKIP asm_dwarf_crosscheck: {reason}', '"asm_dwarf_crosscheck: {reason}')

e("P02 is_stmt not sticky", ASM, "        self.stats.locs += 1;\n    }", "        self.is_stmt = true;\n        self.stats.locs += 1;\n    }")
e("P02b is_stmt flag ignored", ASM, "            self.is_stmt = is_stmt;\n", "")
e("P04 settled locs all go to the first section", ASM, "self.sections[self.current].loc = Some(loc);", "self.sections[0].loc = Some(loc);")
e("P05 loc applies to the next instruction only", ASM, "let (symbol, loc) = (section.symbol, section.loc);", "let (symbol, loc) = (section.symbol, section.loc);\n        self.sections[self.current].loc = None;")
e("P08 relative dir and name are not joined", ASM, 'Some(d) => format!("{d}/{name}"),', "Some(_) => name.to_string(),")
e("P27 loc line 0 treated as bad", ASM, "        line: number(c.token()?)?,", "        line: number(c.token()?).filter(|l| *l != 0)?,")
e("E01 the column is off by one", ASM, "            loc.column = number(token)?;", "            loc.column = number(token)? + 1;")
e("E02 the line is off by one", ASM, "        line: number(c.token()?)?,\n        column: 0,", "        line: number(c.token()?)? + 1,\n        column: 0,")
e("E03 the file id of a loc is not kept", ASM, "            file: parsed.file,\n            line: parsed.line,", "            file: 1,\n            line: parsed.line,")


def tests(group):
    if group == "H":
        return CMD + " -- --skip " + E2E, dict(ENV)
    return CMD + " " + E2E, dict(ENV, T8_REQUIRE_LLVM="1")


def run(group):
    cmd, env = tests(group)
    r = subprocess.run(cmd, shell=True, cwd=ROOT, env=env, capture_output=True, text=True, timeout=1800)
    return r.returncode == 0, r.stdout + r.stderr


if __name__ == "__main__":
    only = tuple(sys.argv[1:])
    results = []
    for name, group, path, old, new in M:
        if only and not name.startswith(only):
            continue
        src = open(path, encoding="utf-8").read()
        if src.count(old) < 1:
            print("PATTERN NOT FOUND:", name, flush=True)
            results.append((name, "NOT FOUND"))
            continue
        open(path, "w", encoding="utf-8").write(src.replace(old, new, 1))
        try:
            ok, out = run(group)
            if "error[" in out or "error: could not compile" in out:
                status = "COMPILE ERROR"
            elif ok:
                status = "SURVIVED"
            else:
                failed = sorted({l.split()[1] for l in out.split("\n") if l.startswith("test ") and l.endswith("FAILED")})
                status = "killed by " + ", ".join(failed[:4])
        finally:
            open(path, "w", encoding="utf-8").write(src)
        print(f"{name}: {status}", flush=True)
        results.append((name, status))
    killed = sum(1 for _, s in results if s.startswith("killed"))
    survived = [n for n, s in results if s == "SURVIVED"]
    other = [(n, s) for n, s in results if s != "SURVIVED" and not s.startswith("killed")]
    print(f"{killed} killed, {len(survived)} survived {survived}, other {other}")
