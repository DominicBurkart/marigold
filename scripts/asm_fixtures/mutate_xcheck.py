"""Mutation harness for marigold-grammar/tests/asm_dwarf_crosscheck.rs (slice 3 of T8).

Three groups.

H: mutants of the helpers in the test file itself (the readers of the llvm-dwarfdump and objdump
   text, the nop filter, the comparison, the skip gate). They must die in the hermetic tests of the
   file, which need no tool; the end-to-end test is not run for them.
E: mutants of the parser (asm.rs, the patterns of mutate.py) that only the end-to-end test is asked
   to catch: it runs alone with T8_REQUIRE_LLVM=1, so a missing tool is a failure and cannot pass
   for a kill. A mutant of this group that survives is listed with the reason.
G: mutants of the glue between the switch and the tests (whether T8_REQUIRE_LLVM is read, honoured
   and reported). The tests that re-run the test binary with the switch set and unset, with no
   tool on the PATH and with an llvm-mc that fails, must kill them.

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
E2E = ["rows_agree_with_the_line_table_llvm_builds_from_the_same_assembly", "a_hand_written_listing_with_sections"]

EQUIVALENT = {
    "H52": "on an x86_64 Linux host (the only host that runs the end-to-end tests) the mutant changes nothing; the test compares host_ok() with the host and kills it anywhere else",
}

M = []


def h(name, old, new):
    M.append((name, "H", XC, old, new))


def e(name, path, old, new):
    M.append((name, "E", path, old, new))


def g(name, old, new):
    M.append((name, "G", XC, old, new))


h("H01 flags are read from a later column", "let flags = &f[4..];", "let flags = &f[8..];")
h("H02 is_stmt flag never set", 'flags.contains(&"is_stmt")', "false")
h("H03 end_sequence flag never set", 'flags.contains(&"end_sequence")', "false")
h("H05 the address is decimal", "from_str_radix(f[0].strip_prefix(\"0x\")?, 16)", "from_str_radix(f[0].strip_prefix(\"0x\")?, 10)")
h("H06 line and column swapped", "line: f[1].parse().ok()?,\n        col: f[2].parse().ok()?,", "line: f[2].parse().ok()?,\n        col: f[1].parse().ok()?,")
h("H07 a sequence is not closed by end_sequence", "            if end {\n                seqs.push(Vec::new());\n            }", "")
h("H08 an empty sequence is kept", "    seqs.retain(|s| !s.is_empty());\n", "")
h("H09 the directory is never joined", "format!(\"{dir}/{n}\")", "n")
h("H10 an absolute name is joined to its directory", "if dir.is_empty() || n.starts_with('/') {", "if dir.is_empty() {")
h("H11 the directory index is not read", "entry.1 = rest.trim().parse().map_err(|_| odd())?;", "let _ = (entry, rest);")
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
h("H26 symbols of another length are compared", "        if mine.len() != theirs.len() {", "        if false {")
h("H27 the count of compared symbols is not kept", "        tally.compared += 1;\n", "")
h("H28 rows with a location are not counted", "            tally.with_loc += usize::from(got.is_some());\n", "")
h("H29 a disagreement is not an error", "            if !same_place(&want, &got) {", "            if false {")
h("H30 enough takes no symbol", "t.compared >= 1 &&", "")
h("H31 enough does not ask for every symbol of objdump's", "t.compared == t.expected &&", "")
h("H31b enough takes fewer rows than symbols", "t.rows >= t.compared &&", "")
h("H32 enough takes a quarter placed", "t.with_loc * 2 >= t.rows", "t.with_loc * 4 >= t.rows")
h("H33 0 requires the cross-check", 'Some(v) if !v.is_empty() && v != "0"', "Some(v) if !v.is_empty()")
h("H34 the empty string requires the cross-check", 'Some(v) if !v.is_empty() && v != "0"', 'Some(v) if v != "0"')
h("H45 a symbol only we list is tolerated", "if let Some(name) = ours.keys().find(|n| !theirs.contains_key(*n)) {", "if let Some(name) = ours.keys().find(|_| false) {")
h("H46 a symbol only objdump lists is tolerated", "if let Some(name) = theirs.keys().find(|n| !ours.contains_key(*n)) {", "if let Some(name) = theirs.keys().find(|_| false) {")
h("H47 the linker's plt entries are symbols", '!name.contains("@plt") &&', "")
h("H48 a symbol of padding only is a symbol", "&& !real.is_empty()", "")
h("H49 only the first three symbols are compared", "for (name, mine) in &ours {", "for (name, mine) in ours.iter().take(3) {")
h("H50 the expected count is not read from objdump", "expected: theirs.len(),", "expected: 0,")
h("H51 every tool is found", '    Command::new(name).arg("--version").output().is_ok()', "    let _ = name;\n    true")
h("H52 the host is always fine", '    cfg!(all(target_arch = "x86_64", target_os = "linux"))', "    true")
h("H53 the work directory stays", "        let _ = std::fs::remove_dir_all(&self.0);", "")
h("H54 a disagreement is a skip when not required", '        Err(Failure::Disagreement(message)) => panic!("{what}: {message}"),', "        Err(Failure::Disagreement(message)) => Err(message),")
h("H55 a tool problem panics when not required", '        Err(Failure::Tool(message)) => Err(format!("{what}: {message}")),', '        Err(Failure::Tool(message)) => panic!("{message}"),')
h("H56 a tool problem skips when required", "        Err(Failure::Tool(message)) if require => {", "        Err(Failure::Tool(message)) if require && false => {")
h("H57 the skip does not say which tool failed and why", '        Err(Failure::Tool(message)) => Err(format!("{what}: {message}")),', '        Err(Failure::Tool(_)) => Err(what.to_string()),')
h("H58 the stderr of a tool is dropped", "String::from_utf8_lossy(&out.stderr).trim()", '""')
h("H59 a failing exit status is accepted", "    if !out.status.success() {", "    if false {")
h("H60 a row of the line table that cannot be read is ignored", "let row = table_row(t).ok_or_else(odd)?;", "let Some(row) = table_row(t) else { continue };")
h("H61 an include directory that cannot be read is empty", "let q = rest.split('\"').nth(1).ok_or_else(odd)?.to_string();", "let q = rest.split('\"').nth(1).unwrap_or(\"\").to_string();")
h("H62 the odd line is not named", 'cannot read: {t:?}")', 'cannot read")')
h("H63 unreadable dwarfdump text is a disagreement", "line_table(&dump).map_err(Failure::Tool)?", "line_table(&dump).map_err(Failure::Disagreement)?")
h("H64 a stale work directory is kept", "    let _ = std::fs::remove_dir_all(&path);", "")
h("H65 the work directory is not created", '    io(std::fs::create_dir_all(&path), "the work directory")?;', "")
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


g("X24 the switch is never honoured once the environment is fine", "        None => Some(require),", "        None => Some(false),")
g("X25 the switch is never read", "    let require = require_from(std::env::var(REQUIRE).ok().as_deref());\n    match gate", "    let require = false;\n    match gate")
g("X26 the skip is never printed", "            report_skip(&reason, &mut std::io::stderr());\n            None", "            let _ = reason;\n            None")
g("X27 the build test settles as not required", "let tally = match settle(&what, outcome, require) {", "let tally = match settle(&what, outcome, false) {")
g("X28 the hand-written test settles as not required", 'settle("the hand-written listing", outcome, require)', 'settle("the hand-written listing", outcome, false)')
g("X29 a skip of the build test is silent", "            Err(reason) => return report_skip(&reason, &mut std::io::stderr()),\n        };\n        eprintln!", "            Err(_) => return,\n        };\n        eprintln!")
g("X30 a settled build is not checked for having compared enough", "            accept(what, &tally);\n", "")
g("X31 accept takes anything", "    assert!(enough(tally),", "    assert!(true || enough(tally),")

CAND = "    fn candidate(&mut self, line: usize, s: &'a str) {\n"
e("P09 the loc of a new section starts from the previous section's", ASM, "        self.previous = Some(std::mem::replace(&mut self.current, id));", "        let old = self.sections[self.current].loc;\n        self.previous = Some(std::mem::replace(&mut self.current, id));\n        if self.sections[self.current].loc.is_none() { self.sections[self.current].loc = old; }")
e("P10 a pending loc survives a section switch", ASM, "        if id != self.current {\n            self.pending = None;\n        }", "")
e("P11 a label resets the loc of its section", ASM, "        self.sections[self.current].symbol = Some(self.symbols.len() - 1);", "        self.sections[self.current].symbol = Some(self.symbols.len() - 1);\n        self.sections[self.current].loc = None;")
e("P12 a label drops the pending loc", ASM, "    fn label(&mut self, line: usize, name: String) {\n        if !self.is_local(&name) {", "    fn label(&mut self, line: usize, name: String) {\n        if !self.is_local(&name) {\n            self.pending = None;")
e("P13 every section is the same section", ASM, "    fn switch_to(&mut self, key: &str) {\n        let id = self.intern(key);", "    fn switch_to(&mut self, key: &str) {\n        let id = self.intern(\".text\");")
e("P14 a symbol belongs to every section", ASM, "        self.sections[self.current].symbol = Some(self.symbols.len() - 1);", "        for s in self.sections.iter_mut() { s.symbol = Some(self.symbols.len() - 1); }")
e("P15 the module-name .file wipes the file table", ASM, "        if c.rest().starts_with('\"') {\n            return;\n        }", "        if c.rest().starts_with('\"') {\n            self.files.clear(); self.file_index.clear();\n            return;\n        }")
e("P16 .L labels become symbols", ASM, "if !self.is_local(&name) {", "if true {")
for mn in ["movb", "jne", "testb", "andb", "sete", "shrq", "jb", "xorb", "movabsq", "imulq", "divq", "cmoveq", "movzbl", "subq", "jbe", "ja", "movups", "decq", "seto", "jmp", "cmpq", "xorl", "je", "testq", "shlq", "incq", "addq", "leaq", "movl", "pushq", "popq", "retq", "callq", "movq"]:
    e("M_" + mn + " the parser does not know " + mn, ASM, CAND, CAND + "        if s.split_whitespace().next() == Some(\"" + mn + "\") { return; }\n")


def tests(group):
    if group == "H":
        return CMD + " -- " + " ".join("--skip " + t for t in E2E), dict(ENV)
    if group == "G":
        return CMD + " -- the_switch_decides a_tally_that a_checked_build", dict(ENV)
    return CMD + " -- " + " ".join(E2E), dict(ENV, T8_REQUIRE_LLVM="1")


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
    survived = [n for n, s in results if s == "SURVIVED" and n.split()[0] not in EQUIVALENT]
    for n, s in results:
        if s == "SURVIVED" and n.split()[0] in EQUIVALENT:
            print("EQUIVALENT:", n, "-", EQUIVALENT[n.split()[0]])
    other = [(n, s) for n, s in results if s != "SURVIVED" and not s.startswith("killed")]
    print(f"{killed} killed, {len(survived)} survived {survived}, other {other}")
