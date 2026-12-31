"""Mutation harness for the assembly parser tests.

Applies each mutant (an exact source-text replacement) to marigold-grammar/src/asm.rs, runs
the hermetic asm tests, and reports killed / SURVIVED / COMPILE ERROR. The file is restored
after every mutant. A pattern that cannot be found is reported, never skipped silently (rustfmt
may have moved the text: fix the pattern).

usage: CARGO_TARGET_DIR=/scratch/target python3 -I mutate.py [name-substring]

`cargo test --no-fail-fast` is required: cargo stops at the first failing test binary otherwise
and credits the first binary with kills it did not earn. The proptest regression file is restored
after every mutant: a seed that one mutant made proptest write down would otherwise "kill" the
next ones.
"""
import os, subprocess, sys

ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
ASM = os.path.join(ROOT, "marigold-grammar", "src", "asm.rs")
REGRESSIONS = os.path.join(ROOT, "marigold-grammar", "tests", "asm_parse.proptest-regressions")
ENV = dict(os.environ, CARGO_INCREMENTAL="0", CARGO_PROFILE_DEV_DEBUG="0")
if "CARGO_TARGET_DIR" not in ENV:
    sys.exit("set CARGO_TARGET_DIR to a scratch directory outside the checkout")

M = []


def m(name, path, old, new):
    M.append((name, path, old, new))


m("P01 md5 taken from inside a source string", ASM, '"md5" => {', 't if t.contains("md5") => {')
m("P02 is_stmt not sticky", ASM, "        loc.isa = self.isa;\n        self.stats.locs", "        loc.isa = self.isa;\n        self.is_stmt = true;\n        self.stats.locs")
m("P02b is_stmt flag ignored", ASM, 'self.is_stmt = value != "0";', "")
m("P03 isa not sticky", ASM, "        loc.isa = self.isa;\n        self.stats.locs", "        loc.isa = self.isa;\n        self.isa = 0;\n        self.stats.locs")
m("P04 one global location for all sections", ASM, "let section = &mut self.sections[self.current];", "let section = &mut self.sections[0];")
m("P04b one global symbol for all sections", ASM, "self.sections[self.current].symbol = Some(self.symbols.len() - 1);", "self.sections[0].symbol = Some(self.symbols.len() - 1);")
m("P05 loc applies to the next instruction only", ASM, "let (symbol, loc) = (section.symbol, section.loc);", "let (symbol, loc) = (section.symbol, section.loc);\n        section.loc = None;")
m("P06 a bad .loc forgets the previous location", ASM, "    fn bad_loc(&mut self, line: usize) {", "    fn bad_loc(&mut self, line: usize) {\n        self.sections[self.current].loc = None;")
m("P07 conflicting .file: last wins", ASM, "                self.note(line, NoteKind::ConflictingFile);", "                self.note(line, NoteKind::ConflictingFile);\n                self.files.insert(id, AsmFile { id, dir, name, path, md5 });")
m("P08 relative dir and name are not joined", ASM, 'Some(d) => format!("{d}/{name}"),', "Some(_) => name.to_string(),")
m("P09 windows dir joined with /", ASM, "Some(d) if d.contains('\\\\') && !d.contains('/') =>", "Some(d) if false =>")
m("P10 octal escape bytes read as latin-1", ASM, "out.push((value & 0xff) as u8);", "out.extend(char::from_u32(value & 0xff).unwrap().to_string().bytes());")
m("P11 module-name .file counted as a bad file", ASM, "        if c.rest().starts_with('\"') {\n            return;\n        }", "")
m("P12 .L labels become symbols", ASM, 'name.starts_with(".L") ||', "false ||")
m("P13 L prefix is local on every format", ASM, "(self.macho && name.starts_with(['L', 'l']))", "name.starts_with(['L', 'l'])")
m("P14 assignments counted as instructions", ASM, 'if probe.token() != Some("=") {', "if true {")
m("P15 notes not capped", ASM, "if self.notes.len() < MAX_NOTES {", "if true {")
m("P16 ids truncated to 32 bits instead of rejected", ASM, "    token.parse().ok()\n}", "    token.parse::<u64>().ok().map(|v| v as u32)\n}")
m("P17 popsection forgets", ASM, "if let Some(top) = self.pushed.pop() {\n                    self.switch_to_id(top);\n                }", "let _ = self.pushed.pop();")
m("P17b pushsection forgets the section to return to", ASM, "                self.pushed.push(self.current);\n", "")
m("P18 CR not stripped", ASM, "let raw = raw.trim_end_matches('\\r');", "")
m("P18b only one CR stripped", ASM, "let raw = raw.trim_end_matches('\\r');", "let raw = raw.strip_suffix('\\r').unwrap_or(raw);")
m("P19 escaped quote ends the string", ASM, "b'\\\\' if i + 1 < bytes.len() => i = unescape", "b'\\\\' if false => i = unescape")
m("P19b backslash n is not a newline", ASM, "b'n' => b'\\n',", "b'n' => b'n',")
m("P20 quoted labels not recognised", ASM, "if bytes.first() == Some(&b'\"') {\n        let mut name", "if false {\n        let mut name")
m("P21 symbol instruction counts not kept", ASM, "self.symbols[i].instructions += 1;", "")
m("P22 @ comments are instructions (equivalent: the alphabetic guard rejects them)", ASM, "matches!(first, '.' | '#' | '@' | ';')", "matches!(first, '.' | '#' | ';')")
m("P23 .previous ignored", ASM, "if let Some(previous) = self.previous {\n                    self.switch_to_id(previous);\n                }", "")
m("P24 md5 upper case kept", ASM, "found = Some(hex.to_ascii_lowercase());", "found = Some(hex.to_string());")
m("P24b md5 prefix 0X refused", ASM, '.or_else(|| h.strip_prefix("0X"))', "")
m("P25 discriminator sticky", ASM, "loc.discriminator = number(value).unwrap_or(0);", "loc.discriminator = number(value).unwrap_or(0);\n                        self.isa = loc.discriminator;")
m("P26 quadratic: macho prescan per line", ASM, "        parser.line(line_count, raw);", "        let _ = looks_like_macho(text);\n        parser.line(line_count, raw);")
m("P27 loc line 0 treated as bad", ASM, "(c.token().and_then(number), c.token().and_then(number))", "(c.token().and_then(number), c.token().and_then(number).filter(|l| *l != 0))")
m("P28 cv_loc not accepted", ASM, '".cv_loc" => {\n                self.dialect = Dialect::CodeView;\n                self.loc_directive(line, &mut c, true);\n            }', '".cv_loc" => {}')
m("P29 loc flags after ; or @ comments are read", ASM, "token.starts_with(['#', ';', '@']) ||", "token.starts_with('#') ||")
m("P30 Mach-O section key ignores the section name", ASM, 'format!("{first},{}", parts.next().unwrap_or("").trim())', "first.to_string()")
m("P31 ELF section names keep their quotes", ASM, "first.trim_matches('\"').to_string()", "first.to_string()")
m("P32 sections are not interned", ASM, "        if let Some(&id) = self.section_ids.get(key) {\n            return id;\n        }\n", "")
m("P33 .text on Mach-O is an ELF section name", ASM, '".text" => self.switch_to(if self.macho { "__TEXT,__text" } else { ".text" }),', '".text" => self.switch_to(".text"),')
m("P34 trailing newline counted as a line", ASM, "    if text.ends_with('\\n') {\n        line_count -= 1;\n    }\n", "")
m("P35 view operand not skipped", ASM, '"view" => {\n                    let _ = c.token();\n                }', '"view" => {}')
m("P36 .cv_file does not switch the dialect", ASM, '".cv_file" => {\n                self.dialect = Dialect::CodeView;\n', '".cv_file" => {\n')
m("P37 label with an empty name", ASM, "(end > 0 && bytes.get(end) == Some(&b':'))", "(bytes.get(end) == Some(&b':'))")
m("P38 column overflow tolerated", ASM, "None if token.bytes().all(|b| b.is_ascii_digit()) => return self.bad_loc(line),", "None if false => return self.bad_loc(line),")
m("P39 empty input has one line", ASM, "parser.stats.lines = if text.is_empty() { 0 } else { line_count };", "parser.stats.lines = line_count;")
m("P40 file table not sorted", ASM, "    files.sort_by_key(|f| f.id);\n", "")
m("P41 file lookup misses the first entry", ASM, ".binary_search_by_key(&id, |f| f.id)", ".binary_search_by_key(&id, |f| f.id.wrapping_add(1))")
m("P42 notes_total not counted", ASM, "        self.stats.notes_total += 1;\n", "")
m("P43 conflicting files not counted", ASM, "                self.stats.conflicting_files += 1;\n", "")
m("P44 prologue_end ignored", ASM, '"prologue_end" => loc.prologue_end = true,', '"prologue_end" => {}')
m("P45 epilogue_begin ignored", ASM, '"epilogue_begin" => loc.epilogue_begin = true,', '"epilogue_begin" => {}')
m("P46 basic_block ignored", ASM, '"basic_block" => loc.basic_block = true,', '"basic_block" => {}')
m("P47 locs not counted", ASM, "        self.stats.locs += 1;\n", "")
m("P48 directive_line is the row line", ASM, "            directive_line: line,\n        };\n        let mut next", "            directive_line: line + 1,\n        };\n        let mut next")

TESTS = [
    "cargo test --no-fail-fast -p marigold-grammar --test asm_parse",
    "cargo test --no-fail-fast -p marigold-grammar --lib -- asm",
    "cargo test --no-fail-fast -p marigold-grammar --doc -- asm",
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
    only = sys.argv[1] if len(sys.argv) > 1 else ""
    results = []
    for name, path, old, new in M:
        if only and only not in name:
            continue
        src = open(path, encoding="utf-8").read()
        if src.count(old) < 1:
            print("PATTERN NOT FOUND:", name, flush=True)
            results.append((name, "NOT FOUND"))
            continue
        seeds = open(REGRESSIONS, "rb").read()
        open(path, "w", encoding="utf-8").write(src.replace(old, new, 1))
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
            open(path, "w", encoding="utf-8").write(src)
            open(REGRESSIONS, "wb").write(seeds)
        print(f"{name}: {status}", flush=True)
        results.append((name, status))
    killed = sum(1 for _, s in results if s.startswith("killed"))
    survived = [n for n, s in results if s == "SURVIVED"]
    other = [(n, s) for n, s in results if s != "SURVIVED" and not s.startswith("killed")]
    print(f"{killed} killed, {len(survived)} survived {survived}, other {other}")
