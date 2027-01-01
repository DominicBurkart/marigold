"""Mutation harness for the assembly parser tests.

Applies each mutant (an exact source-text replacement) to marigold-grammar/src/asm.rs, runs
the hermetic asm tests, and reports killed / SURVIVED / COMPILE ERROR. The file is restored
after every mutant. A pattern that cannot be found is reported, never skipped silently (rustfmt
may have moved the text: fix the pattern).

usage: CARGO_TARGET_DIR=/scratch/target python3 -I mutate.py [name-prefix ...]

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
m("P02 is_stmt not sticky", ASM, "        self.stats.locs += 1;\n    }", "        self.is_stmt = true;\n        self.stats.locs += 1;\n    }")
m("P02b is_stmt flag ignored", ASM, "            self.is_stmt = is_stmt;\n", "")
m("P03 isa carried over from the previous loc of the section (LLVM resets it)", ASM, "            isa: parsed.isa,\n", "            isa: if parsed.isa == 0 { self.sections[self.current].loc.map_or(0, |l| l.isa) } else { parsed.isa },\n")
m("P04 settled locs all go to the first section", ASM, "self.sections[self.current].loc = Some(loc);", "self.sections[0].loc = Some(loc);")
m("P04b one global symbol for all sections", ASM, "self.sections[self.current].symbol = Some(self.symbols.len() - 1);", "self.sections[0].symbol = Some(self.symbols.len() - 1);")
m("P05 loc applies to the next instruction only", ASM, "let (symbol, loc) = (section.symbol, section.loc);", "let (symbol, loc) = (section.symbol, section.loc);\n        self.sections[self.current].loc = None;")
m("P06 a bad .loc forgets the settled location", ASM, "    fn bad_loc(&mut self, line: usize) {", "    fn bad_loc(&mut self, line: usize) {\n        self.sections[self.current].loc = None;")
m("P06b a bad .loc drops the waiting one", ASM, "    fn bad_loc(&mut self, line: usize) {", "    fn bad_loc(&mut self, line: usize) {\n        self.pending = None;")
m("P07 conflicting .file: last wins", ASM, "                self.note(line, NoteKind::ConflictingFile);", "                self.note(line, NoteKind::ConflictingFile);\n                self.files[at] = AsmFile { id, dir, name, path, md5 };")
m("P08 relative dir and name are not joined", ASM, 'Some(d) => format!("{d}/{name}"),', "Some(_) => name.to_string(),")
m("P09 windows dir joined with /", ASM, "Some(d) if d.contains('\\\\') && !d.contains('/') =>", "Some(d) if false =>")
m("P10 octal escape bytes read as latin-1", ASM, "out.push((value & 0xff) as u8);", "out.extend(char::from_u32(value & 0xff).unwrap().to_string().bytes());")
m("P11 module-name .file counted as a bad file", ASM, "        if c.rest().starts_with('\"') {\n            return;\n        }", "")
m("P12 .L labels become symbols", ASM, 'name.starts_with(".L")', "false")
m("P13 L prefix is local on every format", ASM, "(self.macho && name.starts_with(['L', 'l']))", "name.starts_with(['L', 'l'])")
m("P14 assignments counted as instructions", ASM, 'if second == Some("=") && !is_bpf_register(first) {', "if false {")
m("P14b BPF registers treated as assignments", ASM, ' && !is_bpf_register(first)', "")
m("P15 notes not capped", ASM, "if self.notes.len() < MAX_NOTES {", "if true {")
m("P16 ids truncated to 32 bits instead of rejected", ASM, "        if value > u64::from(u32::MAX) {\n            return None;\n        }", "        value &= 0xffff_ffff;")
m("P17 popsection forgets", ASM, "if let Some((current, previous)) = self.pushed.pop() {\n                    self.switch_to_id(current);\n                    self.previous = previous;\n                }", "let _ = self.pushed.pop();")
m("P17b pushsection forgets the section to return to", ASM, "                self.pushed.push((self.current, self.previous));\n", "")
m("P18 CR not stripped", ASM, "let raw = raw.trim_end_matches('\\r');", "")
m("P18b only one CR stripped", ASM, "let raw = raw.trim_end_matches('\\r');", "let raw = raw.strip_suffix('\\r').unwrap_or(raw);")
m("P19 escaped quote ends the string", ASM, "b'\\\\' if i + 1 < bytes.len() => i = unescape", "b'\\\\' if false => i = unescape")
m("P19b backslash n is not a newline", ASM, "b'n' => b'\\n',", "b'n' => b'n',")
m("P20 quoted labels not recognised", ASM, "    if bytes.first() == Some(&b'\"') {\n        let (name, end) = decode_quoted(bytes, 1);", "    if false {\n        let (name, end) = decode_quoted(bytes, 1);")
m("P20b quoted label escapes not decoded", ASM, ".then(|| (String::from_utf8_lossy(&name).into_owned(), &s[end + 1..]));", ".then(|| (s[1..end - 1].to_string(), &s[end + 1..]));")
m("P21 symbol instruction counts not kept", ASM, "            entry.instructions += 1;\n", "")
m("P22 @ comments are instructions (killed by at_comments_with_colons_are_comments)", ASM, "'@' if !s[1..].starts_with(['%', '!']) => {}", "'@' if false => {}")
m("P23 .previous ignored", ASM, "if let Some(previous) = self.previous {\n                    self.switch_to_id(previous);\n                }", "")
m("P24 md5 upper case kept", ASM, "found = Some(hex.to_ascii_lowercase());", "found = Some(hex.to_string());")
m("P24b md5 prefix 0X refused", ASM, '.or_else(|| h.strip_prefix("0X"))', "")
m("P25 discriminator leaks into isa", ASM, '"discriminator" => loc.discriminator = number(c.token()?)?,', '"discriminator" => {\n                loc.discriminator = number(c.token()?)?;\n                loc.isa = loc.discriminator;\n            }')
m("P26 quadratic: macho prescan per line", ASM, "        parser.line(line_count, raw);", "        let _ = looks_like_macho(text);\n        parser.line(line_count, raw);")
m("P27 loc line 0 treated as bad", ASM, "        line: number(c.token()?)?,", "        line: number(c.token()?).filter(|l| *l != 0)?,")
m("P28 cv_loc not accepted", ASM, '".cv_loc" => {\n                self.dialect = Dialect::CodeView;\n                self.loc_directive(line, &mut c, true);\n            }', '".cv_loc" => {}')
m("P29 loc flags after ; or @ comments are read", ASM, "token.starts_with(['#', ';', '@']) || token.starts_with(\"//\")", "token.starts_with('#') || token.starts_with(\"//\")")
m("P29b loc flags after // comments are read", ASM, "token.starts_with(['#', ';', '@']) || token.starts_with(\"//\")", "token.starts_with(['#', ';', '@'])")
m("P29c loc flags after # comments are read", ASM, "token.starts_with(['#', ';', '@']) || token.starts_with(\"//\")", "token.starts_with([';', '@']) || token.starts_with(\"//\")")
m("P30 Mach-O section key ignores the section name", ASM, 'format!("{name},{section}")', "name")
m("P31 quoted ELF section names keep their quotes", ASM, "        let (decoded, end) = decode_quoted(bytes, i + 1);\n        i = end.unwrap_or(bytes.len());\n        String::from_utf8_lossy(&decoded).into_owned()", "        let (_, end) = decode_quoted(bytes, i + 1);\n        let end = end.unwrap_or(bytes.len());\n        let name = args[i..end].to_string();\n        i = end;\n        name")
m("P31b section name runs to the comma only (blanks kept)", ASM, "while i < bytes.len() && !matches!(bytes[i], b',' | b' ' | b'\\t') {", "while i < bytes.len() && !matches!(bytes[i], b',') {")
m("P32 sections are not interned", ASM, "        if let Some(&id) = self.section_ids.get(key) {\n            return id;\n        }\n", "")
m("P33 .text on Mach-O is an ELF section name", ASM, '".text" => self.switch_to(if self.macho { "__TEXT,__text" } else { ".text" }),', '".text" => self.switch_to(".text"),')
m("P34 trailing newline counted as a line", ASM, "    if text.ends_with('\\n') {\n        line_count -= 1;\n    }\n", "")
m("P35 view operand not skipped", ASM, '"view" => {\n                let _ = c.token();\n            }', '"view" => {}')
m("P36 .cv_file does not switch the dialect", ASM, '".cv_file" => {\n                self.dialect = Dialect::CodeView;\n', '".cv_file" => {\n')
m("P37 label with an empty name", ASM, "(end > 0 && bytes.get(end) == Some(&b':'))", "(bytes.get(end) == Some(&b':'))")
m("P38 column overflow tolerated", ASM, "loc.column = number(token)?;", "loc.column = number(token).unwrap_or(0);")
m("P38b a negative column is a flag", ASM, "token.starts_with(|ch: char| ch.is_ascii_digit() || ch == '-' || ch == '+')", "token.starts_with(|ch: char| ch.is_ascii_digit())")
m("P39 empty input has one line", ASM, "parser.stats.lines = if text.is_empty() { 0 } else { line_count };", "parser.stats.lines = line_count;")
m("P40 file table not sorted", ASM, "    files.sort_unstable_by_key(|f| f.id);\n", "")
m("P41 file lookup misses the first entry", ASM, ".binary_search_by_key(&id, |f| f.id)", ".binary_search_by_key(&id, |f| f.id.wrapping_add(1))")
m("P42 notes_total not counted", ASM, "        self.stats.notes_total += 1;\n", "")
m("P43 conflicting files not counted", ASM, "                self.stats.conflicting_files += 1;\n", "")
m("P44 prologue_end ignored", ASM, '"prologue_end" => loc.prologue_end = true,', '"prologue_end" => {}')
m("P45 epilogue_begin ignored", ASM, '"epilogue_begin" => loc.epilogue_begin = true,', '"epilogue_begin" => {}')
m("P46 basic_block ignored", ASM, '"basic_block" => loc.basic_block = true,', '"basic_block" => {}')
m("P47 locs not counted", ASM, "        self.stats.locs += 1;\n", "")
m("P48 directive_line is the row line", ASM, "            directive_line: line,\n        });", "            directive_line: line + 1,\n        });")
m("S01 a bad .loc clears the waiting one (lens 1)", ASM, "        let Some(parsed) = parse_loc(c, codeview) else {\n            return self.bad_loc(line);\n        };", "        let Some(parsed) = parse_loc(c, codeview) else {\n            self.pending = None;\n            return self.bad_loc(line);\n        };")
m("S05 dot-led lines go through label stripping only when they are labels (equivalent)", ASM, "while !s.is_empty() && !s.starts_with(['#', '@', ';'])", "while !s.is_empty() && !s.starts_with(['#', '@', ';', '.'])")
m("N01 a section change keeps the waiting loc", ASM, "        if id != self.current {\n            self.pending = None;\n        }\n", "")
m("N01b naming the current section drops the waiting loc", ASM, "        if id != self.current {\n            self.pending = None;\n        }\n", "        self.pending = None;\n")
m("N02 a second .loc does not settle the first", ASM, "        self.settle_pending();\n        self.pending = Some(AsmLoc {", "        self.pending = Some(AsmLoc {")
m("N03 data directives do not take a waiting loc", ASM, "other if is_data_directive(other) => self.settle_pending(),", "other if is_data_directive(other) => {}")
m("N03b .fill 0 takes a waiting loc", ASM, "if number(count) != Some(0) {", "if true {")
m("N03c .fill never takes a waiting loc", ASM, "if number(count) != Some(0) {", "if false {")
m("N04 .previous is only set on a real change", ASM, "        self.previous = Some(std::mem::replace(&mut self.current, id));", "        if id != self.current {\n            self.previous = Some(self.current);\n        }\n        self.current = id;")
m("N05 numbers: octal not understood", ASM, "    } else if token.len() > 1 && token.starts_with('0') {\n        (&token[1..], 8)", "    } else if false {\n        (&token[1..], 8)")
m("N05b numbers: hex not understood", ASM, '    let (digits, radix) = if let Some(hex) = token\n        .strip_prefix("0x")\n        .or_else(|| token.strip_prefix("0X"))\n    {', '    let (digits, radix) = if let Some(hex) = token.strip_prefix("0x").filter(|_| false) {')
m("N05c numbers: 0X refused", ASM, '\n        .or_else(|| token.strip_prefix("0X"))\n', "\n")
m("N06 is_stmt 2 accepted", ASM, "                _ => return None,\n            },\n            \"isa\"", "                _ => loc.is_stmt = Some(true),\n            },\n            \"isa\"")
m("N06b isa without a number tolerated", ASM, '"isa" => loc.isa = number(c.token()?)?,', '"isa" => loc.isa = c.token().and_then(number).unwrap_or(0),')
m("N07 .LOC and .FILE case-sensitive", ASM, 'if head.eq_ignore_ascii_case(".loc") {', 'if head == ".loc" {')
m("N07b .FILE case-sensitive", ASM, 'if head.eq_ignore_ascii_case(".file") {', 'if head == ".file" {')
m("N08 prefix-only lines are rows", ASM, "if is_prefix_only(first) && second.is_none_or(is_comment_start) {", "if false {")
m("N08b a prefix with an operand is not a row", ASM, "if is_prefix_only(first) && second.is_none_or(is_comment_start) {", "if is_prefix_only(first) {")
m("N08c rex.X not a prefix", ASM, '        .strip_prefix("rex.")\n        .is_some_and(|r| !r.is_empty() && r.bytes().all(|b| b.is_ascii_alphabetic()))', "        .strip_prefix(\"rex.\")\n        .is_some_and(|_| false)")
m("N09 predicated PTX lines are comments", ASM, "'@' | '*' | '_' | '$' => self.candidate(number, s),", "'*' | '_' | '$' => self.candidate(number, s),")
m("N09b lines starting with * are not rows", ASM, "'@' | '*' | '_' | '$' => self.candidate(number, s),", "'@' | '_' | '$' => self.candidate(number, s),")
m("N09c lines starting with $ or _ are not rows", ASM, "'@' | '*' | '_' | '$' => self.candidate(number, s),", "'@' | '*' => self.candidate(number, s),")
m("N09d braces are unrecognized lines", ASM, "'#' | ';' | '{' | '}' | '(' | ')' => {}", "'#' | ';' => {}")
m("N10 unrecognized lines not counted", ASM, "                self.stats.unrecognized_lines += 1;\n", "")
m("N10b unrecognized lines not noted", ASM, "                self.note(number, NoteKind::UnrecognizedLine);\n", "")
m("N11 PTX .func names are not symbols", ASM, '".visible" | ".weak" | ".extern" | ".global" | ".func" | ".entry" => {\n                self.ptx_function(line, s);\n            }', '".visible" | ".weak" | ".extern" | ".global" | ".func" | ".entry" => {}')
m("N11b PTX return list not skipped", ASM, "        if c.rest().starts_with('(') {\n            match c.rest().find(')') {", "        if false {\n            match c.rest().find(')') {")
m("N11c PTX symbol needs no parameter list", ASM, "        if c.rest().starts_with('(') {\n            self.define_symbol(line, name.to_string());", "        if true {\n            self.define_symbol(line, name.to_string());")
m("N12 $ labels are symbols", ASM, "name.strip_prefix('$').is_some_and(|r| !r.contains('$'))", "false")
m("N12b $ labels with a second $ are private", ASM, "name.strip_prefix('$').is_some_and(|r| !r.contains('$'))", "name.starts_with('$')")
m("N12c numeric labels are symbols", ASM, "(!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()))", "false")
m("N12d empty quoted label is private", ASM, "(!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()))", "name.bytes().all(|b| b.is_ascii_digit())")
m("N12e LBB labels are symbols", ASM, '    "LBB",\n', '    "LBBx",\n')
m("N12f Ltmp labels are symbols", ASM, '    "Ltmp",\n', '    "Ltmpx",\n')
m("N12g Lfunc_ labels are symbols", ASM, '    "Lfunc_",\n', '    "Lfunc_x",\n')
m("N13 input cap ignored", ASM, "    let (text, truncated) = if text.len() <= cap {", "    let (text, truncated) = if true {")
m("N13b cap cuts mid-line", ASM, "            text[..end].rfind('\\n').map_or(end, |i| i + 1)", "            end")
m("N13c cap of exactly the length truncates", ASM, "    let (text, truncated) = if text.len() <= cap {", "    let (text, truncated) = if text.len() < cap {")
m("N13d truncation not flagged", ASM, "        parser.stats.truncated = true;\n", "")
m("N13e truncation not noted", ASM, "        parser.note(first_cut, NoteKind::InputTruncated);\n", "")
m("N13f truncation note on the wrong line", ASM, "let first_cut = text.bytes().filter(|&b| b == b'\\n').count() + 1;", "let first_cut = text.bytes().filter(|&b| b == b'\\n').count();")
m("N14 the public cap is not MAX_INPUT_BYTES", ASM, "    parse_capped(text, MAX_INPUT_BYTES)", "    parse_capped(text, MAX_INPUT_BYTES / 2)")
m("R03 token not counted", ASM, "        scanned(self.pos - start + 1);\n        (self.pos > start).then(|| &self.s[start..self.pos])", "        (self.pos > start).then(|| &self.s[start..self.pos])")
m("R04 quoted not counted", ASM, "        scanned(end.unwrap_or(bytes.len()) - self.pos);\n", "")
m("R05 quoted labels not counted", ASM, "        scanned(end.unwrap_or(bytes.len()) + 1);\n", "")
m("R06 section_key not counted", ASM, "    if !macho {\n        scanned(i + 1);\n        return name;\n    }", "    if !macho {\n        return name;\n    }")
m("R06b Mach-O section_key not counted", ASM, "    scanned(i + 1);\n    format!(\"{name},{section}\")", "    format!(\"{name},{section}\")")
m("R07 quadratic work per label on one line", ASM, "            self.label(number, name);", "            self.label(number, name);\n            scanned(s.len());")
m("R08 skip_blanks not counted", ASM, "        scanned(self.pos - start + 1);\n    }\n\n    fn token", "    }\n\n    fn token")
m("R09 label_end not counted", ASM, "    scanned(end + 1);\n    (end > 0", "    (end > 0")
m("R10 looks_like_macho not counted", ASM, "        scanned(line.len() + 1);\n        let t = line.trim_start_matches", "        let t = line.trim_start_matches")
m("R11 line not counted", ASM, "        scanned(raw.len() + 1);\n        let mut s = raw.trim_matches", "        let mut s = raw.trim_matches")


m("F01 bad .loc noted on the next line", ASM, "        self.note(line, NoteKind::BadLoc);", "        self.note(line + 1, NoteKind::BadLoc);")
m("F02 bad .file noted on the next line", ASM, "        self.note(line, NoteKind::BadFile);", "        self.note(line + 1, NoteKind::BadFile);")
m("F03 conflicting .file noted on the next line", ASM, "                self.note(line, NoteKind::ConflictingFile);", "                self.note(line + 1, NoteKind::ConflictingFile);")
m("F04 unrecognized line noted on the next line", ASM, "                self.note(number, NoteKind::UnrecognizedLine);", "                self.note(number + 1, NoteKind::UnrecognizedLine);")
m("F05 cap keeps no line that ends exactly at the cap", ASM, "        let end = if end > 0 && text.as_bytes()[end] == b'\\n' {", "        let end = if false {")
m("F06 cap keeps the line at the cap but drops the newline", ASM, "            end + 1\n        } else {", "            end\n        } else {")
m("F07 cap rounds up to a character boundary", ASM, "        while !text.is_char_boundary(end) {\n            end -= 1;\n        }", "        while !text.is_char_boundary(end) {\n            end += 1;\n        }")
m("F08 a cut that loses nothing is still truncated", ASM, "        (&text[..end], end < text.len())", "        (&text[..end], true)")
m("F09 cap at 0 keeps a leading empty line", ASM, "        let end = if end > 0 && text.as_bytes()[end] == b'\\n' {", "        let end = if text.as_bytes()[end] == b'\\n' {")
m("B01 .fill count split at a blank", ASM, "c.rest().split(',').next()", "c.rest().split(' ').next()")
m("B02 .fill count not trimmed", ASM, "c.rest().split(',').next().unwrap_or(\"\").trim();", "c.rest().split(',').next().unwrap_or(\"\");")
m("B03 .fill with a non-zero count does not consume", ASM, "                if number(count) != Some(0) {\n                    self.settle_pending();\n                }", "")
m("B04 .fill consumes even with count 0", ASM, "if number(count) != Some(0) {", "if true {")
m("B05 .uleb128 is not data", ASM, '            | ".uleb128"\n', "")
m("B06 .sleb128 is not data", ASM, '            | ".sleb128"\n', "")
m("B07 .dc.b is not data", ASM, '            | ".dc.b"\n', "")
m("B08 .dc.w is not data", ASM, '            | ".dc.w"\n', "")
m("B09 .dc.l is not data", ASM, '            | ".dc.l"\n', "")
m("B10 .dc.a is not data", ASM, '            | ".dc.a"\n', "")
m("B11 .dc.d is not data", ASM, '            | ".dc.d"\n', "")
m("B12 .dc.s is not data", ASM, '            | ".dc.s"\n', "")
m("B13 .inst is not data", ASM, '            | ".inst"\n', "")
m("B14 .globl consumes a waiting loc", ASM, "            _ => {}\n        }\n    }\n\n    fn instruction", "            _ => self.settle_pending(),\n        }\n    }\n\n    fn instruction")
m("B15 popsection of the same section drops the waiting loc", ASM, "    fn switch_to_id(&mut self, id: usize) {\n        if id != self.current {\n            self.pending = None;\n        }", "    fn switch_to_id(&mut self, id: usize) {\n        self.pending = None;")
m("B16 popsection keeps the previous of the section it leaves", ASM, "                    self.previous = previous;\n", "                    let _ = previous;\n")
m("B17 labels consume a waiting loc", ASM, "        if !self.is_local(&name) {\n            self.define_symbol(line, name);", "        self.settle_pending();\n        if !self.is_local(&name) {\n            self.define_symbol(line, name);")
m("B18 .file consumes a waiting loc", ASM, "        let md5 = checksum(c);\n        self.add_file(line, id, dir, name, md5);", "        let md5 = checksum(c);\n        self.settle_pending();\n        self.add_file(line, id, dir, name, md5);")
m("B19 a bad .loc applies its is_stmt", ASM, "        let Some(parsed) = parse_loc(c, codeview) else {\n            return self.bad_loc(line);\n        };", "        let Some(parsed) = parse_loc(c, codeview) else {\n            self.is_stmt = true;\n            return self.bad_loc(line);\n        };")
m("B20 lock is not a prefix", ASM, '            | "lock"\n', "")
m("B21 xacquire is not a prefix", ASM, '            | "xacquire"\n', "")
m("B22 xrelease is not a prefix", ASM, '            | "xrelease"\n', "")
m("B23 rep is not a prefix", ASM, '            | "rep"\n', "")
m("B24 repe is not a prefix", ASM, '            | "repe"\n', "")
m("B25 repz is not a prefix", ASM, '            | "repz"\n', "")
m("B26 repne is not a prefix", ASM, '            | "repne"\n', "")
m("B27 repnz is not a prefix", ASM, '            | "repnz"\n', "")
m("B28 bnd is not a prefix", ASM, '            | "bnd"\n', "")
m("B29 notrack is not a prefix", ASM, '            | "notrack"\n', "")
m("B30 cs is not a prefix", ASM, '            | "cs"\n', "")
m("B31 ds is not a prefix", ASM, '            | "ds"\n', "")
m("B32 es is not a prefix", ASM, '            | "es"\n', "")
m("B33 fs is not a prefix", ASM, '            | "fs"\n', "")
m("B34 gs is not a prefix", ASM, '            | "gs"\n', "")
m("B35 ss is not a prefix", ASM, '            | "ss"\n', "")
m("B36 bare rex is not a prefix", ASM, '            | "rex"\n', "")
m("B37 rex. with no letters is a prefix", ASM, "|r| !r.is_empty() && r.bytes()", "|r| r.bytes()")
m("B38 rex. with digits is a prefix", ASM, "r.bytes().all(|b| b.is_ascii_alphabetic())", "true")
m("B39 r10 is not a BPF register", ASM, "            [b'1', b'0'] => true,\n", "")
m("B40 .CV_LOC is a code view loc", ASM, '            ".cv_loc" => {', '            h if h.eq_ignore_ascii_case(".cv_loc") => {')
m("B41 Mach-O not detected by .build_version", ASM, ' || t.starts_with(".build_version")', "")
m("B42 Mach-O not detected by .subsections_via_symbols", ASM, 't.starts_with(".subsections_via_symbols") || ', "")
m("B43 Mach-O initial section is .text", ASM, 'self.macho { "__TEXT,__text" } else { ".text" }', 'self.macho { ".text" } else { ".text" }')
m("B44 .data on ELF is .text", ASM, '".data" => self.switch_to(if self.macho { "__DATA,__data" } else { ".data" }),', '".data" => self.switch_to(if self.macho { "__DATA,__data" } else { ".text" }),')
m("B45 LJTI is a symbol", ASM, '    "LJTI",\n', '    "LJTIx",\n')
m("B46 LCPI is a symbol", ASM, '    "LCPI",\n', '    "LCPIx",\n')
m("B47 Lcfi is a symbol", ASM, '    "Lcfi",\n', '    "Lcfix",\n')
m("B48 Leh_ is a symbol", ASM, '    "Leh_",\n', '    "Leh_x",\n')
m("B49 Lexception is a symbol", ASM, '    "Lexception",\n', '    "Lexceptionx",\n')
m("B50 Lsec_end is a symbol", ASM, '    "Lsec_end",\n', '    "Lsec_endx",\n')
m("B51 PTX .weak is not a function modifier", ASM, 'Some(".visible" | ".weak" | ".extern" | ".global") => {}', 'Some(".visible" | ".extern" | ".global") => {}')
m("B52 PTX .global is not a function modifier", ASM, 'Some(".visible" | ".weak" | ".extern" | ".global") => {}', 'Some(".visible" | ".weak" | ".extern") => {}')
m("B53 PTX .extern is not a function modifier", ASM, 'Some(".visible" | ".weak" | ".extern" | ".global") => {}', 'Some(".visible" | ".weak" | ".global") => {}')
m("B54 PTX name does not end at a tab", ASM, "rest.find([' ', '\\t', '('])", "rest.find([' ', '('])")
m("B55 PTX return list ends at the last parenthesis", ASM, "match c.rest().find(')') {", "match c.rest().rfind(')') {")
m("B56 PTX name does not end at a parenthesis", ASM, "rest.find([' ', '\\t', '('])", "rest.find([' ', '\\t'])")
m("B57 UNC names are relative", ASM, '        || name.starts_with("\\\\\\\\")\n', "")
m("B58 a digit is a drive letter", ASM, "bytes[0].is_ascii_alphabetic()", "bytes[0].is_ascii_alphanumeric()")
m("B59 C:/ is relative", ASM, "matches!(bytes[2], b'/' | b'\\\\')", "matches!(bytes[2], b'\\\\')")
m("B60 C:\\ is relative", ASM, "matches!(bytes[2], b'/' | b'\\\\')", "matches!(bytes[2], b'/')")
m("B61 a dir with both separators joins with a backslash", ASM, "Some(d) if d.contains('\\\\') && !d.contains('/') =>", "Some(d) if d.contains('\\\\') =>")
m("S01 symbol first_row not kept", ASM, "            entry.first_row.get_or_insert(self.rows.len());\n", "")
m("S02 symbol first_row always the latest", ASM, "            entry.first_row.get_or_insert(self.rows.len());\n", "            entry.first_row = Some(self.rows.len());\n")
m("S03 symbol last_row not kept", ASM, "            entry.last_row = Some(self.rows.len());\n", "")
m("S04 symbol last_row is the first", ASM, "            entry.last_row = Some(self.rows.len());\n", "            entry.last_row = entry.first_row;\n")
m("I01 .ident keeps a waiting loc", ASM, '".ident" | ".lcomm" | ".subsection" => self.pending = None,', '".lcomm" | ".subsection" => self.pending = None,')
m("I02 .lcomm keeps a waiting loc", ASM, '".ident" | ".lcomm" | ".subsection" => self.pending = None,', '".ident" | ".subsection" => self.pending = None,')
m("I03 .subsection keeps a waiting loc", ASM, '".ident" | ".lcomm" | ".subsection" => self.pending = None,', '".ident" | ".lcomm" => self.pending = None,')
m("I04 .rodata keeps a waiting loc", ASM, '".rodata" | ".tdata" => self.switch_to(head),', '".tdata" => self.switch_to(head),')
m("I05 .tdata keeps a waiting loc", ASM, '".rodata" | ".tdata" => self.switch_to(head),', '".rodata" => self.switch_to(head),')
m("I06 .rodata is .text", ASM, '".rodata" | ".tdata" => self.switch_to(head),', '".rodata" | ".tdata" => self.switch_to(".text"),')
m("I07 an implicit switch drops the settled loc too", ASM, '".ident" | ".lcomm" | ".subsection" => self.pending = None,', '".ident" | ".lcomm" | ".subsection" => { self.pending = None; self.sections[self.current].loc = None; }')
m("I08 CRLF cut keeps the half line", ASM, "            text[..end].rfind('\\n').map_or(end, |i| i + 1)", "            text[..end].rfind('\\n').map_or(end, |i| i + 1).max(text[..end].trim_end_matches('\\r').len())")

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
    only = tuple(sys.argv[1:])
    results = []
    for name, path, old, new in M:
        if only and not name.startswith(only):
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
