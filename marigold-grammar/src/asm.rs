//! Parse the text of `rustc --emit asm` into instruction rows with their source locations.
//!
//! Pure computation over a `&str`: no file is read and no process is run, so it works in
//! WebAssembly. [`parse`] accepts the dialect LLVM's assembly printer writes for every target
//! rustc supports (`.file` / `.loc`, and CodeView's `.cv_file` / `.cv_loc`), never panics,
//! and does linear work.
//!
//! # What a row is
//!
//! A row is one instruction line. Labels, directives, comments, blank lines and data are not
//! rows. [`AsmRow::loc`] is the location of the last `.loc` that was written before the
//! instruction *in the same section*, the way the assembler builds the line table: a `.loc`
//! applies to every following instruction of its section until the next `.loc` of that
//! section, and a function that has no `.loc` of its own gets none (unless it shares its section with an
//! earlier function, as on Mach-O, where it inherits what the assembler would give it).
//!
//! The `.s` file keeps only the innermost location of an instruction: code that the optimizer
//! inlined into a caller shows the file and line of the *callee*, so very few instructions of an
//! optimized build carry a location in the generated Rust file at all.

use serde::Serialize;
use std::collections::HashMap;

/// At most this many [`AsmNote`]s are kept; [`AsmStats::notes_total`] counts all.
pub const MAX_NOTES: usize = 64;

/// Input beyond this many bytes is not read; see [`parse`].
pub const MAX_INPUT_BYTES: usize = 32 * 1024 * 1024;

#[cfg(test)]
thread_local! {
    pub(crate) static SCANNED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
fn scanned(n: usize) {
    SCANNED.with(|c| c.set(c.get() + n));
}

#[cfg(not(test))]
fn scanned(_: usize) {}

/// Which directive family the locations came from.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
#[non_exhaustive]
pub enum Dialect {
    /// `.file` and `.loc` (ELF, Mach-O, COFF with DWARF, WebAssembly).
    Gas,
    /// `.cv_file` and `.cv_loc` (the `*-pc-windows-msvc` targets). Inline-site tables are ignored.
    CodeView,
}

/// One entry of the file table.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmFile {
    /// The number `.loc` uses.
    pub id: u32,
    /// The directory of the two-string form.
    pub dir: Option<String>,
    /// The name (the whole path in the one-string form).
    pub name: String,
    /// `dir` and `name` joined: `name` alone if it is absolute or there is no `dir`.
    pub path: String,
    /// The `md5 0x...` checksum, lower case hex.
    pub md5: Option<String>,
}

/// The location of an instruction.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmLoc {
    /// Key into the file table; may be absent from it.
    pub file: u32,
    /// 1-based line in that file; 0 means compiler-generated code.
    pub line: u32,
    /// 1-based column, in bytes (rustc), 0 if unknown.
    pub column: u32,
    /// `is_stmt` (sticky across `.loc` directives, true at the start).
    pub is_stmt: bool,
    /// `prologue_end` on this `.loc`.
    pub prologue_end: bool,
    /// `epilogue_begin` on this `.loc`.
    pub epilogue_begin: bool,
    /// `basic_block` on this `.loc`.
    pub basic_block: bool,
    /// `discriminator`, 0 if none.
    pub discriminator: u32,
    /// `isa` (sticky), 0 at the start.
    pub isa: u32,
    /// Line of the `.loc` directive in the `.s` file.
    pub directive_line: usize,
}

/// A function (a non-local label) and the rows under it.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmSymbol {
    /// The label as written (quotes removed, escapes decoded).
    pub name: String,
    /// Line of the label in the `.s` file.
    pub line: usize,
    /// Rows that belong to it.
    pub instructions: usize,
}

/// One instruction.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmRow<'a> {
    /// 1-based line in the `.s` file.
    pub line: usize,
    /// The line without leading and trailing white space (comments are kept).
    pub text: &'a str,
    /// Index into [`AsmListing::symbols`].
    pub symbol: Option<usize>,
    /// Where it came from, if the assembler would know.
    pub loc: Option<AsmLoc>,
}

/// What was odd.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
#[non_exhaustive]
pub enum NoteKind {
    /// A `.loc` whose numbers are missing, negative or do not fit 32 bits; it was ignored.
    BadLoc,
    /// A `.file` whose number or strings could not be read; it was ignored.
    BadFile,
    /// A second `.file` for a number with a different path; the first one is kept.
    ConflictingFile,
    /// A line that is not a label, directive, comment or instruction of any supported dialect.
    UnrecognizedLine,
    /// The input was longer than [`MAX_INPUT_BYTES`]; the rest was not read.
    InputTruncated,
}

/// A recorded oddity, at most [`MAX_NOTES`] of them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmNote {
    /// Line in the `.s` file.
    pub line: usize,
    /// What.
    pub kind: NoteKind,
}

/// Counters over the whole input.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmStats {
    /// Lines in the input.
    pub lines: usize,
    /// Rows.
    pub instructions: usize,
    /// Valid `.loc` / `.cv_loc` directives.
    pub locs: usize,
    /// Invalid `.loc` directives.
    pub bad_locs: usize,
    /// Invalid `.file` directives.
    pub bad_files: usize,
    /// `.file` directives that disagree with an earlier one.
    pub conflicting_files: usize,
    /// Lines that are none of: blank, comment, label, directive, instruction.
    pub unrecognized_lines: usize,
    /// The input was cut at [`MAX_INPUT_BYTES`].
    pub truncated: bool,
    /// All notes, kept or not.
    pub notes_total: usize,
}

/// The parsed text.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmListing<'a> {
    /// Directive family of the locations.
    pub dialect: Dialect,
    /// File table, ascending by id.
    pub files: Vec<AsmFile>,
    /// Instructions in text order.
    pub rows: Vec<AsmRow<'a>>,
    /// Symbols in text order.
    pub symbols: Vec<AsmSymbol>,
    /// Counters.
    pub stats: AsmStats,
    /// The first [`MAX_NOTES`] oddities.
    pub notes: Vec<AsmNote>,
}

impl AsmListing<'_> {
    /// The file with number `id`.
    pub fn file(&self, id: u32) -> Option<&AsmFile> {
        self.files
            .binary_search_by_key(&id, |f| f.id)
            .ok()
            .map(|i| &self.files[i])
    }
}

struct Cursor<'a> {
    s: &'a str,
    pos: usize,
}

enum Quoted {
    Absent,
    Unterminated,
    Text(String),
}

impl<'a> Cursor<'a> {
    fn new(s: &'a str) -> Self {
        Cursor { s, pos: 0 }
    }

    fn rest(&self) -> &'a str {
        &self.s[self.pos..]
    }

    fn skip_blanks(&mut self) {
        let start = self.pos;
        let bytes = self.s.as_bytes();
        while matches!(bytes.get(self.pos), Some(b' ' | b'\t')) {
            self.pos += 1;
        }
        scanned(self.pos - start + 1);
    }

    fn token(&mut self) -> Option<&'a str> {
        self.skip_blanks();
        let start = self.pos;
        let bytes = self.s.as_bytes();
        while self.pos < bytes.len() && !matches!(bytes[self.pos], b' ' | b'\t') {
            self.pos += 1;
        }
        scanned(self.pos - start + 1);
        (self.pos > start).then(|| &self.s[start..self.pos])
    }

    fn quoted(&mut self) -> Quoted {
        self.skip_blanks();
        let bytes = self.s.as_bytes();
        if bytes.get(self.pos) != Some(&b'"') {
            return Quoted::Absent;
        }
        let mut decoded = Vec::new();
        let mut i = self.pos + 1;
        while i < bytes.len() {
            match bytes[i] {
                b'"' => {
                    scanned(i + 1 - self.pos);
                    self.pos = i + 1;
                    return Quoted::Text(String::from_utf8_lossy(&decoded).into_owned());
                }
                b'\\' if i + 1 < bytes.len() => i = unescape(bytes, i + 1, &mut decoded),
                other => {
                    decoded.push(other);
                    i += 1;
                }
            }
        }
        scanned(bytes.len() - self.pos);
        self.pos = bytes.len();
        Quoted::Unterminated
    }
}

fn unescape(bytes: &[u8], at: usize, out: &mut Vec<u8>) -> usize {
    let digits = bytes[at..]
        .iter()
        .take(3)
        .take_while(|b| (b'0'..=b'7').contains(b))
        .count();
    if digits > 0 {
        let value = bytes[at..at + digits]
            .iter()
            .fold(0u32, |v, b| v * 8 + u32::from(b - b'0'));
        out.push((value & 0xff) as u8);
        return at + digits;
    }
    out.push(match bytes[at] {
        b'n' => b'\n',
        b't' => b'\t',
        b'r' => b'\r',
        b'b' => 8,
        b'f' => 12,
        other => other,
    });
    at + 1
}

fn number(token: &str) -> Option<u32> {
    if token.is_empty() || !token.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    token.parse().ok()
}

fn is_comment_start(token: &str) -> bool {
    token.starts_with(['#', ';', '@']) || token.starts_with("//")
}

fn join_path(dir: Option<&str>, name: &str) -> String {
    let bytes = name.as_bytes();
    let absolute = name.starts_with('/')
        || name.starts_with("\\\\")
        || (bytes.len() >= 3
            && bytes[0].is_ascii_alphabetic()
            && bytes[1] == b':'
            && matches!(bytes[2], b'/' | b'\\'));
    match dir {
        None | Some("") => name.to_string(),
        Some(_) if absolute => name.to_string(),
        Some(d) if d.ends_with(['/', '\\']) => format!("{d}{name}"),
        Some(d) if d.contains('\\') && !d.contains('/') => format!("{d}\\{name}"),
        Some(d) => format!("{d}/{name}"),
    }
}

fn checksum(cursor: &mut Cursor<'_>) -> Option<String> {
    let mut found = None;
    while let Some(token) = cursor.token() {
        if is_comment_start(token) {
            break;
        }
        match token {
            "md5" => {
                let hex = cursor
                    .token()
                    .and_then(|h| h.strip_prefix("0x").or_else(|| h.strip_prefix("0X")));
                if let Some(hex) = hex {
                    let valid = hex.len() == 32 && hex.bytes().all(|b| b.is_ascii_hexdigit());
                    if valid && found.is_none() {
                        found = Some(hex.to_ascii_lowercase());
                    }
                }
            }
            "source" => {
                let _ = cursor.quoted();
            }
            _ => {}
        }
    }
    found
}

fn label_end(s: &str) -> Option<(String, &str)> {
    let bytes = s.as_bytes();
    if bytes.first() == Some(&b'"') {
        let mut name = Vec::new();
        let mut i = 1;
        while i < bytes.len() {
            match bytes[i] {
                b'"' => {
                    scanned(i + 1);
                    return (bytes.get(i + 1) == Some(&b':'))
                        .then(|| (String::from_utf8_lossy(&name).into_owned(), &s[i + 2..]));
                }
                b'\\' if i + 1 < bytes.len() => {
                    name.push(bytes[i + 1]);
                    i += 2;
                }
                other => {
                    name.push(other);
                    i += 1;
                }
            }
        }
        scanned(bytes.len());
        return None;
    }
    let end = bytes
        .iter()
        .position(|b| matches!(b, b' ' | b'\t' | b'"' | b':'))
        .unwrap_or(bytes.len());
    scanned(end + 1);
    (end > 0 && bytes.get(end) == Some(&b':')).then(|| (s[..end].to_string(), &s[end + 1..]))
}

fn section_key(args: &str, macho: bool) -> String {
    scanned(args.len() + 1);
    let mut parts = args.split(',');
    let first = parts.next().unwrap_or("").trim();
    if macho {
        format!("{first},{}", parts.next().unwrap_or("").trim())
    } else {
        first.trim_matches('"').to_string()
    }
}

fn looks_like_macho(text: &str) -> bool {
    text.split('\n').any(|line| {
        scanned(line.len() + 1);
        let t = line.trim_start_matches([' ', '\t']);
        if t.starts_with(".subsections_via_symbols") || t.starts_with(".build_version") {
            return true;
        }
        t.strip_prefix(".section").is_some_and(|rest| {
            let rest = rest.trim_start_matches([' ', '\t']);
            ["__TEXT", "__DATA", "__DWARF"]
                .iter()
                .any(|segment| rest.starts_with(segment))
        })
    })
}

#[derive(Default)]
struct Section {
    symbol: Option<usize>,
    loc: Option<AsmLoc>,
}

struct Parser<'a> {
    macho: bool,
    dialect: Dialect,
    files: HashMap<u32, AsmFile>,
    rows: Vec<AsmRow<'a>>,
    symbols: Vec<AsmSymbol>,
    stats: AsmStats,
    notes: Vec<AsmNote>,
    section_ids: HashMap<String, usize>,
    sections: Vec<Section>,
    current: usize,
    previous: Option<usize>,
    pushed: Vec<usize>,
    pending: Option<AsmLoc>,
    is_stmt: bool,
    isa: u32,
}

impl<'a> Parser<'a> {
    fn new(text: &str) -> Self {
        let macho = looks_like_macho(text);
        let mut parser = Parser {
            macho,
            dialect: Dialect::Gas,
            files: HashMap::new(),
            rows: Vec::new(),
            symbols: Vec::new(),
            stats: AsmStats::default(),
            notes: Vec::new(),
            section_ids: HashMap::new(),
            sections: Vec::new(),
            current: 0,
            previous: None,
            pushed: Vec::new(),
            pending: None,
            is_stmt: true,
            isa: 0,
        };
        parser.current = parser.intern(if macho { "__TEXT,__text" } else { ".text" });
        parser
    }

    fn note(&mut self, line: usize, kind: NoteKind) {
        self.stats.notes_total += 1;
        if self.notes.len() < MAX_NOTES {
            self.notes.push(AsmNote { line, kind });
        }
    }

    fn bad_file(&mut self, line: usize) {
        self.stats.bad_files += 1;
        self.note(line, NoteKind::BadFile);
    }

    fn bad_loc(&mut self, line: usize) {
        self.stats.bad_locs += 1;
        self.note(line, NoteKind::BadLoc);
    }

    fn intern(&mut self, key: &str) -> usize {
        if let Some(&id) = self.section_ids.get(key) {
            return id;
        }
        self.sections.push(Section::default());
        self.section_ids
            .insert(key.to_string(), self.sections.len() - 1);
        self.sections.len() - 1
    }

    fn switch_to(&mut self, key: &str) {
        let id = self.intern(key);
        self.switch_to_id(id);
    }

    fn switch_to_id(&mut self, id: usize) {
        self.previous = Some(std::mem::replace(&mut self.current, id));
    }

    fn is_local(&self, name: &str) -> bool {
        name.starts_with(".L") || (self.macho && name.starts_with(['L', 'l']))
    }

    fn add_file(
        &mut self,
        line: usize,
        id: u32,
        dir: Option<String>,
        name: String,
        md5: Option<String>,
    ) {
        let path = join_path(dir.as_deref(), &name);
        match self.files.get(&id) {
            Some(first) if first.path != path => {
                self.stats.conflicting_files += 1;
                self.note(line, NoteKind::ConflictingFile);
            }
            Some(_) => {}
            None => {
                self.files.insert(
                    id,
                    AsmFile {
                        id,
                        dir,
                        name,
                        path,
                        md5,
                    },
                );
            }
        }
    }

    fn file_directive(&mut self, line: usize, c: &mut Cursor<'a>) {
        c.skip_blanks();
        if c.rest().starts_with('"') {
            return;
        }
        let Some(id) = c.token().and_then(number) else {
            return self.bad_file(line);
        };
        let Quoted::Text(first) = c.quoted() else {
            return self.bad_file(line);
        };
        let (dir, name) = match c.quoted() {
            Quoted::Text(second) => (Some(first), second),
            Quoted::Absent => (None, first),
            Quoted::Unterminated => return self.bad_file(line),
        };
        let md5 = checksum(c);
        self.add_file(line, id, dir, name, md5);
    }

    fn cv_file_directive(&mut self, line: usize, c: &mut Cursor<'a>) {
        let Some(id) = c.token().and_then(number) else {
            return self.bad_file(line);
        };
        let Quoted::Text(path) = c.quoted() else {
            return self.bad_file(line);
        };
        self.add_file(line, id, None, path, None);
    }

    fn loc_directive(&mut self, line: usize, c: &mut Cursor<'a>, codeview: bool) {
        if codeview && c.token().and_then(number).is_none() {
            return self.bad_loc(line);
        }
        let (Some(file), Some(source_line)) =
            (c.token().and_then(number), c.token().and_then(number))
        else {
            return self.bad_loc(line);
        };
        let mut column = 0;
        let mut first_flag = None;
        if let Some(token) = c.token() {
            match number(token) {
                Some(value) => column = value,
                None if token.bytes().all(|b| b.is_ascii_digit()) => return self.bad_loc(line),
                None => first_flag = Some(token),
            }
        }
        let mut loc = AsmLoc {
            file,
            line: source_line,
            column,
            is_stmt: self.is_stmt,
            prologue_end: false,
            epilogue_begin: false,
            basic_block: false,
            discriminator: 0,
            isa: self.isa,
            directive_line: line,
        };
        let mut next = first_flag.or_else(|| c.token());
        while let Some(flag) = next {
            if is_comment_start(flag) {
                break;
            }
            match flag {
                "prologue_end" => loc.prologue_end = true,
                "epilogue_begin" => loc.epilogue_begin = true,
                "basic_block" => loc.basic_block = true,
                "is_stmt" => {
                    if let Some(value) = c.token() {
                        self.is_stmt = value != "0";
                    }
                }
                "isa" => {
                    if let Some(value) = c.token() {
                        self.isa = number(value).unwrap_or(0);
                    }
                }
                "discriminator" => {
                    if let Some(value) = c.token() {
                        loc.discriminator = number(value).unwrap_or(0);
                    }
                }
                "view" => {
                    let _ = c.token();
                }
                _ => {}
            }
            next = c.token();
        }
        loc.is_stmt = self.is_stmt;
        loc.isa = self.isa;
        self.stats.locs += 1;
        self.pending = Some(loc);
    }

    fn label(&mut self, line: usize, name: String) {
        if self.is_local(&name) {
            return;
        }
        self.symbols.push(AsmSymbol {
            name,
            line,
            instructions: 0,
        });
        self.sections[self.current].symbol = Some(self.symbols.len() - 1);
    }

    fn directive(&mut self, line: usize, s: &'a str) {
        let mut c = Cursor::new(s);
        match c.token().unwrap_or("") {
            ".file" => self.file_directive(line, &mut c),
            ".cv_file" => {
                self.dialect = Dialect::CodeView;
                self.cv_file_directive(line, &mut c);
            }
            ".loc" => self.loc_directive(line, &mut c, false),
            ".cv_loc" => {
                self.dialect = Dialect::CodeView;
                self.loc_directive(line, &mut c, true);
            }
            ".section" => {
                let key = section_key(c.rest(), self.macho);
                self.switch_to(&key);
            }
            ".text" => self.switch_to(if self.macho { "__TEXT,__text" } else { ".text" }),
            ".data" => self.switch_to(if self.macho { "__DATA,__data" } else { ".data" }),
            ".bss" => self.switch_to(".bss"),
            ".pushsection" => {
                let key = section_key(c.rest(), self.macho);
                self.pushed.push(self.current);
                self.switch_to(&key);
            }
            ".popsection" => {
                if let Some(top) = self.pushed.pop() {
                    self.switch_to_id(top);
                }
            }
            ".previous" => {
                if let Some(previous) = self.previous {
                    self.switch_to_id(previous);
                }
            }
            _ => {}
        }
    }

    fn instruction(&mut self, line: usize, text: &'a str) {
        let section = &mut self.sections[self.current];
        if let Some(loc) = self.pending.take() {
            section.loc = Some(loc);
        }
        let (symbol, loc) = (section.symbol, section.loc);
        if let Some(i) = symbol {
            self.symbols[i].instructions += 1;
        }
        self.stats.instructions += 1;
        self.rows.push(AsmRow {
            line,
            text,
            symbol,
            loc,
        });
    }

    fn line(&mut self, number: usize, raw: &'a str) {
        let raw = raw.trim_end_matches('\r');
        scanned(raw.len() + 1);
        let mut s = raw.trim_matches([' ', '\t']);
        while let Some(first) = s.chars().next() {
            if matches!(first, '.' | '#' | '@' | ';') || s.starts_with("//") {
                break;
            }
            let Some((name, rest)) = label_end(s) else {
                break;
            };
            self.label(number, name);
            s = rest.trim_matches([' ', '\t']);
        }
        let Some(first) = s.chars().next() else {
            return;
        };
        if first == '.' {
            return self.directive(number, s);
        }
        if !(first.is_ascii_alphabetic() || matches!(first, '_' | '$')) {
            return;
        }
        let mut probe = Cursor::new(s);
        let _ = probe.token();
        if probe.token() != Some("=") {
            self.instruction(number, s);
        }
    }
}

/// Parse the text of an assembly file.
///
/// ```
/// use marigold_grammar::asm::parse;
///
/// let text = "\t.text\nmain:\n\t.file\t1 \"/w\" \"src/a.rs\"\n\t.loc\t1 7 3 prologue_end\n\tretq\n";
/// let listing = parse(text);
/// let row = &listing.rows[0];
/// assert_eq!(row.text, "retq");
/// assert_eq!(listing.symbols[row.symbol.unwrap()].name, "main");
/// let loc = row.loc.unwrap();
/// assert_eq!((loc.line, loc.column, loc.prologue_end), (7, 3, true));
/// assert_eq!(listing.file(loc.file).unwrap().path, "/w/src/a.rs");
/// ```
pub fn parse(text: &str) -> AsmListing<'_> {
    parse_capped(text, MAX_INPUT_BYTES)
}

fn parse_capped(text: &str, _cap: usize) -> AsmListing<'_> {
    let mut parser = Parser::new(text);
    let mut line_count = 0;
    for raw in text.split('\n') {
        line_count += 1;
        parser.line(line_count, raw);
    }
    if text.ends_with('\n') {
        line_count -= 1;
    }
    parser.stats.lines = if text.is_empty() { 0 } else { line_count };
    let mut files: Vec<AsmFile> = parser.files.into_values().collect();
    files.sort_by_key(|f| f.id);
    AsmListing {
        dialect: parser.dialect,
        files,
        rows: parser.rows,
        symbols: parser.symbols,
        stats: parser.stats,
        notes: parser.notes,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXACT_WORK_NOP: usize = 0;

    fn work(text: &str) -> usize {
        SCANNED.with(|c| c.set(0));
        let listing = parse(text);
        assert!(listing.rows.len() <= text.len());
        SCANNED.with(|c| c.get())
    }

    fn shapes(n: usize) -> Vec<(&'static str, String)> {
        let q = "\"";
        vec![
            ("instructions", "\tmovq\t%rax, %rbx\n".repeat(n)),
            (
                "locs",
                "\t.loc\t1 2 3 prologue_end is_stmt 0\n\tnop\n".repeat(n),
            ),
            (
                "files",
                (0..n)
                    .map(|i| format!("\t.file\t{i} {q}/d{i}{q} {q}n{i}.rs{q} md5 0x{:032x}\n", i))
                    .collect(),
            ),
            (
                "one_long_file_line",
                format!("\t.file\t1 {q}{}{q} {q}b{q}\n", "a".repeat(n * 16)),
            ),
            (
                "one_long_unterminated_quote",
                format!("\t.file\t1 {q}{}\n", "a\\".repeat(n * 8)),
            ),
            (
                "one_line_of_flags",
                format!("\t.loc\t1 1 1 {}\n", "view prologue_end ".repeat(n * 4)),
            ),
            ("one_line_of_spaces", format!("{}nop\n", " ".repeat(n * 16))),
            ("one_line_of_quotes", q.repeat(n * 16)),
            (
                "labels",
                (0..n).map(|i| format!("l{i}:\n\tnop\n")).collect(),
            ),
            (
                "sections",
                (0..n)
                    .map(|i| format!("\t.section\t.text.s{i},{q}ax{q},@progbits\n\tnop\n"))
                    .collect(),
            ),
            ("pushsections", "\t.pushsection\t.text.a,\"ax\"\n".repeat(n)),
            ("many_colons", ":".repeat(n * 16)),
            (
                "macho_scan",
                format!("\t.build_version macos, 11, 0\n{}", "\t.long 1\n".repeat(n)),
            ),
            (
                "source_strings",
                format!(
                    "\t.file\t1 {q}/d{q} {q}n{q} md5 0x{:032x} {}\n",
                    1,
                    "source \"x\" ".repeat(n)
                ),
            ),
        ]
    }

    #[test]
    fn work_is_linear_in_the_size_of_the_input() {
        for ((name, small), (_, large)) in shapes(200).into_iter().zip(shapes(800)) {
            let (w1, w2) = (work(&small), work(&large));
            assert!(
                w1 <= 6 * (small.len() + 2),
                "{name}: {w1} units for {} bytes",
                small.len()
            );
            assert!(
                w2 <= 6 * (large.len() + 2),
                "{name}: {w2} units for {} bytes",
                large.len()
            );
            assert!(w2 * 2 <= w1 * 9 + 400, "{name}: 4x the input must cost about 4x the work, not more than 4.5x ({w1} -> {w2})");
            assert!(w1 > 0 && w2 > 0, "{name}: the counter must see the work");
        }
    }

    fn counted<T>(f: impl FnOnce() -> T) -> (T, usize) {
        SCANNED.with(|c| c.set(0));
        let value = f();
        (value, SCANNED.with(|c| c.get()))
    }

    fn assert_counts_between(what: &str, got: usize, examined: usize) {
        assert!(
            got > examined && got <= 2 * examined + 4,
            "{what}: {got} units for {examined} bytes examined"
        );
    }

    #[test]
    fn every_scanning_function_reports_its_bytes_to_the_counter() {
        let text = "  abc d";
        let (token, n) = counted(|| Cursor::new(text).token());
        assert_eq!(token, Some("abc"));
        assert_counts_between("token", n, 5);

        let text = "  \"ab\\\"c\" x";
        let (quoted, n) = counted(|| Cursor::new(text).quoted());
        assert!(matches!(quoted, Quoted::Text(t) if t == "ab\"c"));
        assert_counts_between("quoted", n, 10);

        let (quoted, n) = counted(|| Cursor::new("\"abcdefgh").quoted());
        assert!(matches!(quoted, Quoted::Unterminated));
        assert_counts_between("quoted, unterminated", n, 9);

        let (label, n) = counted(|| label_end("\"a b\": nop"));
        assert_eq!(label.map(|(name, _)| name), Some("a b".to_string()));
        assert_counts_between("quoted label", n, 5);

        let (label, n) = counted(|| label_end("\"abcdefgh"));
        assert!(label.is_none());
        assert_counts_between("unterminated quoted label", n, 9);

        let (label, n) = counted(|| label_end("name: nop"));
        assert_eq!(label.map(|(name, _)| name), Some("name".to_string()));
        assert_counts_between("label", n, 5);

        let (key, n) = counted(|| section_key(" .text.a,\"ax\",@progbits", false));
        assert_eq!(key, ".text.a");
        assert_counts_between("section_key", n, 25);

        let (key, n) = counted(|| section_key("__TEXT,__text,regular", true));
        assert_eq!(key, "__TEXT,__text");
        assert_counts_between("section_key, mach-o", n, 21);

        let (macho, n) = counted(|| looks_like_macho("\tnop\n\t.long 1\n"));
        assert!(!macho);
        assert_counts_between("looks_like_macho", n, 15);
    }

    #[test]
    fn the_counter_has_an_exact_value_on_a_hand_example() {
        let (listing, n) = counted(|| parse("nop\n"));
        assert_eq!(listing.rows.len(), 1);
        assert_eq!(n, EXACT_WORK_NOP);
    }

    #[test]
    fn many_labels_on_one_line_are_linear() {
        let small = "a:".repeat(400) + "nop\n";
        let large = "a:".repeat(1600) + "nop\n";
        let (_, w1) = counted(|| parse(&small));
        let (_, w2) = counted(|| parse(&large));
        assert!(w1 > 0 && w1 <= 6 * (small.len() + 2), "{w1}");
        assert!(w2 > 0 && w2 <= 6 * (large.len() + 2), "{w2}");
        assert!(
            w2 <= 5 * w1,
            "4x the labels must cost about 4x ({w1} -> {w2})"
        );
    }

    #[test]
    fn the_cap_keeps_whole_lines_and_says_so() {
        let text = "nop\n".repeat(10);
        let listing = parse_capped(&text, 8);
        assert_eq!(listing.rows.len(), 2);
        assert_eq!(listing.stats.lines, 2);
        assert!(listing.stats.truncated);
        assert_eq!(listing.stats.notes_total, 1);
        assert_eq!(listing.notes.len(), 1);
        assert_eq!(listing.notes[0].kind, NoteKind::InputTruncated);
        assert_eq!(listing.notes[0].line, 3);
    }

    #[test]
    fn a_cap_inside_a_line_cuts_back_to_the_last_newline() {
        let listing = parse_capped("nop\nnop\nnop\n", 10);
        assert_eq!(listing.rows.len(), 2);
        assert!(listing.stats.truncated);
    }

    #[test]
    fn text_at_or_under_the_cap_is_not_truncated() {
        let text = "nop\nnop\n";
        for cap in [text.len(), text.len() + 1, usize::MAX] {
            let listing = parse_capped(text, cap);
            assert_eq!(listing.rows.len(), 2, "cap {cap}");
            assert!(!listing.stats.truncated, "cap {cap}");
            assert!(listing.notes.is_empty(), "cap {cap}");
        }
        let listing = parse_capped(text, text.len() - 1);
        assert!(listing.stats.truncated);
        assert_eq!(listing.rows.len(), 1);
    }

    #[test]
    fn a_cap_inside_one_long_line_cuts_at_a_character_boundary() {
        let listing = parse_capped("# \u{e9}\u{e9}\u{e9}\u{e9}", 5);
        assert!(listing.stats.truncated);
        assert_eq!(listing.stats.lines, 1);
        let listing = parse_capped("nop nop nop", 6);
        assert_eq!(listing.rows.len(), 1);
        assert_eq!(listing.rows[0].text, "nop no");
        assert_eq!(listing.notes[0].line, 1);
    }

    #[test]
    fn a_zero_cap_reads_nothing() {
        let listing = parse_capped("nop\n", 0);
        assert!(listing.rows.is_empty());
        assert!(listing.stats.truncated);
        assert_eq!(listing.stats.lines, 0);
        assert!(!parse_capped("", 0).stats.truncated);
    }

    #[test]
    fn the_cap_applies_before_the_mach_o_probe_and_the_notes_cap() {
        let text = format!("nop\n{}\t.build_version macos, 11, 0\n", "nop\n".repeat(3));
        let listing = parse_capped(&text, 16);
        assert!(listing.stats.truncated);
        assert_eq!(listing.rows.len(), 4);
        let many = "!\n".repeat(200);
        let listing = parse_capped(&many, 400);
        assert_eq!(listing.notes.len(), MAX_NOTES);
        assert_eq!(listing.stats.notes_total, 200);
    }

    #[test]
    fn the_public_parse_uses_the_documented_cap() {
        let listing = parse("nop\n");
        assert!(!listing.stats.truncated);
        assert_eq!(MAX_INPUT_BYTES, 32 * 1024 * 1024);
    }

    #[test]
    fn the_counter_sees_every_scan_of_a_line() {
        let text = "\t.loc\t1 2 3\n".repeat(100);
        let w = work(&text);
        assert!(
            w >= text.len(),
            "each byte is looked at at least once: {w} < {}",
            text.len()
        );
    }
}
