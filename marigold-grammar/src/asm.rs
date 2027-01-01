//! Parse the text of `rustc --emit asm` into instruction rows with their source locations.
//!
//! Pure computation over a `&str`: no file is read and no process is run, so it works in
//! WebAssembly. [`parse`] accepts the text LLVM's assembly printer writes (`.file` / `.loc`,
//! and CodeView's `.cv_file` / `.cv_loc`), never panics, and does linear work.
//!
//! # What a row is
//!
//! A row is one instruction line. Labels, directives, comments, blank lines and data are not
//! rows. [`AsmRow::loc`] is the location the assembler would attach to the instruction, which
//! is how LLVM's assembler builds the line table (checked against `llvm-mc` for x86-64):
//!
//! * a `.loc` waits for the next instruction **or data directive** (`.byte`, `.quad`,
//!   `.ascii`, ...) of the section it is in, and applies to every later instruction of that
//!   section until the next `.loc` that reaches it;
//! * a `.loc` that is still waiting when the section really changes (a `.section`, `.text`,
//!   `.pushsection`, ... that names a different section) is dropped, even if the text then
//!   changes back; naming the section you are already in changes nothing. `.ident`, `.lcomm`,
//!   `.subsection`, `.rodata` and `.tdata` count as section changes too (LLVM switches to an
//!   implicit section and back), although the subsections of one section are not told apart;
//! * `.pushsection` / `.popsection` and `.previous` follow the assembler: each stack entry
//!   remembers the section that was current *and* the one `.previous` would return to, so a
//!   `.popsection` also restores the `.previous` of the entry it returns to;
//! * a second `.loc` that arrives while one is waiting settles the first one in the current
//!   section, as the assembler does;
//! * a function that has no `.loc` of its own gets none, unless it shares its section with an
//!   earlier function (Mach-O), where it inherits what the assembler would give it;
//! * a `.loc` that does not parse is counted and noted, and changes nothing else, so an
//!   earlier `.loc` is still waiting;
//! * `is_stmt` carries over from one `.loc` to the next; `isa`, `prologue_end`,
//!   `epilogue_begin`, `basic_block` and `discriminator` belong to the one `.loc` that
//!   wrote them.
//!
//! Numbers in `.loc` and `.file` use the assembler's syntax: decimal, `0x` hexadecimal and
//! leading-`0` octal, at most `u32::MAX`.
//!
//! A section is identified by its name: the whole first operand of `.section` (quoted names are
//! one name, decoded), or `segment,section` on Mach-O. Flags, `unique` ids and COMDAT groups
//! are not part of the identity, so two `.section` lines with one name and different flags are
//! one section here, although an assembler could reject or split them.
//!
//! # Symbols
//!
//! Every label that is not private starts a [`AsmSymbol`]; the rows after it (until the next
//! one, in the same section) belong to it. Private labels are `.L*` (ELF, COFF, wasm,
//! AArch64, ...), numeric labels (`1:`), `L*` and `l*` on Mach-O, a `$` name without a second
//! `$` (the private `$BB0_2` and `$tmp0` of MIPS, `$L__BB0_1` of PTX; a COFF name such as
//! `$cppxdata$f` is a symbol), and the `L` names LLVM gives to blocks, temporaries and tables
//! where `L` is the private prefix (BPF, 32-bit x86 COFF): `LBB`, `LJTI`, `LCPI`, `Lfunc_`,
//! `Ltmp`, `Lcfi`, `Leh_`, `Lexception`, `Lsec_end`, `Ldebug`, `Linfo`, `Lstr`, `Lline_`,
//! `Lsection_`, `Lloclists_`, `Lrnglists_`, `Lcu_` and `Laddr_`. PTX has no function labels, so
//! the name in a `.func` / `.entry` line is the symbol. [`AsmSymbol::name`] is the label with quotes
//! removed and escapes decoded (`"a\nb"` is `a` newline `b`; octal escapes are bytes and are
//! decoded as UTF-8, with `U+FFFD` for bytes that are not).
//!
//! The rows of one symbol need not be contiguous (one symbol per section, cold parts, Mach-O
//! `__text`): [`AsmSymbol::first_row`] and [`AsmSymbol::last_row`] give the span, and
//! [`AsmRow::symbol`] the owner of each row between them.
//!
//! # Targets
//!
//! The syntax of instructions differs per target, but a row only needs to be told apart from
//! a label, a directive, a comment and an assignment. That is tested against listings of real
//! compilers for x86-64, i686, AArch64, ARMv7, RISC-V, MIPS, BPF, WebAssembly and NVPTX (rustc
//! and clang, ELF, Mach-O, COFF/MSVC); see the fixtures. Other targets may work but
//! nothing is claimed for them. The listings are kept in the repository
//! (`marigold-grammar/tests/fixtures/asm`) and are not part of the published crate. A line
//! that is none of label, directive, comment, instruction or assignment is counted in
//! [`AsmStats::unrecognized_lines`] and noted ([`NoteKind::UnrecognizedLine`]) instead of being
//! dropped without a word, so a listing in an unsupported syntax shows up as a high count.
//!
//! * Prefix-only lines (`data16`, `addr32`, `rex64`, `rex.W`, and what rustc writes for inline
//!   asm such as `lock`, `rep`, `repne`, `xacquire`, `xrelease`, `bnd`, `notrack` and the
//!   segment prefixes `cs`, `ds`, `es`, `fs`, `gs`, `ss`) are glued to the instruction
//!   after them by the assembler and are not rows; this is what x86 TLS sequences look like.
//! * BPF writes instructions as assignments (`r0 = 5`, `*(u64 *)(r10 - 8) = r1`); these are rows
//!   when the left side is a BPF register (`r0`..`r10`, `w0`..`w10`) or starts with `*`.
//!   Other `name = value` lines are symbol assignments, not rows.
//! * NVPTX predicates (`@%p1 bra`, `@!%p2 bra`) are instructions, not comments; `{`, `}` and `)`
//!   lines are ignored.
//!
//! # What is not interpreted
//!
//! The text is read line by line and the directives that matter are the ones above. Macros
//! (`.macro`), repetition (`.rept`, `.irp`), conditional assembly (`.if`), block comments
//! (`/* */`), expressions as `.loc` numbers, a `;` as a statement separator, lone carriage
//! returns as line ends, `.subsection`, `x = 5` assignments to local labels and a space before a
//! label's colon (`a :`) are not interpreted. LLVM's assembly printer does not write them. If
//! hand-written assembly uses them, rows can be wrong, and locations that are missing or
//! odd show up in the stats rather than as errors. A `.file` or `.loc` head is accepted in any
//! case, as the assembler does; every other directive must be lower case.
//!
//! The `.loc` directives keep only the innermost location of an instruction: code that the optimizer
//! inlined into a caller shows the file and line of the *callee*, so very few instructions of an
//! optimized build carry a location in the generated Rust file at all. A listing made without
//! debug information (no `-C debuginfo`) has no `.loc` at all: every row has `loc: None` and the
//! file table is empty. Asking rustc for line tables is the caller's job.
//!
//! # Limits
//!
//! The assembly of a real crate is large and this function allocates per row, per symbol and
//! per file. At most [`MAX_INPUT_BYTES`] of the text are read: the text is cut after the last
//! complete line that fits (or at a character boundary if no line does), [`AsmStats::truncated`]
//! is set and a [`NoteKind::InputTruncated`] note is kept. For pathological input (every line a
//! tiny label, instruction or file entry) the listing takes up to about 35 times as much memory
//! as the text it was made from (measured at the cap: 1.2 GB resident for 32 MiB of one-byte
//! rows such as `a` lines or a 20-million-label line, 0.6 to 1 GB for `nop` lines or `.file`
//! entries); for compiler output it is a small fraction of the text.
//!
//! The function takes a `&str`, so the bytes must be UTF-8. A caller that reads a file should
//! read at most `MAX_INPUT_BYTES + 1` bytes of it, decode them lossily
//! (`String::from_utf8_lossy`: a stray byte in a string or comment must not stop the whole
//! mapping), and treat `truncated` as "the mapping is partial". The cap applies to the
//! **decoded** string: lossy decoding replaces each invalid byte with a three-byte `U+FFFD`, so
//! a file of exactly `MAX_INPUT_BYTES` bytes can decode to a longer string and be reported as
//! truncated. A caller that must tell "the file was too long" from "the file had stray bytes"
//! should compare the file's length with `MAX_INPUT_BYTES`, not rely on `truncated` alone. The
//! kept text may end with the newline that follows the last complete line, so it can be one
//! byte longer than the cap.
//!
//! # Known differences from LLVM's assembler
//!
//! These are deliberate (the parser is lenient where the compiler writes nothing of the kind) and
//! each is pinned by a test:
//!
//! * a `.loc` flag word that is not known (and a `view` operand) is skipped; LLVM rejects the
//!   directive, so a flag added by a newer LLVM does not cost the location;
//! * a column between 65536 and `u32::MAX` is kept as written; LLVM keeps 16 bits of it;
//! * a line, column or discriminator above `u32::MAX` makes the `.loc` a bad one (it is
//!   noted and ignored); LLVM wraps the line and the column and accepts the discriminator;
//! * a flag value such as `is_stmt 0b1` is not understood (a bad `.loc`; LLVM reads it as an
//!   expression), and a column glued to a comment (`3#c`) is noted, not guessed;
//! * a stray `.popsection` is ignored (LLVM reports an error);
//! * `.end` is not interpreted (LLVM stops reading there); `.fill` with an expression as count
//!   (`.fill 1-1,1`) is not evaluated, so it counts as data although LLVM sees padding; a data
//!   directive without an operand (`.long` alone) counts as data although LLVM emits nothing.
//!   Each of these is a hand-written-assembly shape that rustc and clang never write.

use serde::Serialize;
use std::collections::HashMap;

/// At most this many [`AsmNote`]s are kept; [`AsmStats::notes_total`] counts all.
pub const MAX_NOTES: usize = 64;

/// Input beyond this many bytes is not read; see the module documentation.
///
/// The number is 32 MiB: far above the assembly of the programs `marigold` generates and
/// small enough that the worst case, a text of nothing but tiny rows, stays in the hundreds
/// of megabytes.
pub const MAX_INPUT_BYTES: usize = 32 * 1024 * 1024;

const PRIVATE_L: [&str; 18] = [
    "LBB",
    "LJTI",
    "LCPI",
    "Lfunc_",
    "Ltmp",
    "Lcfi",
    "Leh_",
    "Lexception",
    "Lsec_end",
    "Ldebug",
    "Linfo",
    "Lstr",
    "Lline_",
    "Lsection_",
    "Lloclists_",
    "Lrnglists_",
    "Lcu_",
    "Laddr_",
];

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
///
/// It names the directives the file uses (`.loc` or `.cv_loc`), not the target: a `Gas` listing
/// can be for any architecture.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
#[non_exhaustive]
pub enum Dialect {
    /// `.file` and `.loc` (ELF, Mach-O, COFF with DWARF, WebAssembly, PTX).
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
///
/// Numbers are `u32` because that is what `.loc` can express; the line numbers of the `.s`
/// text itself ([`AsmRow::line`], [`AsmLoc::directive_line`]) are `usize`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmLoc {
    /// Key into the file table; may be absent from it.
    pub file: u32,
    /// 1-based line in that file; 0 means compiler-generated code.
    pub line: u32,
    /// Column, 0 if unknown. 1-based and counted in UTF-8 **bytes**, not in Unicode scalar
    /// values: unlike a [`LineCol`](crate::line_index::LineCol) or a rustc diagnostic, so
    /// convert with [`TraceColumnUnit::Bytes`](crate::remap::TraceColumnUnit) when looking it up.
    pub column: u32,
    /// `is_stmt` (carried over from the previous `.loc`, true at the start).
    pub is_stmt: bool,
    /// `prologue_end` on this `.loc`.
    pub prologue_end: bool,
    /// `epilogue_begin` on this `.loc`.
    pub epilogue_begin: bool,
    /// `basic_block` on this `.loc`.
    pub basic_block: bool,
    /// `discriminator`, 0 if none.
    pub discriminator: u32,
    /// `isa` on this `.loc`, 0 if none (not carried over: LLVM resets it with every `.loc`).
    pub isa: u32,
    /// Line of the `.loc` directive in the `.s` file.
    pub directive_line: usize,
}

/// A function (a non-private label) and the rows under it.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmSymbol {
    /// The label as written, with quotes removed and escapes decoded exactly like the strings
    /// of `.file` (octal escapes are bytes, read as UTF-8 with `U+FFFD` for invalid ones). For
    /// PTX, the name in the `.func` / `.entry` line.
    pub name: String,
    /// Line of the label in the `.s` file.
    pub line: usize,
    /// Rows that belong to it.
    pub instructions: usize,
    /// Index into [`AsmListing::rows`] of the first of them; `None` exactly when
    /// [`instructions`](Self::instructions) is 0. Rows between `first_row` and `last_row` may
    /// belong to other symbols (see [`AsmRow::symbol`]).
    pub first_row: Option<usize>,
    /// Index into [`AsmListing::rows`] of the last of them; `None` exactly when
    /// [`instructions`](Self::instructions) is 0.
    pub last_row: Option<usize>,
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
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
#[non_exhaustive]
pub enum NoteKind {
    /// A `.loc` whose numbers are missing, negative or do not fit 32 bits, or whose values
    /// (`is_stmt`, `isa`, `discriminator`) do not parse; it was ignored. Words that are not
    /// known flags are skipped without a note.
    BadLoc,
    /// A `.file` whose number or strings could not be read; it was ignored.
    BadFile,
    /// A second `.file` for a number with a different path; the first one is kept.
    ConflictingFile,
    /// A line that is not a label, directive, comment or instruction of any supported dialect.
    UnrecognizedLine,
    /// The input was longer than [`MAX_INPUT_BYTES`]; the rest was not read. The note's line is
    /// the first line of which something was not read: the line after the last one that was
    /// kept whole, or, when no line fit (one huge line), the line the cut is in (line 1 for the
    /// first). A CRLF line whose `\r` sits exactly at the cap is not whole yet and is cut with
    /// its line.
    InputTruncated,
}

/// A recorded oddity, at most [`MAX_NOTES`] of them.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmNote {
    /// Line in the `.s` file (for [`NoteKind::InputTruncated`], the first line that was cut).
    pub line: usize,
    /// What.
    pub kind: NoteKind,
}

/// Counters over the whole input.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmStats {
    /// Lines in the text that was read.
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
    /// The input was cut at [`MAX_INPUT_BYTES`]: the listing is partial.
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
        let (decoded, end) = decode_quoted(bytes, self.pos + 1);
        scanned(end.unwrap_or(bytes.len()) - self.pos);
        match end {
            Some(end) => {
                self.pos = end;
                Quoted::Text(String::from_utf8_lossy(&decoded).into_owned())
            }
            None => {
                self.pos = bytes.len();
                Quoted::Unterminated
            }
        }
    }
}

fn decode_quoted(bytes: &[u8], mut i: usize) -> (Vec<u8>, Option<usize>) {
    let mut decoded = Vec::new();
    while i < bytes.len() {
        match bytes[i] {
            b'"' => return (decoded, Some(i + 1)),
            b'\\' if i + 1 < bytes.len() => i = unescape(bytes, i + 1, &mut decoded),
            other => {
                decoded.push(other);
                i += 1;
            }
        }
    }
    (decoded, None)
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
    let (digits, radix) = if let Some(hex) = token
        .strip_prefix("0x")
        .or_else(|| token.strip_prefix("0X"))
    {
        (hex, 16)
    } else if token.len() > 1 && token.starts_with('0') {
        (&token[1..], 8)
    } else {
        (token, 10)
    };
    if digits.is_empty() {
        return None;
    }
    let mut value: u64 = 0;
    for b in digits.bytes() {
        let digit = char::from(b).to_digit(radix)?;
        value = value * u64::from(radix) + u64::from(digit);
        if value > u64::from(u32::MAX) {
            return None;
        }
    }
    u32::try_from(value).ok()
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
        let (name, end) = decode_quoted(bytes, 1);
        scanned(end.unwrap_or(bytes.len()) + 1);
        let end = end?;
        return (bytes.get(end) == Some(&b':'))
            .then(|| (String::from_utf8_lossy(&name).into_owned(), &s[end + 1..]));
    }
    let end = bytes
        .iter()
        .position(|b| matches!(b, b' ' | b'\t' | b'"' | b':'))
        .unwrap_or(bytes.len());
    scanned(end + 1);
    (end > 0 && bytes.get(end) == Some(&b':')).then(|| (s[..end].to_string(), &s[end + 1..]))
}

fn section_key(args: &str, macho: bool) -> String {
    let bytes = args.as_bytes();
    let blanks = |mut i: usize| {
        while matches!(bytes.get(i), Some(b' ' | b'\t')) {
            i += 1;
        }
        i
    };
    let word = |start: usize| {
        let mut i = start;
        while i < bytes.len() && !matches!(bytes[i], b',' | b' ' | b'\t') {
            i += 1;
        }
        i
    };
    let mut i = blanks(0);
    let name = if bytes.get(i) == Some(&b'"') {
        let (decoded, end) = decode_quoted(bytes, i + 1);
        i = end.unwrap_or(bytes.len());
        String::from_utf8_lossy(&decoded).into_owned()
    } else {
        let end = word(i);
        let name = args[i..end].to_string();
        i = end;
        name
    };
    if !macho {
        scanned(i + 1);
        return name;
    }
    i = blanks(i);
    let section = if bytes.get(i) == Some(&b',') {
        let start = blanks(i + 1);
        i = word(start);
        &args[start..i]
    } else {
        ""
    };
    scanned(i + 1);
    format!("{name},{section}")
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

fn is_data_directive(head: &str) -> bool {
    matches!(
        head,
        ".byte"
            | ".short"
            | ".word"
            | ".hword"
            | ".half"
            | ".dword"
            | ".xword"
            | ".2byte"
            | ".4byte"
            | ".8byte"
            | ".int"
            | ".long"
            | ".quad"
            | ".octa"
            | ".value"
            | ".ascii"
            | ".asciz"
            | ".string"
            | ".float"
            | ".single"
            | ".double"
            | ".incbin"
            | ".uleb128"
            | ".sleb128"
            | ".dc.b"
            | ".dc.w"
            | ".dc.l"
            | ".dc.a"
            | ".dc.d"
            | ".dc.s"
            | ".inst"
    )
}

fn is_prefix_only(token: &str) -> bool {
    matches!(
        token,
        "data16"
            | "addr32"
            | "rex"
            | "rex64"
            | "lock"
            | "xacquire"
            | "xrelease"
            | "rep"
            | "repe"
            | "repz"
            | "repne"
            | "repnz"
            | "bnd"
            | "notrack"
            | "cs"
            | "ds"
            | "es"
            | "fs"
            | "gs"
            | "ss"
    ) || token
        .strip_prefix("rex.")
        .is_some_and(|r| !r.is_empty() && r.bytes().all(|b| b.is_ascii_alphabetic()))
}

fn is_bpf_register(token: &str) -> bool {
    let b = token.as_bytes();
    matches!(b.first(), Some(b'r' | b'w'))
        && match &b[1..] {
            [d] => d.is_ascii_digit(),
            [b'1', b'0'] => true,
            _ => false,
        }
}

struct ParsedLoc {
    file: u32,
    line: u32,
    column: u32,
    prologue_end: bool,
    epilogue_begin: bool,
    basic_block: bool,
    discriminator: u32,
    isa: u32,
    is_stmt: Option<bool>,
}

fn parse_loc(c: &mut Cursor<'_>, codeview: bool) -> Option<ParsedLoc> {
    if codeview {
        number(c.token()?)?;
    }
    let mut loc = ParsedLoc {
        file: number(c.token()?)?,
        line: number(c.token()?)?,
        column: 0,
        prologue_end: false,
        epilogue_begin: false,
        basic_block: false,
        discriminator: 0,
        isa: 0,
        is_stmt: None,
    };
    let mut next = c.token();
    if let Some(token) = next {
        if token.starts_with(|ch: char| ch.is_ascii_digit() || ch == '-' || ch == '+') {
            loc.column = number(token)?;
            next = c.token();
        }
    }
    while let Some(flag) = next {
        if is_comment_start(flag) {
            break;
        }
        match flag {
            "prologue_end" => loc.prologue_end = true,
            "epilogue_begin" => loc.epilogue_begin = true,
            "basic_block" => loc.basic_block = true,
            "is_stmt" => match number(c.token()?)? {
                0 => loc.is_stmt = Some(false),
                1 => loc.is_stmt = Some(true),
                _ => return None,
            },
            "isa" => loc.isa = number(c.token()?)?,
            "discriminator" => loc.discriminator = number(c.token()?)?,
            "view" => {
                let _ = c.token();
            }
            _ => {}
        }
        next = c.token();
    }
    Some(loc)
}

#[derive(Default)]
struct Section {
    symbol: Option<usize>,
    loc: Option<AsmLoc>,
}

struct Parser<'a> {
    macho: bool,
    dialect: Dialect,
    files: Vec<AsmFile>,
    file_index: HashMap<u32, usize>,
    rows: Vec<AsmRow<'a>>,
    symbols: Vec<AsmSymbol>,
    stats: AsmStats,
    notes: Vec<AsmNote>,
    section_ids: HashMap<String, usize>,
    sections: Vec<Section>,
    current: usize,
    previous: Option<usize>,
    pushed: Vec<(usize, Option<usize>)>,
    pending: Option<AsmLoc>,
    is_stmt: bool,
}

impl<'a> Parser<'a> {
    fn new(text: &str) -> Self {
        let macho = looks_like_macho(text);
        let mut parser = Parser {
            macho,
            dialect: Dialect::Gas,
            files: Vec::new(),
            file_index: HashMap::new(),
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
        if id != self.current {
            self.pending = None;
        }
        self.previous = Some(std::mem::replace(&mut self.current, id));
    }

    fn settle_pending(&mut self) {
        if let Some(loc) = self.pending.take() {
            self.sections[self.current].loc = Some(loc);
        }
    }

    fn is_local(&self, name: &str) -> bool {
        name.starts_with(".L")
            || PRIVATE_L.iter().any(|p| name.starts_with(p))
            || name.strip_prefix('$').is_some_and(|r| !r.contains('$'))
            || (!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit()))
            || (self.macho && name.starts_with(['L', 'l']))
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
        match self.file_index.get(&id) {
            Some(&at) if self.files[at].path != path => {
                self.stats.conflicting_files += 1;
                self.note(line, NoteKind::ConflictingFile);
            }
            Some(_) => {}
            None => {
                self.file_index.insert(id, self.files.len());
                self.files.push(AsmFile {
                    id,
                    dir,
                    name,
                    path,
                    md5,
                });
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
        let Some(parsed) = parse_loc(c, codeview) else {
            return self.bad_loc(line);
        };
        if let Some(is_stmt) = parsed.is_stmt {
            self.is_stmt = is_stmt;
        }
        self.settle_pending();
        self.pending = Some(AsmLoc {
            file: parsed.file,
            line: parsed.line,
            column: parsed.column,
            is_stmt: self.is_stmt,
            prologue_end: parsed.prologue_end,
            epilogue_begin: parsed.epilogue_begin,
            basic_block: parsed.basic_block,
            discriminator: parsed.discriminator,
            isa: parsed.isa,
            directive_line: line,
        });
        self.stats.locs += 1;
    }

    fn define_symbol(&mut self, line: usize, name: String) {
        self.symbols.push(AsmSymbol {
            name,
            line,
            instructions: 0,
            first_row: None,
            last_row: None,
        });
        self.sections[self.current].symbol = Some(self.symbols.len() - 1);
    }

    fn label(&mut self, line: usize, name: String) {
        if !self.is_local(&name) {
            self.define_symbol(line, name);
        }
    }

    fn ptx_function(&mut self, line: usize, s: &str) {
        let mut c = Cursor::new(s);
        loop {
            match c.token() {
                Some(".visible" | ".weak" | ".extern" | ".global") => {}
                Some(".func" | ".entry") => break,
                _ => return,
            }
        }
        if c.pos >= s.len() {
            return;
        }
        c.skip_blanks();
        if c.rest().starts_with('(') {
            match c.rest().find(')') {
                Some(close) => c.pos += close + 1,
                None => return,
            }
            c.skip_blanks();
        }
        let rest = c.rest();
        let end = rest.find([' ', '\t', '(']).unwrap_or(rest.len());
        scanned(end + 1);
        if end == 0 {
            return;
        }
        let name = &rest[..end];
        c.pos += end;
        c.skip_blanks();
        if c.rest().starts_with('(') {
            self.define_symbol(line, name.to_string());
        }
    }

    fn directive(&mut self, line: usize, s: &'a str) {
        let mut c = Cursor::new(s);
        let head = c.token().unwrap_or("");
        if head.eq_ignore_ascii_case(".file") {
            return self.file_directive(line, &mut c);
        }
        if head.eq_ignore_ascii_case(".loc") {
            return self.loc_directive(line, &mut c, false);
        }
        match head {
            ".cv_file" => {
                self.dialect = Dialect::CodeView;
                self.cv_file_directive(line, &mut c);
            }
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
            ".rodata" | ".tdata" => self.switch_to(head),
            ".ident" | ".lcomm" | ".subsection" => self.pending = None,
            ".pushsection" => {
                let key = section_key(c.rest(), self.macho);
                self.pushed.push((self.current, self.previous));
                self.switch_to(&key);
            }
            ".popsection" => {
                if let Some((current, previous)) = self.pushed.pop() {
                    self.switch_to_id(current);
                    self.previous = previous;
                }
            }
            ".previous" => {
                if let Some(previous) = self.previous {
                    self.switch_to_id(previous);
                }
            }
            ".fill" => {
                let count = c.rest().split(',').next().unwrap_or("").trim();
                scanned(count.len() + 1);
                if number(count) != Some(0) {
                    self.settle_pending();
                }
            }
            ".visible" | ".weak" | ".extern" | ".global" | ".func" | ".entry" => {
                self.ptx_function(line, s);
            }
            other if is_data_directive(other) => self.settle_pending(),
            _ => {}
        }
    }

    fn instruction(&mut self, line: usize, text: &'a str) {
        self.settle_pending();
        let section = &self.sections[self.current];
        let (symbol, loc) = (section.symbol, section.loc);
        if let Some(i) = symbol {
            let entry = &mut self.symbols[i];
            entry.instructions += 1;
            entry.first_row.get_or_insert(self.rows.len());
            entry.last_row = Some(self.rows.len());
        }
        self.stats.instructions += 1;
        self.rows.push(AsmRow {
            line,
            text,
            symbol,
            loc,
        });
    }

    fn candidate(&mut self, line: usize, s: &'a str) {
        let mut probe = Cursor::new(s);
        let first = probe.token().unwrap_or("");
        let second = probe.token();
        if is_prefix_only(first) && second.is_none_or(is_comment_start) {
            return;
        }
        if second == Some("=") && !is_bpf_register(first) {
            return;
        }
        self.instruction(line, s);
    }

    fn line(&mut self, number: usize, raw: &'a str) {
        let raw = raw.trim_end_matches('\r');
        scanned(raw.len() + 1);
        let mut s = raw.trim_matches([' ', '\t']);
        while !s.is_empty() && !s.starts_with(['#', '@', ';']) && !s.starts_with("//") {
            let Some((name, rest)) = label_end(s) else {
                break;
            };
            self.label(number, name);
            s = rest.trim_matches([' ', '\t']);
        }
        let Some(first) = s.chars().next() else {
            return;
        };
        match first {
            '#' | ';' | '{' | '}' | '(' | ')' => {}
            '@' if !s[1..].starts_with(['%', '!']) => {}
            _ if s.starts_with("//") => {}
            '.' => self.directive(number, s),
            '@' | '*' | '_' | '$' => self.candidate(number, s),
            c if c.is_ascii_alphabetic() => self.candidate(number, s),
            _ => {
                self.stats.unrecognized_lines += 1;
                self.note(number, NoteKind::UnrecognizedLine);
            }
        }
    }
}

/// Parse the text of an assembly file.
///
/// At most [`MAX_INPUT_BYTES`] bytes are read; see the module documentation for what happens to
/// the rest.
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

fn parse_capped(text: &str, cap: usize) -> AsmListing<'_> {
    let (text, truncated) = if text.len() <= cap {
        (text, false)
    } else {
        let mut end = cap;
        while !text.is_char_boundary(end) {
            end -= 1;
        }
        let end = if end > 0 && text.as_bytes()[end] == b'\n' {
            end + 1
        } else {
            text[..end].rfind('\n').map_or(end, |i| i + 1)
        };
        (&text[..end], end < text.len())
    };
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
    if truncated {
        parser.stats.truncated = true;
        let first_cut = text.bytes().filter(|&b| b == b'\n').count() + 1;
        parser.note(first_cut, NoteKind::InputTruncated);
    }
    let mut files = parser.files;
    files.sort_unstable_by_key(|f| f.id);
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

    /// `parse("nop\n")`: the Mach-O probe reads the two lines "nop" and "" (4 + 1), the line
    /// "nop" is counted whole (4), looked at as a label (4) and as an instruction (blanks and
    /// token twice: 5 + 2), and the empty last line is counted (1).
    const EXACT_WORK_NOP: usize = 21;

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
        assert_counts_between("quoted", n, 9);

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
        assert_counts_between("label", n, 4);

        let (key, n) = counted(|| section_key(" .text.a,\"ax\",@progbits", false));
        assert_eq!(key, ".text.a");
        assert_counts_between("section_key", n, 8);

        let (key, n) = counted(|| section_key("__TEXT,__text,regular", true));
        assert_eq!(key, "__TEXT,__text");
        assert_counts_between("section_key, mach-o", n, 13);

        let (macho, n) = counted(|| looks_like_macho("\tnop\n\t.long 1\n"));
        assert!(!macho);
        assert_counts_between("looks_like_macho", n, 13);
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
        assert!(!listing.stats.truncated);
        assert_eq!(listing.rows.len(), 2);
        let listing = parse_capped(text, text.len() - 2);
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
    fn a_complete_line_at_the_boundary_is_kept() {
        let listing = parse_capped("nop\nnoop\nmore\n", 8);
        let texts: Vec<&str> = listing.rows.iter().map(|r| r.text).collect();
        assert_eq!(texts, ["nop", "noop"]);
        assert!(listing.stats.truncated);
        assert_eq!(listing.stats.lines, 2);
        assert_eq!(listing.notes[0].line, 3);
        let listing = parse_capped("nop\nnoop\nmore\n", 7);
        let texts: Vec<&str> = listing.rows.iter().map(|r| r.text).collect();
        assert_eq!(texts, ["nop"]);
        assert_eq!(listing.notes[0].line, 2);
        let listing = parse_capped("\nnop\n", 0);
        assert!(listing.rows.is_empty());
        assert_eq!(listing.notes[0].line, 1);
    }

    #[test]
    fn the_cap_is_never_overshot_by_a_multibyte_character() {
        for cap in 3..=5 {
            let listing = parse_capped("nop\u{e9}x", cap);
            assert_eq!(listing.rows.len(), 1, "cap {cap}");
            assert!(listing.rows[0].text.len() <= cap, "cap {cap}");
        }
        let listing = parse_capped("nop\u{e9}x", 5);
        assert_eq!(listing.rows[0].text, "nop\u{e9}");
        let listing = parse_capped("nop\u{1f642}x", 5);
        assert_eq!(listing.rows[0].text, "nop");
        let listing = parse_capped("nop\u{1f642}x", 7);
        assert_eq!(listing.rows[0].text, "nop\u{1f642}");
    }

    #[test]
    fn a_crlf_line_cut_between_its_cr_and_its_lf_is_cut_whole() {
        let listing = parse_capped("nop\r\nnoop\r\nx", 9);
        let texts: Vec<&str> = listing.rows.iter().map(|r| r.text).collect();
        assert_eq!(texts, ["nop"]);
        assert!(listing.stats.truncated);
        assert_eq!(listing.notes[0].line, 2);
        let listing = parse_capped("nop\r\nnoop\r\nx", 10);
        assert_eq!(listing.rows.len(), 2);
        assert_eq!(listing.notes[0].line, 3);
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
        let at_the_cap = "#".repeat(MAX_INPUT_BYTES);
        let listing = parse(&at_the_cap);
        assert!(!listing.stats.truncated);
        assert_eq!(listing.stats.lines, 1);
        let over_the_cap = "#".repeat(MAX_INPUT_BYTES + 1);
        let listing = parse(&over_the_cap);
        assert!(listing.stats.truncated);
        assert_eq!(listing.stats.lines, 1);
        assert_eq!(listing.notes.len(), 1);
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
