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
//! inlined into a caller shows the file and line of the *callee*. See [`crate::asm_map`] for
//! what that means for Marigold.

use serde::Serialize;
use std::collections::HashMap;

/// At most this many [`AsmNote`]s are kept; [`AsmStats::notes_total`] counts all.
pub const MAX_NOTES: usize = 64;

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
    let _ = text;
    AsmListing {
        dialect: Dialect::Gas,
        files: Vec::new(),
        rows: Vec::new(),
        symbols: Vec::new(),
        stats: AsmStats::default(),
        notes: Vec::new(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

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
