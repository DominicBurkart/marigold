//! Map the instructions of a parsed assembly file ([`crate::asm`]) to Marigold source, and back.
//!
//! An instruction carries the file, line and column rustc gave its innermost expression
//! (columns in bytes). For an instruction in the generated file that is a position the
//! [`Remapper`] can place in the source map; the innermost segment wins, as everywhere else.
//! [`AsmMapper::map`] puts every instruction into exactly one [`RowClass`] and counts them per
//! segment ([`AsmReport`]); [`AsmDocument`] is the JSON a viewer reads.
//!
//! # What this can and cannot say
//!
//! The assembler's line table keeps only the *innermost* location of an instruction, and
//! Marigold code is mostly glue around library generics (`futures`, `tokio`) that LLVM
//! compiled and inlined with locations in the library. Measured on 26 real builds of 13
//! programs (13 optimized x86-64 builds, 5 debug builds, 8 builds for other targets):
//!
//! | share of the instructions | optimized x86-64 | debug x86-64 | all 26 |
//! |---|---|---|---|
//! | [`RowClass::Mapped`] (inside a segment) | 0.0 to 1.7 % (median 0.1 %) | 0.3 to 0.7 % | 0.0 to 1.7 % |
//! | located in the generated file at all (mapped, glue, line only, invalid) | 0.5 to 2.1 % | 1.3 to 1.6 % | 0.5 to 2.1 % |
//! | [`RowClass::Library`] | 85 to 88 % | 79 to 80 % | 79 to 88 % |
//! | [`RowClass::CompilerGenerated`] (line 0) | 10.4 to 11.0 % | 15.3 to 16.0 % | 8.3 to 16.0 % |
//! | [`RowClass::Wrapper`] | 1.2 to 2.9 % | 2.7 to 3.2 % | 1.0 to 3.2 % |
//!
//! So the honest claim is "these instructions carry the location of this Marigold construct",
//! never "this construct costs N instructions". Nothing is dropped: the classes of
//! [`ClassCounts`] add up to the number of instructions. The numbers are those of the untrimmed
//! listings (`coverage.json` of the test fixtures; a test pins them).
//!
//! # Where an instruction goes
//!
//! | class | when |
//! |---|---|
//! | [`RowClass::NoLocation`] | no `.loc` applies to the instruction |
//! | [`RowClass::UnknownFile`] | its `.loc` names a file number with no `.file` |
//! | [`RowClass::CompilerGenerated`] | line 0 |
//! | [`RowClass::Wrapper`] | in a file that is not the generated one and that `is_wrapper` claims |
//! | [`RowClass::Library`] | in any other file that is not the generated one |
//! | [`RowClass::GeneratedUnmapped`] | in the generated file, but the [`Remapper`] finds no range |
//! | [`RowClass::Mapped`] | in the generated file and inside a segment |
//!
//! Whether a file is the generated one is the remapper's decision (`is_generated`), not a
//! second predicate of this module: `locate` answers [`UnmappedReason::ForeignFile`] and the
//! mapper then asks `is_wrapper`. A column of 0 is a whole-line location (the remapper
//! classifies the line's text); any other column is a 1-based byte column
//! ([`TraceColumnUnit::Bytes`]), which is what `.loc` holds. Like
//! [`Remapper::locate`], there is no staleness check: a line and column cannot say what the
//! file looked like, so the caller must map the listing of the file it wrote itself.
//!
//! # Joining with the other documents
//!
//! The join key is the **index of a segment in the
//! [`SourceMap`](crate::source_map::SourceMap)**, which is also the index in the `segments` of
//! [`crate::emit::EmitDocument`] (same program, same order):
//!
//! * [`AsmSegment::segment`] in the JSON of [`AsmDocument`] indexes the emit document, so a
//!   viewer joins by index and the emit JSON v1 does not change;
//! * [`AsmReport::viewer_lines`] builds the lines of the assembly pane of
//!   [`crate::viewer`] ([`AsmLine`]): each mapped instruction carries the byte range of the
//!   generated Rust of its innermost segment, and the viewer marks a line when that range
//!   overlaps a focused range. Marking is by **overlap of ranges, not by the segment tree**:
//!   focusing a segment marks its own instructions and those of its descendants, and also the
//!   instructions whose innermost segment *encloses* it (their range contains the focused
//!   one). A segment with a *twin* (another segment of the same expression and the same
//!   Marigold range, which is neither its ancestor nor its descendant, such as the
//!   `StreamVariable` and `StreamVariableRunner` of one stream variable) also marks the twin's
//!   instructions and the twin's enclosing segments': the page paints the segment and its twin
//!   together. The marked lines are therefore a superset of the
//!   [`inclusive`](SegmentCount::inclusive) count; for the exact set ask
//!   [`AsmReport::runs`] with `inclusive: true`. (The viewer's `AsmLine` has no segment index,
//!   and changing the merged viewer script was not part of this slice: the marking of the
//!   enclosing segments' instructions is a decision for the CLI slice.)
//! * [`crate::node_join::NodeJoin`] turns a telemetry node id into segment indexes; feed them
//!   to [`AsmReport::for_segments`] for "how many instructions carry the location of these
//!   segments". A node of [`node_join::Precision::Statement`](crate::node_join::Precision)
//!   has no segment of its own: its segments are the enclosing statement's, so the count is
//!   the statement's. Check [`NodeSegments::precision`](crate::node_join::NodeSegments::precision)
//!   before showing the number as the node's.
//!
//! ```
//! use marigold_grammar::asm::parse;
//! use marigold_grammar::asm_map::AsmMapper;
//! use marigold_grammar::node_join::NodeJoin;
//! use marigold_grammar::remap::Remapper;
//! use marigold_grammar::{marigold_generate, marigold_node_ids};
//!
//! let src = "range(0, 5).map(double).return";
//! let program = marigold_generate(src).unwrap();
//! let nodes = marigold_node_ids(src, "demo");
//! let join = NodeJoin::new(&program.map, &nodes);
//! let map_fn = join.segments(&nodes[1].id).unwrap();
//! let part = &program.map.segments()[map_fn.segments[0]];
//! let before = &program.rust[..part.generated.start];
//! let line = before.matches('\n').count() + 1;
//! let column = part.generated.start - before.rfind('\n').map_or(0, |i| i + 1) + 1;
//!
//! let text = format!("f:\n\t.file 1 \"/w\" \"gen.rs\"\n\t.loc 1 {line} {column}\n\tnop\n\tnop\n");
//! let listing = parse(&text);
//! let is_generated = |file: &str| file == "/w/gen.rs";
//! let remapper = Remapper::new(&program, src, &is_generated);
//! let report = AsmMapper::new(&remapper, &|_: &str| false).map(&listing);
//!
//! let count = report.for_segments(&program, &map_fn.segments);
//! assert_eq!((count.exclusive, count.inclusive), (2, 2));
//! assert_eq!(report.viewer_lines(&listing, &program)[0].generated.as_ref().map(|r| r.start), Some(part.generated.start));
//! ```

use crate::asm::{AsmListing, AsmLoc, Dialect};
use crate::diagnostics::ByteRange;
use crate::emit::EmitRange;
use crate::line_index::LineIndex;
use crate::remap::{Located, Precision, Remapper, TraceColumnUnit, UnmappedReason};
use crate::source_map::{GeneratedProgram, SegmentKind};
use crate::viewer::AsmLine;
use serde::Serialize;
use std::collections::HashMap;

#[cfg(test)]
thread_local! {
    pub(crate) static LOCATES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    pub(crate) static VISITS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

#[cfg(test)]
fn visit(n: usize) {
    VISITS.with(|c| c.set(c.get() + n));
}

#[cfg(not(test))]
fn visit(_: usize) {}

/// Where an instruction came from. Serializes as an object tagged with `class`
/// (`{"class": "mapped"}`, `{"class": "generated_unmapped", "reason": "glue"}`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize)]
#[serde(tag = "class", rename_all = "snake_case")]
#[non_exhaustive]
pub enum RowClass {
    /// Located in a segment of the generated file.
    Mapped,
    /// Located in the generated file, but the remapper gives no Marigold range (glue, a line
    /// that mixes expressions, a position past the end, a stale map).
    GeneratedUnmapped {
        /// The remapper's reason.
        reason: UnmappedReason,
    },
    /// In another file of the program's crate: the wrapper around the generated code.
    Wrapper,
    /// In a library (the standard library, `futures`, `tokio`, ...).
    Library,
    /// Line 0: code the compiler made up.
    CompilerGenerated,
    /// No `.loc` applies to it.
    NoLocation,
    /// Its `.loc` names a file number that has no `.file`.
    UnknownFile,
}

/// An instruction and what it maps to.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct MappedRow {
    /// Its class.
    pub class: RowClass,
    /// The remapper's answer for rows in the generated file: present for
    /// [`RowClass::Mapped`] and [`RowClass::GeneratedUnmapped`], absent otherwise.
    pub located: Option<Located>,
}

/// How many instructions fell in each class. The fields add up to the number of rows.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct ClassCounts {
    /// [`RowClass::Mapped`].
    pub mapped: usize,
    /// [`RowClass::GeneratedUnmapped`].
    pub generated_unmapped: usize,
    /// [`RowClass::Wrapper`].
    pub wrapper: usize,
    /// [`RowClass::Library`].
    pub library: usize,
    /// [`RowClass::CompilerGenerated`].
    pub compiler_generated: usize,
    /// [`RowClass::NoLocation`].
    pub no_location: usize,
    /// [`RowClass::UnknownFile`].
    pub unknown_file: usize,
}

impl ClassCounts {
    /// The sum of all classes, which is the number of instructions.
    pub fn total(&self) -> usize {
        self.mapped
            + self.generated_unmapped
            + self.wrapper
            + self.library
            + self.compiler_generated
            + self.no_location
            + self.unknown_file
    }
}

/// Instructions attributed to one segment.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct SegmentCount {
    /// Instructions whose innermost segment is this one.
    pub exclusive: usize,
    /// `exclusive` plus the same for every descendant.
    pub inclusive: usize,
}

/// A maximal run of consecutive instructions (no other instruction between them) of one
/// symbol, all attributed to the same segment.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct InstructionRun {
    /// Index into [`AsmListing::symbols`].
    pub symbol: Option<usize>,
    /// Index of the first row in [`AsmListing::rows`].
    pub first_row: usize,
    /// Index of the last row (inclusive).
    pub last_row: usize,
    /// Line of the first row in the `.s` file.
    pub first_line: usize,
    /// Line of the last row.
    pub last_line: usize,
}

impl InstructionRun {
    /// Number of instructions in the run.
    pub fn instructions(&self) -> usize {
        self.last_row - self.first_row + 1
    }
}

/// The result of mapping a listing.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmReport {
    /// One entry per row of the listing, in order.
    pub rows: Vec<MappedRow>,
    /// Totals by class.
    pub counts: ClassCounts,
    /// Why generated-file rows are unmapped, first seen first; the counts add up to
    /// [`ClassCounts::generated_unmapped`].
    pub unmapped_reasons: Vec<UnmappedCount>,
    /// One entry per segment of the source map, same order (and so the same indexes as the
    /// segments of the emit document).
    pub segments: Vec<SegmentCount>,
    /// The parser cut its input ([`crate::asm::AsmStats::truncated`]): every number here is
    /// that of a prefix of the listing.
    pub truncated: bool,
}

/// Maps listings with a [`Remapper`].
///
/// ```
/// use marigold_grammar::asm::parse;
/// use marigold_grammar::asm_map::{AsmMapper, RowClass};
/// use marigold_grammar::marigold_generate;
/// use marigold_grammar::remap::Remapper;
///
/// let src = "fn f(x: i32) -> i32 { x }\nrange(0, 1).map(f).return";
/// let program = marigold_generate(src).unwrap();
/// let at = program.rust.find("{ x }").unwrap() + 2;
/// let line = program.rust[..at].matches('\n').count() + 1;
/// let col = at - program.rust[..at].rfind('\n').map_or(0, |i| i + 1) + 1;
/// let s = format!("f:\n\t.file 1 \"/w\" \"src/gen.rs\"\n\t.loc 1 {line} {col}\n\tretq\n\t.loc 1 0 0\n\tud2\n");
/// let listing = parse(&s);
/// let is_generated = |file: &str| file == "/w/src/gen.rs";
/// let remapper = Remapper::new(&program, src, &is_generated);
/// let report = AsmMapper::new(&remapper, &|_: &str| false).map(&listing);
/// assert_eq!(report.rows[0].class, RowClass::Mapped);
/// assert_eq!(report.rows[1].class, RowClass::CompilerGenerated);
/// assert_eq!(report.counts.total(), listing.rows.len());
/// ```
pub struct AsmMapper<'r, 'a> {
    remapper: &'r Remapper<'a>,
    is_wrapper: &'r dyn Fn(&str) -> bool,
}

type Memo = HashMap<(u32, u32, u32), (RowClass, Option<Located>)>;

impl<'r, 'a> AsmMapper<'r, 'a> {
    /// Map with `remapper`. `is_wrapper` says which files that are not the generated file
    /// belong to the program's own crate (the `main.rs` around the generated code); it gets the
    /// path the listing's `.file` table holds ([`crate::asm::AsmFile::path`]).
    pub fn new(remapper: &'r Remapper<'a>, is_wrapper: &'r dyn Fn(&str) -> bool) -> Self {
        AsmMapper {
            remapper,
            is_wrapper,
        }
    }

    fn classify(
        &self,
        listing: &AsmListing<'_>,
        loc: &AsmLoc,
        memo: &mut Memo,
    ) -> (RowClass, Option<Located>) {
        let Some(file) = listing.file(loc.file) else {
            return (RowClass::UnknownFile, None);
        };
        if loc.line == 0 {
            return (RowClass::CompilerGenerated, None);
        }
        let key = (loc.file, loc.line, loc.column);
        if let Some(hit) = memo.get(&key) {
            return hit.clone();
        }
        #[cfg(test)]
        LOCATES.with(|c| c.set(c.get() + 1));
        let column = (loc.column != 0).then_some(loc.column as usize);
        let located = self.remapper.locate(
            &file.path,
            loc.line as usize,
            column,
            TraceColumnUnit::Bytes,
        );
        let answer = match located.precision {
            Precision::Unmapped {
                reason: UnmappedReason::ForeignFile,
            } => {
                if (self.is_wrapper)(&file.path) {
                    (RowClass::Wrapper, None)
                } else {
                    (RowClass::Library, None)
                }
            }
            Precision::Unmapped { reason } => {
                (RowClass::GeneratedUnmapped { reason }, Some(located))
            }
            _ => (RowClass::Mapped, Some(located)),
        };
        memo.insert(key, answer.clone());
        answer
    }

    /// Map every row of `listing`. The [`Remapper::locate`] of a `(file, line, column)` runs
    /// once however many instructions share it.
    pub fn map(&self, listing: &AsmListing<'_>) -> AsmReport {
        let program = self.remapper.program();
        let n = program.map.segments().len();
        let mut memo = Memo::new();
        let mut rows = Vec::with_capacity(listing.rows.len());
        let mut counts = ClassCounts::default();
        let mut reasons: Vec<UnmappedCount> = Vec::new();
        let mut exclusive = vec![0usize; n];
        for row in &listing.rows {
            let (class, located) = match &row.loc {
                None => (RowClass::NoLocation, None),
                Some(loc) => self.classify(listing, loc, &mut memo),
            };
            match class {
                RowClass::Mapped => {
                    counts.mapped += 1;
                    let index = located
                        .as_ref()
                        .and_then(|l| l.segment.as_ref())
                        .map(|s| s.index);
                    if let Some(slot) = index.and_then(|i| exclusive.get_mut(i)) {
                        *slot += 1;
                    }
                }
                RowClass::GeneratedUnmapped { reason } => {
                    counts.generated_unmapped += 1;
                    match reasons.iter_mut().find(|u| u.reason == reason) {
                        Some(u) => u.instructions += 1,
                        None => reasons.push(UnmappedCount {
                            reason,
                            instructions: 1,
                        }),
                    }
                }
                RowClass::Wrapper => counts.wrapper += 1,
                RowClass::Library => counts.library += 1,
                RowClass::CompilerGenerated => counts.compiler_generated += 1,
                RowClass::NoLocation => counts.no_location += 1,
                RowClass::UnknownFile => counts.unknown_file += 1,
            }
            rows.push(MappedRow { class, located });
        }
        let mut inclusive = exclusive.clone();
        for i in (0..n).rev() {
            if let Some(p) = program.map.parent(i) {
                inclusive[p] += inclusive[i];
            }
        }
        let segments = exclusive
            .iter()
            .zip(&inclusive)
            .map(|(&exclusive, &inclusive)| SegmentCount {
                exclusive,
                inclusive,
            })
            .collect();
        AsmReport {
            rows,
            counts,
            unmapped_reasons: reasons,
            segments,
            truncated: listing.stats.truncated,
        }
    }
}

/// How [`AsmReport::rows_for_source`] compares ranges.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum SourceMatch {
    /// The row's Marigold range lies inside the query.
    Within,
    /// The row's Marigold range shares a byte with the query.
    Overlapping,
}

impl AsmReport {
    fn segment_of(&self, row: usize) -> Option<usize> {
        let mapped = self.rows.get(row)?;
        if mapped.class != RowClass::Mapped {
            return None;
        }
        mapped.located.as_ref()?.segment.as_ref().map(|s| s.index)
    }

    fn mapped_range(&self, row: usize) -> Option<ByteRange> {
        let mapped = self.rows.get(row)?;
        if mapped.class != RowClass::Mapped {
            return None;
        }
        Some(mapped.located.as_ref()?.marigold?.range)
    }

    /// The runs of instructions attributed to `segment`: only those whose innermost segment is
    /// `segment` when `inclusive` is false, those whose innermost segment is `segment` or inside
    /// it when true. `program` is the program the report was made for. Runs come in row order;
    /// two runs are never adjacent within one symbol.
    pub fn runs(
        &self,
        listing: &AsmListing<'_>,
        program: &GeneratedProgram,
        segment: usize,
        inclusive: bool,
    ) -> Vec<InstructionRun> {
        self.runs_where(listing, |i| {
            let Some(mut at) = self.segment_of(i) else {
                return false;
            };
            loop {
                if at == segment {
                    return true;
                }
                if !inclusive {
                    return false;
                }
                match program.map.parent(at) {
                    Some(p) => at = p,
                    None => return false,
                }
            }
        })
    }

    /// The runs of instructions whose Marigold range matches `range`, for the question "which
    /// machine code did this part of the program become?". A row matches when the range it was
    /// mapped to ([`Located::marigold`]) lies inside `range` ([`SourceMatch::Within`]) or overlaps
    /// it ([`SourceMatch::Overlapping`]; a zero-width `range` is the byte at its start, like
    /// [`crate::source_map::SourceMap::generated_for_source`]). Rows that are not
    /// [`RowClass::Mapped`] are never selected.
    ///
    /// This answers from the range each instruction was *placed at*, so the instructions of the
    /// statement around a part are found too. (`SourceMap::generated_for_source_innermost`
    /// returns only leaf segments and misses the instructions that carry the location of the
    /// enclosing statement.)
    pub fn rows_for_source(
        &self,
        listing: &AsmListing<'_>,
        range: ByteRange,
        how: SourceMatch,
    ) -> Vec<InstructionRun> {
        self.runs_where(listing, |i| {
            let Some(r) = self.mapped_range(i) else {
                return false;
            };
            match how {
                SourceMatch::Within => range.start <= r.start && r.end <= range.end,
                SourceMatch::Overlapping => {
                    let (q_start, q_end) = if range.start == range.end {
                        (range.start, range.start.saturating_add(1))
                    } else {
                        (range.start, range.end)
                    };
                    if r.start == r.end {
                        q_start <= r.start && r.start < q_end
                    } else {
                        r.start < q_end && q_start < r.end
                    }
                }
            }
        })
    }

    /// The instructions of a set of segments, for example the ones [`crate::node_join::NodeJoin`]
    /// gives for a node (two for `write_file`). `exclusive` sums the exclusive counts; `inclusive`
    /// counts each instruction once, so a listed segment that lies inside another listed segment
    /// adds nothing. Indexes that are not in the report and repeated indexes are ignored.
    pub fn for_segments(&self, program: &GeneratedProgram, segments: &[usize]) -> SegmentCount {
        let mut listed: Vec<usize> = segments
            .iter()
            .copied()
            .filter(|&i| i < self.segments.len())
            .collect();
        listed.sort_unstable();
        listed.dedup();
        let mut total = SegmentCount::default();
        for &i in &listed {
            total.exclusive += self.segments[i].exclusive;
            let mut above = program.map.parent(i);
            let mut covered = false;
            while let Some(p) = above {
                if listed.binary_search(&p).is_ok() {
                    covered = true;
                    break;
                }
                above = program.map.parent(p);
            }
            if !covered {
                total.inclusive += self.segments[i].inclusive;
            }
        }
        total
    }

    /// The lines for the assembly pane of [`crate::viewer`]: one per instruction of `listing`,
    /// its text as in the file (with its trailing comment) and, for a [`RowClass::Mapped`]
    /// instruction, the byte range of the generated Rust of its innermost segment. Every other
    /// class has no range: the viewer only marks what it can place. The ranges are those of
    /// `program`, which is [`crate::emit::EmitDocument::rust`] of the document the page shows.
    ///
    /// The viewer marks a line when its range *overlaps* the focused one, so focusing a segment
    /// also marks the instructions of the segments that enclose it, and those of its twin and
    /// the twin's enclosing segments (see the module documentation): a superset of
    /// [`SegmentCount::inclusive`]. Use [`runs`](Self::runs) for the exact set.
    ///
    /// **Size.** One [`AsmLine`] (with its own `String`) is made for every row of `listing`, and
    /// the page embeds them all. A real build has tens of thousands of rows (a 30 MiB listing,
    /// 5.7 million rows, took 1.5 GB through `map`, [`AsmDocument::new`] and this method). Pass
    /// the listing of the functions to be shown, not of the whole crate.
    pub fn viewer_lines(
        &self,
        listing: &AsmListing<'_>,
        program: &GeneratedProgram,
    ) -> Vec<AsmLine> {
        let segments = program.map.segments();
        listing
            .rows
            .iter()
            .enumerate()
            .map(|(i, row)| {
                let generated = self
                    .segment_of(i)
                    .and_then(|s| segments.get(s))
                    .map(|s| s.generated.start..s.generated.end);
                AsmLine::new(row.text, generated)
            })
            .collect()
    }

    fn runs_where(
        &self,
        listing: &AsmListing<'_>,
        mut keep: impl FnMut(usize) -> bool,
    ) -> Vec<InstructionRun> {
        let mut runs: Vec<InstructionRun> = Vec::new();
        for (i, row) in listing.rows.iter().enumerate() {
            if !keep(i) {
                continue;
            }
            match runs.last_mut() {
                Some(last) if last.last_row + 1 == i && last.symbol == row.symbol => {
                    last.last_row = i;
                    last.last_line = row.line;
                }
                _ => runs.push(InstructionRun {
                    symbol: row.symbol,
                    first_row: i,
                    last_row: i,
                    first_line: row.line,
                    last_line: row.line,
                }),
            }
        }
        runs
    }

    /// The exclusive runs of every segment in one pass over the rows.
    fn exclusive_runs(&self, listing: &AsmListing<'_>) -> Vec<Vec<InstructionRun>> {
        let mut by_segment: Vec<Vec<InstructionRun>> = vec![Vec::new(); self.segments.len()];
        for (i, row) in listing.rows.iter().enumerate() {
            visit(1);
            let Some(runs) = self.segment_of(i).and_then(|s| by_segment.get_mut(s)) else {
                continue;
            };
            match runs.last_mut() {
                Some(last) if last.last_row + 1 == i && last.symbol == row.symbol => {
                    last.last_row = i;
                    last.last_line = row.line;
                }
                _ => runs.push(InstructionRun {
                    symbol: row.symbol,
                    first_row: i,
                    last_row: i,
                    first_line: row.line,
                    last_line: row.line,
                }),
            }
        }
        by_segment
    }
}

/// One mapped segment in an [`AsmDocument`].
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmSegment {
    /// Index into the `segments` of the emit document of the same program.
    pub segment: usize,
    /// Its kind.
    pub kind: SegmentKind,
    /// Its Marigold source.
    pub source: EmitRange,
    /// Its generated Rust, as in the emit document (`kind`, `source` and `generated` together
    /// show that the document is paired with the right emit document).
    pub generated: EmitRange,
    /// Instructions whose innermost segment this is.
    pub exclusive: usize,
    /// Those and the ones of its descendants.
    pub inclusive: usize,
    /// The runs of exclusive instructions.
    pub runs: Vec<AsmRun>,
}

/// A run of instructions in an [`AsmDocument`].
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmRun {
    /// The symbol as in the file.
    pub symbol: Option<String>,
    /// The symbol demangled, when the caller could.
    pub demangled: Option<String>,
    /// First line in the `.s` file.
    pub first_line: usize,
    /// Last line in the `.s` file.
    pub last_line: usize,
    /// How many instructions.
    pub instructions: usize,
    /// How precise the placement is: the least precise of the run's instructions
    /// ([`Precision::Exact`] is better than [`Precision::Segment`], which is better than
    /// [`Precision::Expression`]).
    pub precision: Precision,
    /// The instruction texts.
    pub text: Vec<String>,
}

/// One symbol in an [`AsmDocument`].
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmSymbolSummary {
    /// As in the file.
    pub name: String,
    /// Demangled, when the caller could.
    pub demangled: Option<String>,
    /// Instructions under it.
    pub instructions: usize,
    /// Of those, how many are [`RowClass::Mapped`].
    pub mapped: usize,
}

/// A reason and how many rows.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct UnmappedCount {
    /// Why.
    pub reason: UnmappedReason,
    /// How many.
    pub instructions: usize,
}

impl UnmappedCount {
    /// `instructions` rows that are unmapped for `reason`.
    pub fn new(reason: UnmappedReason, instructions: usize) -> UnmappedCount {
        UnmappedCount {
            reason,
            instructions,
        }
    }
}

/// How well the parser understood the listing; the counters of [`crate::asm::AsmStats`] that say
/// whether the mapping can be trusted. `lines` and `locs` are totals; the other four counters
/// (`bad_locs`, `bad_files`, `conflicting_files`, `unrecognized_lines`) are zero for the
/// assembly of a compiler.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct ParseCounts {
    /// Lines in the text that was read.
    pub lines: usize,
    /// Valid `.loc` / `.cv_loc` directives.
    pub locs: usize,
    /// Invalid `.loc` directives (their locations are missing from the rows).
    pub bad_locs: usize,
    /// Invalid `.file` directives.
    pub bad_files: usize,
    /// `.file` directives that disagree with an earlier one.
    pub conflicting_files: usize,
    /// Lines that are none of: blank, comment, label, directive, instruction.
    pub unrecognized_lines: usize,
}

/// The `asm` document: what a viewer needs for the machine-code column.
///
/// Version 1, separate from the emit document (whose version 1 does not change): a viewer joins
/// the two by segment index. Keys: `version`, `dialect`, `target`, `profile`, `truncated`,
/// `parse`, `totals`, `unmapped_reasons`, `segments`, `symbols`; the keys of each part are the
/// fields of the structs below. **`truncated` true means that the parser cut its input
/// ([`crate::asm::MAX_INPUT_BYTES`]) and every number is that of a prefix of the listing**;
/// `parse` counts the lines and locations the parser read and what it did not understand (its
/// `bad_locs`, `bad_files`, `conflicting_files` and `unrecognized_lines` are zero for the
/// assembly of a compiler). Counts are integers, ranges are [`EmitRange`]s like the ones of the
/// emit document. `segments` lists only segments with at least one instruction (inclusive), in
/// segment order. `totals` add up to the number of instructions and `unmapped_reasons` to
/// `totals.generated_unmapped`.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct AsmDocument {
    /// Always 1.
    pub version: u32,
    /// The directive family.
    pub dialect: Dialect,
    /// The target triple, if known.
    pub target: Option<String>,
    /// `release` or `debug`, if known.
    pub profile: Option<String>,
    /// The listing was cut at the parser's input limit: the mapping is partial.
    pub truncated: bool,
    /// What the parser did not understand.
    pub parse: ParseCounts,
    /// Counts by class.
    pub totals: ClassCounts,
    /// Why generated rows are unmapped.
    pub unmapped_reasons: Vec<UnmappedCount>,
    /// Segments with at least one instruction, in segment order.
    pub segments: Vec<AsmSegment>,
    /// Every symbol, in file order.
    pub symbols: Vec<AsmSymbolSummary>,
}

fn precision_rank(p: Precision) -> u8 {
    match p {
        Precision::Exact => 0,
        Precision::Segment => 1,
        _ => 2,
    }
}

impl AsmDocument {
    /// Build the document for `report`, which must be the result of mapping `listing` with a
    /// remapper of `program` and `source`. `demangle` turns a symbol into readable text, or
    /// declines; the grammar crate has no demangler of its own. Work is linear in the number of
    /// rows and segments.
    pub fn new(
        listing: &AsmListing<'_>,
        report: &AsmReport,
        program: &GeneratedProgram,
        source: &str,
        target: Option<&str>,
        profile: Option<&str>,
        demangle: &dyn Fn(&str) -> Option<String>,
    ) -> AsmDocument {
        let index = LineIndex::new(source);
        let rust_index = LineIndex::new(&program.rust);
        let name_of = |s: Option<usize>| {
            s.and_then(|i| listing.symbols.get(i))
                .map(|s| s.name.clone())
        };
        let demangled_of = |s: Option<usize>| {
            s.and_then(|i| listing.symbols.get(i))
                .and_then(|s| demangle(&s.name))
        };
        let all_runs = report.exclusive_runs(listing);
        let mut segments = Vec::new();
        for (i, count) in report.segments.iter().enumerate() {
            if count.inclusive == 0 {
                continue;
            }
            let Some(segment) = program.map.segments().get(i) else {
                continue;
            };
            let runs = all_runs[i]
                .iter()
                .map(|run| {
                    let precision = (run.first_row..=run.last_row)
                        .filter_map(|r| report.rows.get(r)?.located.as_ref())
                        .map(|l| l.precision)
                        .max_by_key(|p| precision_rank(*p))
                        .expect("every row of a run is a mapped row and has a location");
                    AsmRun {
                        symbol: name_of(run.symbol),
                        demangled: demangled_of(run.symbol),
                        first_line: run.first_line,
                        last_line: run.last_line,
                        instructions: run.instructions(),
                        precision,
                        text: listing.rows[run.first_row..=run.last_row]
                            .iter()
                            .map(|r| r.text.to_string())
                            .collect(),
                    }
                })
                .collect();
            segments.push(AsmSegment {
                segment: i,
                kind: segment.kind,
                source: EmitRange::new(segment.source, &index),
                generated: EmitRange::new(segment.generated, &rust_index),
                exclusive: count.exclusive,
                inclusive: count.inclusive,
                runs,
            });
        }
        let mut symbols: Vec<AsmSymbolSummary> = listing
            .symbols
            .iter()
            .map(|s| AsmSymbolSummary {
                name: s.name.clone(),
                demangled: demangle(&s.name),
                instructions: s.instructions,
                mapped: 0,
            })
            .collect();
        for (row, mapped) in listing.rows.iter().zip(&report.rows) {
            visit(1);
            if let (Some(s), RowClass::Mapped) = (row.symbol, mapped.class) {
                if let Some(summary) = symbols.get_mut(s) {
                    summary.mapped += 1;
                }
            }
        }
        AsmDocument {
            version: 1,
            dialect: listing.dialect,
            target: target.map(str::to_string),
            profile: profile.map(str::to_string),
            truncated: report.truncated,
            parse: ParseCounts {
                lines: listing.stats.lines,
                locs: listing.stats.locs,
                bad_locs: listing.stats.bad_locs,
                bad_files: listing.stats.bad_files,
                conflicting_files: listing.stats.conflicting_files,
                unrecognized_lines: listing.stats.unrecognized_lines,
            },
            totals: report.counts.clone(),
            unmapped_reasons: report.unmapped_reasons.clone(),
            segments,
            symbols,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::asm::parse;
    use crate::marigold_generate;
    use crate::remap::SegmentRef;

    fn hand_listing(locations: &[(u32, usize, usize)], repeat: usize) -> String {
        let mut text =
            String::from("f:\n\t.file 1 \"/g\" \"gen.rs\"\n\t.file 2 \"/g\" \"main.rs\"\n");
        for &(file, line, column) in locations {
            text.push_str(&format!("\t.loc {file} {line} {column}\n"));
            for _ in 0..repeat {
                text.push_str("\tnop\n");
            }
        }
        text
    }

    #[test]
    fn locate_work_is_bounded_by_distinct_locations() {
        let src = "range(0, 3).map(double).return";
        let program = marigold_generate(src).unwrap();
        let locations = [
            (1, 1, 1),
            (1, 2, 5),
            (1, 3, 0),
            (1, 3, 0),
            (2, 1, 1),
            (1, 1, 1),
            (1, 0, 0),
            (9, 1, 1),
        ];
        let text = hand_listing(&locations, 40);
        let listing = parse(&text);
        let is_generated = |f: &str| f == "/g/gen.rs";
        let remapper = Remapper::new(&program, src, &is_generated);
        LOCATES.with(|c| c.set(0));
        let report = AsmMapper::new(&remapper, &|f: &str| f == "/g/main.rs").map(&listing);
        assert_eq!(listing.rows.len(), 8 * 40);
        assert_eq!(report.counts.total(), 8 * 40);
        assert_eq!(
            LOCATES.with(|c| c.get()),
            4,
            "(1,1,1), (1,2,5), (1,3,0) and (2,1,1); line 0 and the unknown file need no locate"
        );
    }

    #[test]
    fn the_document_visits_each_row_a_fixed_number_of_times() {
        let src = "range(0, 3).map(double).return";
        let program = marigold_generate(src).unwrap();
        let starts: Vec<(u32, usize, usize)> = program
            .map
            .segments()
            .iter()
            .map(|s| {
                let before = &program.rust[..s.generated.start];
                (
                    1,
                    before.matches('\n').count() + 1,
                    s.generated.start - before.rfind('\n').map_or(0, |i| i + 1) + 1,
                )
            })
            .collect();
        let is_generated = |f: &str| f == "/g/gen.rs";
        let remapper = Remapper::new(&program, src, &is_generated);
        let mut visits = Vec::new();
        for repeat in [3, 6, 12] {
            let text = hand_listing(&starts, repeat);
            let listing = parse(&text);
            let report = AsmMapper::new(&remapper, &|_: &str| false).map(&listing);
            assert!(report.counts.mapped > 0);
            VISITS.with(|c| c.set(0));
            let _ = AsmDocument::new(&listing, &report, &program, src, None, None, &|_| None);
            visits.push((listing.rows.len(), VISITS.with(|c| c.get())));
        }
        for &(rows, counted) in &visits {
            assert_eq!(
                counted,
                2 * rows,
                "one pass for the runs, one for the symbols"
            );
        }
        assert!(visits[2].0 > visits[0].0 * 3, "{visits:?}");
    }

    #[test]
    fn a_run_is_as_precise_as_its_least_precise_row() {
        let located = |precision| Located {
            marigold: None,
            precision,
            segment: Some(SegmentRef {
                index: 0,
                kind: SegmentKind::ReturningStream,
                expr_index: 0,
                name: None,
            }),
        };
        let src = "range(0, 3).return";
        let program = marigold_generate(src).unwrap();
        let listing = parse("f:\n\tnop\n\tnop\n\tnop\n");
        let mut report = AsmReport {
            rows: Vec::new(),
            counts: ClassCounts::default(),
            unmapped_reasons: Vec::new(),
            segments: vec![
                SegmentCount {
                    exclusive: 3,
                    inclusive: 3
                };
                program.map.segments().len()
            ],
            truncated: false,
        };
        let sets = [
            (
                [Precision::Exact, Precision::Exact, Precision::Exact],
                Precision::Exact,
            ),
            (
                [Precision::Exact, Precision::Segment, Precision::Exact],
                Precision::Segment,
            ),
            (
                [Precision::Segment, Precision::Exact, Precision::Expression],
                Precision::Expression,
            ),
            (
                [Precision::Expression, Precision::Exact, Precision::Segment],
                Precision::Expression,
            ),
        ];
        for (precisions, want) in sets {
            report.rows = precisions
                .iter()
                .map(|&p| MappedRow {
                    class: RowClass::Mapped,
                    located: Some(located(p)),
                })
                .collect();
            let document =
                AsmDocument::new(&listing, &report, &program, src, None, None, &|_| None);
            let run = &document.segments[0].runs[0];
            assert_eq!(
                (run.instructions, run.precision),
                (3, want),
                "{precisions:?}"
            );
        }
    }

    #[test]
    fn a_row_that_is_not_mapped_is_never_attributed_to_a_segment() {
        let src = "range(0, 3).return";
        let program = marigold_generate(src).unwrap();
        let listing = parse("f:\n\tnop\n\tnop\n");
        let segment = Some(SegmentRef {
            index: 0,
            kind: SegmentKind::ReturningStream,
            expr_index: 0,
            name: None,
        });
        let row = |class| MappedRow {
            class,
            located: Some(Located {
                marigold: None,
                precision: Precision::Unmapped {
                    reason: UnmappedReason::Glue,
                },
                segment: segment.clone(),
            }),
        };
        let report = AsmReport {
            rows: vec![
                row(RowClass::GeneratedUnmapped {
                    reason: UnmappedReason::Glue,
                }),
                row(RowClass::Library),
            ],
            counts: ClassCounts::default(),
            unmapped_reasons: Vec::new(),
            segments: vec![SegmentCount::default(); program.map.segments().len()],
            truncated: false,
        };
        assert!(report.runs(&listing, &program, 0, true).is_empty());
        assert!(report
            .viewer_lines(&listing, &program)
            .iter()
            .all(|l| l.generated.is_none()));
    }
}
