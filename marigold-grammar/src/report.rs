//! Turn mapped rustc diagnostics into reports for the people and agents who write Marigold.
//!
//! [`crate::remap`] says where in the Marigold source a rustc diagnostic about the generated
//! Rust belongs, and how far to trust that. This module decides what to show: it renders a
//! slice of [`MappedDiagnostic`] as text for a terminal ([`Report::render_human`]) or as a
//! versioned JSON document ([`Report::json_string`]). Everything here is pure computation on
//! the values you pass in: nothing is printed, read, spawned or timed, and the module compiles
//! for `wasm32`. The caller (the `marigold build` command, an editor, a test) owns files,
//! processes, streams, terminal detection and exit codes.
//!
//! Only diagnostics of a generated Rust file that rustc compiled from [`crate::marigold_generate`]
//! output can be mapped. Code that is expanded by the `m!()` macro inside a user's own crate is
//! not mappable: rustc points into the macro call, which the remapper reports as unmapped, and
//! this module then says so (`no source location`) instead of inventing a position.
//!
//! # Progressive disclosure
//!
//! Every diagnostic can be shown at four levels ([`Detail`]), each adding to the one before:
//!
//! 0. `summary`: one line with the code, a title in Marigold terms, the location and an id.
//! 1. `snippet`: the Marigold source lines with the exact marks and labels, the construct the
//!    problem is in (for example ``in `.map(undefined_fn)` of the returned stream at 2:1``) and,
//!    where a rule knows the Marigold meaning, a sentence of help.
//! 2. `context`: rustc's notes and help, the edit it proposes (only when it was proven to apply
//!    to the Marigold source), how precisely the location was found, and the generated Rust.
//! 3. `raw`: rustc's own text about the generated Rust, verbatim.
//!
//! The output always says what was left out and prints the command that shows it. Diagnostics
//! that only describe generated glue ([`MappedDiagnostic::likely_generated_noise`], and the repeated "echo" of a
//! type error that rustc reports a second time inside a generated cast) are hidden but counted,
//! never dropped silently: [`Report::counts`] includes them so a build with a hidden error still
//! fails.
//!
//! # Honest positions
//!
//! A location is printed only if a span of the diagnostic has a Marigold range. An exact span is
//! underlined with `^` (primary) or `-` (secondary); a span that only reaches the whole construct
//! or expression it was generated from is underlined with `~` and tagged (`whole construct`);
//! a diagnostic without any range says `(no source location: <reason>)`. Columns are 1-based and
//! count Unicode scalar values, like `marigold check`; byte offsets in the JSON are into the
//! source text given in [`ReportContext`].
//!
//! # Identifiers
//!
//! Diagnostics are numbered `d1`, `d2`, ... in a canonical order (visible before hidden, errors
//! before warnings, then by position, code and message), independent of the order rustc printed
//! them in and of every [`RenderOptions`] field, so an id printed in one run selects the same
//! diagnostic in the next. Ids are ordinals, not fingerprints: they are stable for the same
//! compiler output and the same source, not across source edits.
//!
//! # JSON
//!
//! [`Report::json_string`] returns one document, schema version [`REPORT_SCHEMA_VERSION`] (1).
//! Consumers must check `version`, ignore keys they do not know and treat unknown `kind`,
//! `reason` and `why` strings as opaque. Keys of the deeper levels are absent, not `null`, below
//! those levels; `null` appears only where the list below says so. The key sets are pinned by the
//! tests of this crate. Adding a key needs no version bump; removing or renaming one, or changing
//! a unit, bumps `version`.
//!
//! ```text
//! Document := {
//!   "version": 1,
//!   "file": string,
//!   "detail": { "level": 0..3, "name": "summary" | "snippet" | "context" | "raw" },
//!   "counts": { "errors", "warnings", "other", "shown", "hidden_noise", "hidden_echo",
//!               "omitted", "filtered", "meta": integer },
//!   "diagnostics": [Diagnostic],
//!   "hidden": [ { "id": string, "reason": "generated_noise" | "generated_echo" } ],
//!   "unknown_ids": [string],
//!   "disclosure": { "next": [Hint] } }
//!
//! Diagnostic, always := {
//!   "id", "level", "code": string | null, "title", "rustc_message",
//!   "location": Location | null, "unmapped": string | null, "repeats": integer,
//!   "disclosure": { "level": 0..3, "next": [Hint] } }
//!   + level >= 1: "snippet": [ { "line", "text", ["text_start_column", "text_end_column"],
//!                    "annotations": [ { "role", "start_column", "end_line", "end_column",
//!                                       "marks": "exact" | "approximate", "label" } ] } ],
//!                 "construct": null | { "sentence", "path": [ { "kind", "name", "text", "range" } ] },
//!                 "explanation": null | { "rule", "help" },
//!                 "same_cause_as": string | null, "echoes": integer, "echo_of": string | null
//!   + level >= 2: "provenance": { "precision", "reason", "segment", "via_macro" },
//!                 "related": [Location],
//!                 "notes": [ { "level", "message", "depth", "location" } ],
//!                 "suggestions": [ { "message", "applicable", "applicability", "alternatives",
//!                                    "parts": [ { "range", "old", "replacement" } ] } ],
//!                 "generated": null | { "file", "line", "column", "text" }
//!   + level 3:    "rendered": string | null
//!
//! Location := { "role": "primary" | "secondary" | "child", "label",
//!               "precision": "exact" | "segment" | "expression", "approximate": bool,
//!               "range": EmitRange }
//! Hint := { "why": "expand" | "show_hidden" | "expand_more" | "list_omitted",
//!           "detail": integer | null, "detail_name": string | null, "adds": [string],
//!           "args": [string], "command": string }
//! ```
//!
//! * Document: `file` is the display name given to the [`ReportContext`]; `detail` the level the
//!   document was rendered at; `hidden` lists the ids of diagnostics left out as generated noise
//!   or echoes; `unknown_ids` the `--only` ids that matched nothing; `disclosure` the hints for
//!   the whole document.
//! * Diagnostic: `id` is `d1`, `d2`, ...; `level` is rustc's level word; `code` the error or lint
//!   code; `location` where the diagnostic is, or `null` with `unmapped` naming the reason
//!   (`glue`, `foreign_file`, `no_span`, ...). `explanation` is the Marigold-specific rule that
//!   applied (`rule`, `help`), `construct` the chain of constructs the location is in,
//!   `same_cause_as` the id of the diagnostic to fix first, `echoes` how many repeats inside
//!   generated code were attributed to this diagnostic, `echo_of` the id of the diagnostic
//!   this one repeats (set only on an echo, and only when exactly one original matched),
//!   `provenance` how it was found, `related` the other locations, `notes` rustc's notes and
//!   help, `suggestions` its edits (`applicable` only when proven for the Marigold source),
//!   `generated` the generated Rust line, and `rendered` rustc's own text.
//! * `explanation.rule` is one of `undefined-function`, `undefined-stream-variable`,
//!   `stage-function-argument-type`, `stage-function-argument-count`,
//!   `stage-function-return-type` and `stream-variable-item-not-copy`. The set of rule ids is
//!   open: later versions add ids without a bump of `version`, so treat an id you do not know as
//!   opaque and keep using `help`.
//! * Annotation and location: `role` says primary, secondary or child; `marks` and
//!   `approximate` say whether the underline is exact; `precision` is `exact`, `segment` (the
//!   whole construct) or `expression`; `end_column` is one past the last column; `alternatives`
//!   counts other edits rustc offered instead of this one.
//! * Hint: `detail_name` is the level it goes to; `args` and `command` are what to run.
//! * `EmitRange` is [`crate::emit::EmitRange`]: byte offsets into the source of the
//!   [`ReportContext`] and 1-based line and column, columns counted in Unicode scalar values.
//! * `counts` mixes two units on purpose. `errors`, `warnings`, `other`, `hidden_noise` and
//!   `hidden_echo` count occurrences: a diagnostic rustc printed three times counts three times
//!   (`repeats` says so). `shown`, `omitted` and `filtered` count entries: the merged
//!   diagnostics of the document. `meta` counts rustc's bookkeeping records. The human footer
//!   speaks in occurrences.
//! * `diagnostics` holds the expanded entries, then the collapsed ones (shown as `summary`),
//!   in id order. `disclosure.level` is the level the entry is at; its `next` hints go to every
//!   deeper level, each with `args == ["--only", id, "--detail", detail_name]` (and a last
//!   `"--show-noise"` when the run had it, so that the re-run shows the same echoes) and
//!   `command == options.command + " " + args.join(" ")`.
//! * `snippet[].text` is the whole source line unless the line is longer than 2000 characters;
//!   then `text_start_column` and `text_end_column` (the first column and one past the last, in
//!   the numbering of `start_column`) say which columns of the line `text` holds. Annotation
//!   columns always refer to the whole line.
//! * Top-level hints: `show_hidden` (`--show-noise`) when something is hidden, `expand_more`
//!   (`--limit N`) when visible entries are not expanded, and `list_omitted` (`--detail summary
//!   --limit N`) when entries were left out of the list. Every hint keeps the options in effect
//!   (a non-default `--detail`, a non-default `--limit`, `--show-noise`) and changes only what it
//!   says, so running `command` does what `adds` claims.
//! * `title` is the title of the explanation rule if one applied, else the first line of rustc's
//!   message; `rustc_message` is rustc's text unchanged. Strings keep every character:
//!   [`Report::json_string`] writes control, bidirectional, invisible and private use characters
//!   as `\uXXXX` escapes (the parsed text is unchanged); [`Report::json_value`] holds the text
//!   as it is, for the caller to escape when it prints it.
//!
//! # Hint commands
//!
//! The hints print the flags of [`flags`] after [`RenderOptions::command`]: `--only d1,d3`
//! (comma-separated ids), `--detail summary|snippet|context|raw` (or `0`-`3`), `--limit N` and
//! `--show-noise`. These flags are not accepted by any command-line tool yet: `marigold build`
//! gains them in the follow-up (T6) that calls this module, and until then the hints are
//! documentation of what the caller must implement.
//!
//! The command-line parser of the caller must accept exactly this grammar, so that every printed
//! hint runs as printed:
//!
//! ```text
//! --only <id>[,<id>]...        ids are `d` and a number; the list is comma-separated, no blanks
//! --detail <name>              summary | snippet | context | raw, or the number 0 | 1 | 2 | 3
//! --limit <N>                  a non-negative integer
//! --show-noise                 no value
//! ```
//!
//! The flags come after `command` in this order: `--only`, `--detail`, `--limit`,
//! `--show-noise`; a flag that keeps the default is left out unless the hint needs it.
//! [`Detail::parse`] reads a `--detail` value and the constants of [`flags`] spell the names.
//!
//! # What the caller supplies
//!
//! * `RenderOptions::command` is the command line that was run, without the flags above. For
//!   the hints to be runnable it must carry everything the user needs to repeat the run: the
//!   path of the file, `--format json` when the JSON output was asked for, and so on. This
//!   module appends flags to it and does nothing else with it.
//! * The caller owns shell quoting (T6): `command` is printed and put in the JSON as given
//!   (the human output only escapes control characters and folds newlines to blanks), so a
//!   path with blanks must already be quoted in it.
//! * Paths in rustc's text are shown as rustc wrote them: `rendered` (level `raw`), `generated.file`
//!   and the paths in notes are not rewritten. Replace absolute paths of the build directory
//!   with stable ones before they reach this module (the caller normalises them); the golden
//!   files of this crate pass only because their fixtures were normalised by hand. The display
//!   name of the Marigold file comes from [`ReportContext::new`].
//! * The diagnostics come from [`crate::rustc_json::parse_messages`] through
//!   [`crate::remap::Remapper`]. The `errors` of the parsed messages (lines of the rustc stream
//!   that could not be read) are not part of a [`Report`] or of [`Report::counts`]: print them,
//!   and count them in the exit code, or a damaged stream looks like a clean build.
//! * The exit code comes from [`Report::counts`], never from what was shown: a hidden error
//!   still counts.
//!
//! # Example
//!
//! ```
//! use marigold_grammar::marigold_generate;
//! use marigold_grammar::remap::Remapper;
//! use marigold_grammar::report::{Detail, RenderOptions, Report, ReportContext};
//! use marigold_grammar::rustc_json::parse_messages;
//!
//! let src = "range(0, 3).map(missing).return";
//! let program = marigold_generate(src).unwrap();
//! let at = program.rust.find("missing").unwrap();
//! let stream = format!(
//!     "{{\"reason\":\"compiler-message\",\"message\":{{\"message\":\"cannot find value `missing` in this scope\",\"code\":{{\"code\":\"E0425\"}},\"level\":\"error\",\"children\":[],\"spans\":[{{\"file_name\":\"src/gen.rs\",\"byte_start\":{at},\"byte_end\":{},\"is_primary\":true,\"label\":\"not found in this scope\"}}]}}}}\n",
//!     at + "missing".len(),
//! );
//! let is_generated = |file: &str| file == "src/gen.rs";
//! let remapper = Remapper::new(&program, src, &is_generated);
//! let mapped: Vec<_> = parse_messages(&stream)
//!     .messages
//!     .iter()
//!     .map(|m| remapper.remap(&m.diagnostic))
//!     .collect();
//! let ctx = ReportContext::new(src, "prog.marigold", &program, "");
//! let report = Report::new(&ctx, &mapped);
//! assert_eq!(report.counts().errors, 1);
//! let text = report.render_human(&RenderOptions::default().with_detail(Detail::Summary));
//! assert!(text.starts_with("error[E0425]: function `missing` is not defined --> prog.marigold:1:"), "{text}");
//! let json = report.json_value(&RenderOptions::default());
//! assert_eq!(json["diagnostics"][0]["id"], "d1");
//! ```

use crate::diagnostics::ByteRange;
use crate::emit::EmitRange;
use crate::line_index::{ColumnUnit, LineIndex};
use crate::remap::{MappedDiagnostic, MappedSpan, Precision, SegmentRef, UnmappedReason};
use crate::rustc_json::Level;
use crate::source_map::{GeneratedProgram, SegmentKind};
use serde::Serialize;
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

/// The `"version"` key of the JSON document; bumped when a key is removed or renamed or a unit changes.
pub const REPORT_SCHEMA_VERSION: u32 = 1;
/// Narrowest terminal width honoured, in columns; narrower requests are widened to it.
pub const MIN_WIDTH: usize = 60;
/// Widest terminal width honoured, in columns; wider requests are narrowed to it.
pub const MAX_WIDTH: usize = 400;
/// Terminal width used by [`RenderOptions::default`], in columns.
pub const DEFAULT_WIDTH: usize = 80;
/// Number of diagnostics expanded to the requested detail by [`RenderOptions::default`].
pub const DEFAULT_LIMIT: usize = 3;
/// Most diagnostics listed as one-line entries after the expanded ones (at least [`RenderOptions::limit`]).
pub const MAX_COLLAPSED: usize = 20;
/// Most diagnostics expanded when ids are chosen with [`RenderOptions::only`]; the limit is ignored then.
pub const MAX_ONLY_EXPANDED: usize = 50;
/// Longest rustc message or note shown in the human output, in bytes; longer text ends in `[truncated]`.
pub(crate) const MAX_MESSAGE_BYTES: usize = 2048;
/// Longest rustc `rendered` text kept per diagnostic at [`Detail::Raw`], in bytes.
pub const MAX_RAW_BYTES: usize = 16 * 1024;
/// Most notes and help children shown per diagnostic; the rest are counted, not listed.
pub(crate) const MAX_NOTES: usize = 12;
/// Longest title shown in the human output, in bytes; longer titles end in `...`.
const MAX_TITLE_BYTES: usize = 1024;
/// Longest label shown under a mark in the human output, in bytes; longer labels end in `...`.
const MAX_LABEL_BYTES: usize = 512;
/// Longest name or type the explanation rules quote; a longer one means the rule does not apply.
const MAX_RULE_TEXT: usize = 120;
/// Most characters of a source line kept in the `text` of a JSON snippet line.
const MAX_JSON_LINE_COLS: usize = 2000;
/// Characters of context kept before the first annotation of a cut JSON snippet line.
const JSON_LINE_LEAD: usize = 200;
/// Columns of a title that tell whether two titles start alike.
const TITLE_START_COLS: usize = 28;
/// Longest piece of an edit that is quoted literally, in columns.
const MAX_EDIT_COLS: usize = 40;
/// Most annotations that are out of view on a cut line which get a row of their own.
const MAX_HIDDEN_ROWS: usize = 3;
/// Most labels of unmapped child spans that are added to a note.
const MAX_CHILD_LABELS: usize = 4;
/// Longest display name shown in a location, in columns.
const MAX_NAME_COLS: usize = 48;
/// Longest source excerpt in a construct step, in columns.
const MAX_TEXT_COLS: usize = 30;
/// Longest construct path followed, in segments.
const MAX_STEPS: usize = 8;
/// A span longer than this many extra lines is drawn on its first and last line only.
const MAX_MULTI_LINES: usize = 3;
/// Most lines the title of a diagnostic may wrap onto.
const MAX_HEADER_LINES: usize = 3;

/// The spellings of the command-line flags printed in hints.
///
/// The program that calls this module must accept exactly these flags, because the hints in
/// both outputs are literal commands to run next.
pub mod flags {
    /// Selects diagnostics by id (`--only d3`).
    pub const ONLY: &str = "--only";
    /// Chooses the [`super::Detail`] by name or number (`--detail context`).
    pub const DETAIL: &str = "--detail";
    /// Sets how many diagnostics are expanded (`--limit 5`).
    pub const LIMIT: &str = "--limit";
    /// Shows the hidden generated-code diagnostics (`--show-noise`).
    pub const SHOW_NOISE: &str = "--show-noise";
}

#[cfg(test)]
thread_local! {
    /// Source snippets built by the human renderer.
    pub(crate) static SNIPPETS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// Generated-Rust excerpts built by the human renderer.
    pub(crate) static EXCERPTS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// Characters materialised into a window.
    pub(crate) static CELLS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// Characters scanned to compute display columns.
    pub(crate) static SCANNED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// Characters examined while wrapping text.
    pub(crate) static WRAPPED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
    /// Candidate originals examined while matching echoes.
    pub(crate) static ECHO_PROBES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Adds to a work counter.
#[cfg(test)]
fn bump(c: &'static std::thread::LocalKey<std::cell::Cell<usize>>, n: usize) {
    c.with(|c| c.set(c.get() + n));
}

/// How much of each diagnostic is shown. Levels are ordered: each includes the one before.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
#[non_exhaustive]
pub enum Detail {
    /// Level 0: one line with code, title, location and id.
    Summary,
    /// Level 1: the Marigold source with marks and labels, the construct path and rule help.
    Snippet,
    /// Level 2: notes, edits, how the location was found and the generated Rust.
    Context,
    /// Level 3: rustc's own rendered text, verbatim, about the generated Rust.
    Raw,
}

impl Detail {
    /// Every level, shallowest first.
    pub const ALL: &'static [Detail] = &[
        Detail::Summary,
        Detail::Snippet,
        Detail::Context,
        Detail::Raw,
    ];

    /// The level as a number: 0 for `Summary` to 3 for `Raw`.
    pub fn number(self) -> u8 {
        self as u8
    }

    /// The level's name as used by `--detail` and in the JSON: `summary`, `snippet`, `context` or `raw`.
    pub fn name(self) -> &'static str {
        match self {
            Detail::Summary => "summary",
            Detail::Snippet => "snippet",
            Detail::Context => "context",
            Detail::Raw => "raw",
        }
    }

    /// Reads a level from its name or its number `0` to `3`; anything else is `None`.
    pub fn parse(s: &str) -> Option<Detail> {
        Detail::ALL
            .iter()
            .copied()
            .find(|d| s == d.name() || s.len() == 1 && s.as_bytes()[0] == b'0' + d.number())
    }

    /// The next deeper level, or `None` after `Raw`.
    pub fn deeper(self) -> Option<Detail> {
        Detail::ALL.get(self as usize + 1).copied()
    }

    /// The JSON keys this level adds to a diagnostic.
    fn adds(self) -> &'static [&'static str] {
        match self {
            Detail::Summary => &[],
            Detail::Snippet => &[
                "snippet",
                "construct",
                "explanation",
                "same_cause_as",
                "echoes",
                "echo_of",
            ],
            Detail::Context => &["generated", "provenance", "related", "notes", "suggestions"],
            Detail::Raw => &["rendered"],
        }
    }
}

/// How to render a [`Report`]. Construct with [`RenderOptions::default`] and the `with_*` methods.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct RenderOptions {
    /// Detail of the expanded diagnostics.
    pub detail: Detail,
    /// How many diagnostics are expanded; ignored when `only` is not empty.
    pub limit: usize,
    /// Emit ANSI colours in the human output (never in JSON).
    pub color: bool,
    /// Terminal width in columns, clamped to [`MIN_WIDTH`]..=[`MAX_WIDTH`].
    pub width: usize,
    /// Ids (`d1`, ...) to show instead of the first `limit`; unknown ids are reported.
    pub only: Vec<String>,
    /// List the hidden generated-code diagnostics like the others.
    pub show_noise: bool,
    /// The command that was run, without the flags of this module; hints append flags to it.
    ///
    /// It must carry the file path and `--format json` (or whatever else) the user needs for a
    /// printed hint to be runnable as printed. The caller owns shell quoting: the text is used
    /// as given, apart from the escaping of control characters and the folding of newlines in
    /// the human output. The JSON `command` of a hint is this text, a blank and the `args`
    /// joined by blanks.
    pub command: String,
}

impl Default for RenderOptions {
    fn default() -> Self {
        RenderOptions {
            detail: Detail::Snippet,
            limit: DEFAULT_LIMIT,
            color: false,
            width: DEFAULT_WIDTH,
            only: Vec::new(),
            show_noise: false,
            command: "marigold build".to_string(),
        }
    }
}

impl RenderOptions {
    /// Set the detail.
    #[must_use]
    pub fn with_detail(mut self, detail: Detail) -> Self {
        self.detail = detail;
        self
    }
    /// Set the limit.
    #[must_use]
    pub fn with_limit(mut self, limit: usize) -> Self {
        self.limit = limit;
        self
    }
    /// Set colour.
    #[must_use]
    pub fn with_color(mut self, color: bool) -> Self {
        self.color = color;
        self
    }
    /// Set the width.
    #[must_use]
    pub fn with_width(mut self, width: usize) -> Self {
        self.width = width;
        self
    }
    /// Set the id filter.
    #[must_use]
    pub fn with_only<I: IntoIterator<Item = S>, S: Into<String>>(mut self, only: I) -> Self {
        self.only = only.into_iter().map(Into::into).collect();
        self
    }
    /// Set show-noise.
    #[must_use]
    pub fn with_show_noise(mut self, show_noise: bool) -> Self {
        self.show_noise = show_noise;
        self
    }
    /// Set the command prefix that every hint starts with: the command that was run, with the
    /// file path and `--format json` if it was given, already shell-quoted, and without the
    /// flags of [`flags`].
    #[must_use]
    pub fn with_command(mut self, command: impl Into<String>) -> Self {
        self.command = command.into();
        self
    }

    /// The width clamped to the supported range.
    fn width(&self) -> usize {
        self.width.clamp(MIN_WIDTH, MAX_WIDTH)
    }
}

/// What the renderer needs to know about the program the diagnostics belong to.
#[derive(Debug, Clone, Copy)]
#[non_exhaustive]
pub struct ReportContext<'a> {
    /// The Marigold source the remapper was built for; all ranges and snippets refer to it.
    pub source: &'a str,
    /// The name shown in locations, usually the path as the user typed it.
    pub display_name: &'a str,
    /// The generated program the remapper was built for.
    pub generated: &'a GeneratedProgram,
    /// The text of the generated file before [`GeneratedProgram::rust`] (empty when the file is the generated Rust alone); it must be the string given to `Remapper::with_prefix`.
    pub prefix: &'a str,
}

impl<'a> ReportContext<'a> {
    /// Bundles what [`Report::new`] needs. A `prefix` that differs from the remapper's can only degrade the generated-Rust excerpt, never a Marigold position.
    pub fn new(
        source: &'a str,
        display_name: &'a str,
        generated: &'a GeneratedProgram,
        prefix: &'a str,
    ) -> Self {
        ReportContext {
            source,
            display_name,
            generated,
            prefix,
        }
    }
}

/// Colour classes of the human output.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Style {
    Error,
    Warning,
    Note,
    Help,
    Gutter,
    Secondary,
    Dim,
}

impl Style {
    /// The ANSI escape that starts this style.
    fn sgr(self) -> &'static str {
        match self {
            Style::Error => "\x1b[1;31m",
            Style::Warning => "\x1b[1;33m",
            Style::Note => "\x1b[1;36m",
            Style::Help => "\x1b[1;32m",
            Style::Gutter | Style::Secondary => "\x1b[1;34m",
            Style::Dim => "\x1b[2m",
        }
    }
}

/// One output line with the byte ranges of its coloured runs.
#[derive(Debug, Clone, Default)]
struct Line {
    text: String,
    marks: Vec<(usize, usize, Style)>,
}

impl Line {
    /// A line without colour.
    fn plain(s: impl Into<String>) -> Line {
        Line {
            text: s.into(),
            marks: Vec::new(),
        }
    }
    /// Appends text, colouring it when a style is given.
    fn push(&mut self, s: &str, style: Option<Style>) {
        let start = self.text.len();
        self.text.push_str(s);
        if let Some(style) = style {
            if !s.is_empty() {
                self.marks.push((start, self.text.len(), style));
            }
        }
    }
    /// Colours a byte range of the line.
    fn styled(mut self, from: usize, to: usize, style: Style) -> Line {
        self.marks.push((from, to, style));
        self
    }
}

/// Unicode 15.1 nonspacing and enclosing marks (general categories Mn and Me): no column.
const ZERO_WIDTH: &[(u32, u32)] = &[
    (0x300, 0x36F),
    (0x483, 0x489),
    (0x591, 0x5BD),
    (0x5BF, 0x5BF),
    (0x5C1, 0x5C2),
    (0x5C4, 0x5C5),
    (0x5C7, 0x5C7),
    (0x610, 0x61A),
    (0x64B, 0x65F),
    (0x670, 0x670),
    (0x6D6, 0x6DC),
    (0x6DF, 0x6E4),
    (0x6E7, 0x6E8),
    (0x6EA, 0x6ED),
    (0x711, 0x711),
    (0x730, 0x74A),
    (0x7A6, 0x7B0),
    (0x7EB, 0x7F3),
    (0x7FD, 0x7FD),
    (0x816, 0x819),
    (0x81B, 0x823),
    (0x825, 0x827),
    (0x829, 0x82D),
    (0x859, 0x85B),
    (0x898, 0x89F),
    (0x8CA, 0x8E1),
    (0x8E3, 0x902),
    (0x93A, 0x93A),
    (0x93C, 0x93C),
    (0x941, 0x948),
    (0x94D, 0x94D),
    (0x951, 0x957),
    (0x962, 0x963),
    (0x981, 0x981),
    (0x9BC, 0x9BC),
    (0x9C1, 0x9C4),
    (0x9CD, 0x9CD),
    (0x9E2, 0x9E3),
    (0x9FE, 0x9FE),
    (0xA01, 0xA02),
    (0xA3C, 0xA3C),
    (0xA41, 0xA42),
    (0xA47, 0xA48),
    (0xA4B, 0xA4D),
    (0xA51, 0xA51),
    (0xA70, 0xA71),
    (0xA75, 0xA75),
    (0xA81, 0xA82),
    (0xABC, 0xABC),
    (0xAC1, 0xAC5),
    (0xAC7, 0xAC8),
    (0xACD, 0xACD),
    (0xAE2, 0xAE3),
    (0xAFA, 0xAFF),
    (0xB01, 0xB01),
    (0xB3C, 0xB3C),
    (0xB3F, 0xB3F),
    (0xB41, 0xB44),
    (0xB4D, 0xB4D),
    (0xB55, 0xB56),
    (0xB62, 0xB63),
    (0xB82, 0xB82),
    (0xBC0, 0xBC0),
    (0xBCD, 0xBCD),
    (0xC00, 0xC00),
    (0xC04, 0xC04),
    (0xC3C, 0xC3C),
    (0xC3E, 0xC40),
    (0xC46, 0xC48),
    (0xC4A, 0xC4D),
    (0xC55, 0xC56),
    (0xC62, 0xC63),
    (0xC81, 0xC81),
    (0xCBC, 0xCBC),
    (0xCBF, 0xCBF),
    (0xCC6, 0xCC6),
    (0xCCC, 0xCCD),
    (0xCE2, 0xCE3),
    (0xD00, 0xD01),
    (0xD3B, 0xD3C),
    (0xD41, 0xD44),
    (0xD4D, 0xD4D),
    (0xD62, 0xD63),
    (0xD81, 0xD81),
    (0xDCA, 0xDCA),
    (0xDD2, 0xDD4),
    (0xDD6, 0xDD6),
    (0xE31, 0xE31),
    (0xE34, 0xE3A),
    (0xE47, 0xE4E),
    (0xEB1, 0xEB1),
    (0xEB4, 0xEBC),
    (0xEC8, 0xECE),
    (0xF18, 0xF19),
    (0xF35, 0xF35),
    (0xF37, 0xF37),
    (0xF39, 0xF39),
    (0xF71, 0xF7E),
    (0xF80, 0xF84),
    (0xF86, 0xF87),
    (0xF8D, 0xF97),
    (0xF99, 0xFBC),
    (0xFC6, 0xFC6),
    (0x102D, 0x1030),
    (0x1032, 0x1037),
    (0x1039, 0x103A),
    (0x103D, 0x103E),
    (0x1058, 0x1059),
    (0x105E, 0x1060),
    (0x1071, 0x1074),
    (0x1082, 0x1082),
    (0x1085, 0x1086),
    (0x108D, 0x108D),
    (0x109D, 0x109D),
    (0x135D, 0x135F),
    (0x1712, 0x1714),
    (0x1732, 0x1733),
    (0x1752, 0x1753),
    (0x1772, 0x1773),
    (0x17B4, 0x17B5),
    (0x17B7, 0x17BD),
    (0x17C6, 0x17C6),
    (0x17C9, 0x17D3),
    (0x17DD, 0x17DD),
    (0x180B, 0x180D),
    (0x180F, 0x180F),
    (0x1885, 0x1886),
    (0x18A9, 0x18A9),
    (0x1920, 0x1922),
    (0x1927, 0x1928),
    (0x1932, 0x1932),
    (0x1939, 0x193B),
    (0x1A17, 0x1A18),
    (0x1A1B, 0x1A1B),
    (0x1A56, 0x1A56),
    (0x1A58, 0x1A5E),
    (0x1A60, 0x1A60),
    (0x1A62, 0x1A62),
    (0x1A65, 0x1A6C),
    (0x1A73, 0x1A7C),
    (0x1A7F, 0x1A7F),
    (0x1AB0, 0x1ACE),
    (0x1B00, 0x1B03),
    (0x1B34, 0x1B34),
    (0x1B36, 0x1B3A),
    (0x1B3C, 0x1B3C),
    (0x1B42, 0x1B42),
    (0x1B6B, 0x1B73),
    (0x1B80, 0x1B81),
    (0x1BA2, 0x1BA5),
    (0x1BA8, 0x1BA9),
    (0x1BAB, 0x1BAD),
    (0x1BE6, 0x1BE6),
    (0x1BE8, 0x1BE9),
    (0x1BED, 0x1BED),
    (0x1BEF, 0x1BF1),
    (0x1C2C, 0x1C33),
    (0x1C36, 0x1C37),
    (0x1CD0, 0x1CD2),
    (0x1CD4, 0x1CE0),
    (0x1CE2, 0x1CE8),
    (0x1CED, 0x1CED),
    (0x1CF4, 0x1CF4),
    (0x1CF8, 0x1CF9),
    (0x1DC0, 0x1DFF),
    (0x20D0, 0x20F0),
    (0x2CEF, 0x2CF1),
    (0x2D7F, 0x2D7F),
    (0x2DE0, 0x2DFF),
    (0x302A, 0x302D),
    (0x3099, 0x309A),
    (0xA66F, 0xA672),
    (0xA674, 0xA67D),
    (0xA69E, 0xA69F),
    (0xA6F0, 0xA6F1),
    (0xA802, 0xA802),
    (0xA806, 0xA806),
    (0xA80B, 0xA80B),
    (0xA825, 0xA826),
    (0xA82C, 0xA82C),
    (0xA8C4, 0xA8C5),
    (0xA8E0, 0xA8F1),
    (0xA8FF, 0xA8FF),
    (0xA926, 0xA92D),
    (0xA947, 0xA951),
    (0xA980, 0xA982),
    (0xA9B3, 0xA9B3),
    (0xA9B6, 0xA9B9),
    (0xA9BC, 0xA9BD),
    (0xA9E5, 0xA9E5),
    (0xAA29, 0xAA2E),
    (0xAA31, 0xAA32),
    (0xAA35, 0xAA36),
    (0xAA43, 0xAA43),
    (0xAA4C, 0xAA4C),
    (0xAA7C, 0xAA7C),
    (0xAAB0, 0xAAB0),
    (0xAAB2, 0xAAB4),
    (0xAAB7, 0xAAB8),
    (0xAABE, 0xAABF),
    (0xAAC1, 0xAAC1),
    (0xAAEC, 0xAAED),
    (0xAAF6, 0xAAF6),
    (0xABE5, 0xABE5),
    (0xABE8, 0xABE8),
    (0xABED, 0xABED),
    (0xFB1E, 0xFB1E),
    (0xFE00, 0xFE0F),
    (0xFE20, 0xFE2F),
    (0x101FD, 0x101FD),
    (0x102E0, 0x102E0),
    (0x10376, 0x1037A),
    (0x10A01, 0x10A03),
    (0x10A05, 0x10A06),
    (0x10A0C, 0x10A0F),
    (0x10A38, 0x10A3A),
    (0x10A3F, 0x10A3F),
    (0x10AE5, 0x10AE6),
    (0x10D24, 0x10D27),
    (0x10EAB, 0x10EAC),
    (0x10EFD, 0x10EFF),
    (0x10F46, 0x10F50),
    (0x10F82, 0x10F85),
    (0x11001, 0x11001),
    (0x11038, 0x11046),
    (0x11070, 0x11070),
    (0x11073, 0x11074),
    (0x1107F, 0x11081),
    (0x110B3, 0x110B6),
    (0x110B9, 0x110BA),
    (0x110C2, 0x110C2),
    (0x11100, 0x11102),
    (0x11127, 0x1112B),
    (0x1112D, 0x11134),
    (0x11173, 0x11173),
    (0x11180, 0x11181),
    (0x111B6, 0x111BE),
    (0x111C9, 0x111CC),
    (0x111CF, 0x111CF),
    (0x1122F, 0x11231),
    (0x11234, 0x11234),
    (0x11236, 0x11237),
    (0x1123E, 0x1123E),
    (0x11241, 0x11241),
    (0x112DF, 0x112DF),
    (0x112E3, 0x112EA),
    (0x11300, 0x11301),
    (0x1133B, 0x1133C),
    (0x11340, 0x11340),
    (0x11366, 0x1136C),
    (0x11370, 0x11374),
    (0x11438, 0x1143F),
    (0x11442, 0x11444),
    (0x11446, 0x11446),
    (0x1145E, 0x1145E),
    (0x114B3, 0x114B8),
    (0x114BA, 0x114BA),
    (0x114BF, 0x114C0),
    (0x114C2, 0x114C3),
    (0x115B2, 0x115B5),
    (0x115BC, 0x115BD),
    (0x115BF, 0x115C0),
    (0x115DC, 0x115DD),
    (0x11633, 0x1163A),
    (0x1163D, 0x1163D),
    (0x1163F, 0x11640),
    (0x116AB, 0x116AB),
    (0x116AD, 0x116AD),
    (0x116B0, 0x116B5),
    (0x116B7, 0x116B7),
    (0x1171D, 0x1171F),
    (0x11722, 0x11725),
    (0x11727, 0x1172B),
    (0x1182F, 0x11837),
    (0x11839, 0x1183A),
    (0x1193B, 0x1193C),
    (0x1193E, 0x1193E),
    (0x11943, 0x11943),
    (0x119D4, 0x119D7),
    (0x119DA, 0x119DB),
    (0x119E0, 0x119E0),
    (0x11A01, 0x11A0A),
    (0x11A33, 0x11A38),
    (0x11A3B, 0x11A3E),
    (0x11A47, 0x11A47),
    (0x11A51, 0x11A56),
    (0x11A59, 0x11A5B),
    (0x11A8A, 0x11A96),
    (0x11A98, 0x11A99),
    (0x11C30, 0x11C36),
    (0x11C38, 0x11C3D),
    (0x11C3F, 0x11C3F),
    (0x11C92, 0x11CA7),
    (0x11CAA, 0x11CB0),
    (0x11CB2, 0x11CB3),
    (0x11CB5, 0x11CB6),
    (0x11D31, 0x11D36),
    (0x11D3A, 0x11D3A),
    (0x11D3C, 0x11D3D),
    (0x11D3F, 0x11D45),
    (0x11D47, 0x11D47),
    (0x11D90, 0x11D91),
    (0x11D95, 0x11D95),
    (0x11D97, 0x11D97),
    (0x11EF3, 0x11EF4),
    (0x11F00, 0x11F01),
    (0x11F36, 0x11F3A),
    (0x11F40, 0x11F40),
    (0x11F42, 0x11F42),
    (0x13440, 0x13440),
    (0x13447, 0x13455),
    (0x16AF0, 0x16AF4),
    (0x16B30, 0x16B36),
    (0x16F4F, 0x16F4F),
    (0x16F8F, 0x16F92),
    (0x16FE4, 0x16FE4),
    (0x1BC9D, 0x1BC9E),
    (0x1CF00, 0x1CF2D),
    (0x1CF30, 0x1CF46),
    (0x1D167, 0x1D169),
    (0x1D17B, 0x1D182),
    (0x1D185, 0x1D18B),
    (0x1D1AA, 0x1D1AD),
    (0x1D242, 0x1D244),
    (0x1DA00, 0x1DA36),
    (0x1DA3B, 0x1DA6C),
    (0x1DA75, 0x1DA75),
    (0x1DA84, 0x1DA84),
    (0x1DA9B, 0x1DA9F),
    (0x1DAA1, 0x1DAAF),
    (0x1E000, 0x1E006),
    (0x1E008, 0x1E018),
    (0x1E01B, 0x1E021),
    (0x1E023, 0x1E024),
    (0x1E026, 0x1E02A),
    (0x1E08F, 0x1E08F),
    (0x1E130, 0x1E136),
    (0x1E2AE, 0x1E2AE),
    (0x1E2EC, 0x1E2EF),
    (0x1E4EC, 0x1E4EF),
    (0x1E8D0, 0x1E8D6),
    (0x1E944, 0x1E94A),
    (0xE0100, 0xE01EF),
];

/// Whether a character is a combining mark that takes no column of its own.
fn is_zero_width(cp: u32) -> bool {
    cp == 0x200C
        || cp == 0x200D
        || (cp >= 0x300
            && ZERO_WIDTH
                .binary_search_by(|&(lo, hi)| {
                    if hi < cp {
                        std::cmp::Ordering::Less
                    } else if lo > cp {
                        std::cmp::Ordering::Greater
                    } else {
                        std::cmp::Ordering::Equal
                    }
                })
                .is_ok())
}

/// Display columns of a character: combining marks (Unicode Mn and Me, and the zero width
/// joiners) 0, East Asian Wide and Fullwidth characters (CJK, Hangul, kana, wide emoji;
/// Unicode 15.1) 2, anything else 1.
fn char_cols(c: char) -> usize {
    if is_zero_width(c as u32) {
        return 0;
    }
    match c as u32 {
        0x1100..=0x115F
        | 0x2E80..=0x303E
        | 0x3041..=0x33FF
        | 0x3400..=0x4DBF
        | 0x4E00..=0x9FFF
        | 0xA000..=0xA4CF
        | 0xAC00..=0xD7A3
        | 0xF900..=0xFAFF
        | 0xFE30..=0xFE6F
        | 0xFF00..=0xFF60
        | 0xFFE0..=0xFFE6
        | 0x1F300..=0x1F64F
        | 0x1F900..=0x1F9FF
        | 0x20000..=0x3FFFD
        | 0x231A..=0x231B
        | 0x2329..=0x232A
        | 0x23E9..=0x23EC
        | 0x23F0
        | 0x23F3
        | 0x25FD..=0x25FE
        | 0x2614..=0x2615
        | 0x2648..=0x2653
        | 0x267F
        | 0x2693
        | 0x26A1
        | 0x26AA..=0x26AB
        | 0x26BD..=0x26BE
        | 0x26C4..=0x26C5
        | 0x26CE
        | 0x26D4
        | 0x26EA
        | 0x26F2..=0x26F3
        | 0x26F5
        | 0x26FA
        | 0x26FD
        | 0x2705
        | 0x270A..=0x270B
        | 0x2728
        | 0x274C
        | 0x274E
        | 0x2753..=0x2755
        | 0x2757
        | 0x2795..=0x2797
        | 0x27B0
        | 0x27BF
        | 0x2B1B..=0x2B1C
        | 0x2B50
        | 0x2B55
        | 0xA960..=0xA97C
        | 0xFE10..=0xFE19
        | 0x16FE0..=0x16FE4
        | 0x16FF0..=0x16FF1
        | 0x17000..=0x187F7
        | 0x18800..=0x18CD5
        | 0x18D00..=0x18D08
        | 0x1AFF0..=0x1AFFE
        | 0x1B000..=0x1B2FB
        | 0x1F004
        | 0x1F0CF
        | 0x1F18E
        | 0x1F191..=0x1F19A
        | 0x1F200..=0x1F202
        | 0x1F210..=0x1F23B
        | 0x1F240..=0x1F248
        | 0x1F250..=0x1F251
        | 0x1F260..=0x1F265
        | 0x1F680..=0x1F6C5
        | 0x1F6CC
        | 0x1F6D0..=0x1F6D2
        | 0x1F6D5..=0x1F6D7
        | 0x1F6DC..=0x1F6DF
        | 0x1F6EB..=0x1F6EC
        | 0x1F6F4..=0x1F6FC
        | 0x1F7E0..=0x1F7EB
        | 0x1F7F0
        | 0x1FA70..=0x1FA7C
        | 0x1FA80..=0x1FA88
        | 0x1FA90..=0x1FABD
        | 0x1FABF..=0x1FAC5
        | 0x1FACE..=0x1FADB
        | 0x1FAE0..=0x1FAE8
        | 0x1FAF0..=0x1FAF8 => 2,
        _ => 1,
    }
}

/// Whether a character is shown as `\u{hex}` instead of itself: control characters, the
/// invisible and bidirectional format characters (Unicode Cf and Zl/Zp, except the joiners
/// U+200C and U+200D, which emoji sequences and several scripts need) and private use characters.
fn needs_escape(c: char) -> bool {
    c.is_control()
        || matches!(c as u32,
            0xAD | 0x600..=0x605 | 0x61C | 0x6DD | 0x70F | 0x890..=0x891 | 0x8E2 | 0x180E
            | 0x200B | 0x200E | 0x200F | 0x2028..=0x202E | 0x2060..=0x206F | 0xE000..=0xF8FF
            | 0xFEFF | 0xFFF9..=0xFFFB | 0x110BD | 0x110CD | 0x13430..=0x1343F
            | 0x1BCA0..=0x1BCA3 | 0x1D173..=0x1D17A | 0xE0001 | 0xE0020..=0xE007F
            | 0xF0000..=0xFFFFD | 0x100000..=0x10FFFD)
}

/// Display columns of a string.
fn cols(s: &str) -> usize {
    s.chars().map(char_cols).sum()
}

/// Makes text safe to print: tabs become four spaces, control and bidi characters are escaped.
fn sanitize(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        if c == '\t' {
            out.push_str("    ");
        } else if c == '\n' {
            out.push('\n');
        } else if needs_escape(c) {
            out.push_str(&format!("\\u{{{:x}}}", c as u32));
        } else {
            out.push(c);
        }
    }
    out
}

/// Like [`sanitize`], on a single line.
fn oneline(s: &str) -> String {
    sanitize(s).replace('\n', " ")
}

/// Shortens to at most `max` columns, ending in `...` when something was cut.
fn truncate_cols(s: &str, max: usize) -> String {
    if cols(s) <= max {
        return s.to_string();
    }
    let mut out = String::new();
    let mut used = 0;
    for c in s.chars() {
        let w = char_cols(c);
        if used + w + 3 > max {
            break;
        }
        out.push(c);
        used += w;
    }
    out.push_str("...");
    out
}

/// The first columns of a title: titles that share them are cut alike on a short line.
fn title_start(title: &str) -> String {
    let mut out = String::new();
    let mut used = 0;
    for c in title.chars() {
        used += char_cols(c);
        if used > TITLE_START_COLS {
            break;
        }
        out.push(c);
    }
    out
}

/// Shortens a title to at most `max` columns at a word boundary and ends it with `...`.
fn truncate_words(title: &str, max: usize) -> String {
    if cols(title) <= max {
        return title.to_string();
    }
    let mut end = 0;
    let mut used = 0;
    for (i, c) in title.char_indices() {
        used += char_cols(c);
        if used + 3 > max {
            break;
        }
        if c == ' ' {
            end = i;
        }
    }
    if end == 0 || cols(&title[..end]) * 2 < max {
        return truncate_cols(title, max);
    }
    format!("{}...", &title[..end])
}

/// Shortens a title to at most `max` columns at word boundaries, keeping its last words after a
/// `...` so that titles which differ only at the end stay distinguishable.
fn truncate_title(title: &str, max: usize) -> String {
    if cols(title) <= max {
        return title.to_string();
    }
    let words: Vec<&str> = title.split(' ').collect();
    if max >= 16 && words.len() > 2 {
        let budget = (max / 3).min(16);
        let mut tail: Vec<&str> = Vec::new();
        let mut tail_cols = 0;
        for w in words.iter().rev() {
            let c = cols(w) + usize::from(!tail.is_empty());
            if tail_cols + c > budget {
                break;
            }
            tail.push(w);
            tail_cols += c;
        }
        tail.reverse();
        if !tail.is_empty() && tail.len() < words.len() {
            let head_room = max.saturating_sub(tail_cols + 5);
            let mut head = String::new();
            let mut used = 0;
            for w in &words[..words.len() - tail.len()] {
                let c = cols(w) + usize::from(!head.is_empty());
                if used + c > head_room {
                    break;
                }
                if !head.is_empty() {
                    head.push(' ');
                }
                head.push_str(w);
                used += c;
            }
            if !head.is_empty() {
                return format!("{head} ... {}", tail.join(" "));
            }
        }
    }
    truncate_cols(title, max)
}

/// Cuts to at most `max` bytes on a character boundary; the flag tells whether anything was cut.
fn truncate_bytes(s: &str, max: usize) -> (String, bool) {
    if s.len() <= max {
        return (s.to_string(), false);
    }
    let mut end = max;
    while !s.is_char_boundary(end) {
        end -= 1;
    }
    (s[..end].to_string(), true)
}

/// Cuts to at most `max` bytes and ends with `...` when something was cut.
fn capped(s: &str, max: usize) -> String {
    let (t, cut) = truncate_bytes(s, max);
    if cut {
        format!("{t}...")
    } else {
        t
    }
}

/// Last safety net: cuts a line that is wider than `width` and ends it with `...`.
fn fit(mut line: Line, width: usize) -> Line {
    if cols(&line.text) <= width {
        return line;
    }
    let mut used = 0;
    let mut cut = 0;
    for (i, c) in line.text.char_indices() {
        let w = char_cols(c);
        if used + w + 3 > width {
            break;
        }
        used += w;
        cut = i + c.len_utf8();
    }
    line.text.truncate(cut);
    line.text.push_str("...");
    line.marks = line
        .marks
        .into_iter()
        .filter(|m| m.0 < cut)
        .map(|m| (m.0, m.1.min(cut), m.2))
        .collect();
    line
}

/// A line of text that is wrapped, not cut, when it is wider than `width`; the lines after the
/// first are indented by two blanks.
fn hanging(text: &str, width: usize) -> Vec<Line> {
    if cols(text) <= width {
        return vec![Line::plain(text)];
    }
    wrap(text, width.saturating_sub(2).max(10))
        .into_iter()
        .enumerate()
        .map(|(i, w)| {
            let mut line = Line::default();
            if i > 0 {
                line.push("  ", None);
            }
            line.push(&w, None);
            fit(line, width)
        })
        .collect()
}

/// Joins lines, merging neighbouring runs of one style and ending every run with a reset.
fn paint(lines: Vec<Line>, color: bool) -> String {
    let mut out = String::new();
    for line in lines {
        if !color || line.marks.is_empty() {
            out.push_str(&line.text);
        } else {
            let mut marks = line.marks.clone();
            marks.sort_by_key(|m| (m.0, m.1));
            let mut merged: Vec<(usize, usize, Style)> = Vec::new();
            for m in marks {
                match merged.last_mut() {
                    Some(last) if last.1 == m.0 && last.2 == m.2 => last.1 = m.1,
                    _ => merged.push(m),
                }
            }
            let mut at = 0;
            for (s, e, style) in merged {
                if s < at || e > line.text.len() || s >= e {
                    continue;
                }
                out.push_str(&line.text[at..s]);
                out.push_str(style.sgr());
                out.push_str(&line.text[s..e]);
                out.push_str("\x1b[0m");
                at = e;
            }
            out.push_str(&line.text[at..]);
        }
        out.push('\n');
    }
    out
}

/// `n` followed by the singular or plural noun.
fn plural(n: usize, one: &str, many: &str) -> String {
    format!("{n} {}", if n == 1 { one } else { many })
}

/// How a diagnostic is treated: shown, hidden generated noise, or hidden echo.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Class {
    Visible,
    Noise,
    Echo,
}

/// Which span of a diagnostic a location comes from.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Role {
    Primary,
    Secondary,
    Child,
}

impl Role {
    /// The word used in JSON.
    fn name(self) -> &'static str {
        match self {
            Role::Primary => "primary",
            Role::Secondary => "secondary",
            Role::Child => "child",
        }
    }
}

/// A diagnostic after classification, with its id and counts.
struct Entry<'a> {
    id: String,
    d: &'a MappedDiagnostic,
    input_index: usize,
    anchor: Option<(&'a MappedSpan, Role)>,
    class: Class,
    repeats: usize,
    echoes: usize,
    echo_of: Option<usize>,
    rule: Option<Rule>,
    same_cause: Option<usize>,
    title_clash: bool,
}

/// A Marigold-specific explanation that applied to a diagnostic.
struct Rule {
    id: &'static str,
    title: Option<String>,
    help: String,
    subject: Option<String>,
}

/// How many diagnostics a [`Report`] holds, counted by occurrence.
///
/// A diagnostic that rustc reported twice with the same code, message and place counts twice.
/// `hidden_noise` and `hidden_echo` are parts of `errors`, `warnings` and `other` that are hidden
/// unless asked for (generated-code warnings and the repeated reports of a type error inside the
/// generated glue); they do not depend on [`RenderOptions`]. `meta` counts rustc's bookkeeping
/// records (`aborting due to ...`, `N warnings emitted`), which are never diagnostics.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[non_exhaustive]
pub struct Counts {
    /// Errors, internal compiler errors included.
    pub errors: usize,
    /// Warnings.
    pub warnings: usize,
    /// Notes, help and every other level.
    pub other: usize,
    /// Occurrences hidden because they only describe generated glue.
    pub hidden_noise: usize,
    /// Occurrences hidden because they repeat an error already shown, inside generated code.
    pub hidden_echo: usize,
    /// Bookkeeping records that are not diagnostics.
    pub meta: usize,
}

/// A set of mapped diagnostics classified, deduplicated, ordered and numbered for rendering.
///
/// Building a report does the work that does not depend on [`RenderOptions`], so one report can
/// render human text and JSON at any detail, and the ids stay the same across renders.
pub struct Report<'a> {
    ctx: ReportContext<'a>,
    entries: Vec<Entry<'a>>,
    meta: usize,
    index: LineIndex<'a>,
    gen_index: LineIndex<'a>,
    prefix_newlines: usize,
}

/// What makes two diagnostics the same problem: level class, code and message.
type EchoKey<'a> = (u8, Option<&'a str>, &'a str);

/// An echo key plus the anchor range and the class: equal keys are repeats.
type DupKey<'a> = (EchoKey<'a>, Option<(usize, usize)>, Class);

/// A secondary span as the Marigold side sees it: its label and Marigold range.
type SecondaryKey = (String, usize, usize);

/// Most secondary spans that are used to tell echoes of one message apart.
const MAX_ECHO_SECONDARIES: usize = 16;

/// Most originals kept per bucket when matching echoes; a fuller bucket is ambiguous.
const MAX_ECHO_BUCKET: usize = 8;

/// The echo key of a diagnostic.
fn echo_key(d: &MappedDiagnostic) -> EchoKey<'_> {
    (level_rank(&d.level), d.code.as_deref(), d.message.as_str())
}

/// The secondary spans with a Marigold range, which tell echoes of one message apart.
fn secondary_keys(d: &MappedDiagnostic) -> Vec<SecondaryKey> {
    let mut keys: Vec<SecondaryKey> = d
        .secondary
        .iter()
        .filter_map(|s| {
            let m = s.marigold?;
            Some((
                s.label.clone().unwrap_or_default(),
                m.range.start,
                m.range.end,
            ))
        })
        .take(MAX_ECHO_SECONDARIES)
        .collect();
    keys.sort();
    keys.dedup();
    keys
}

/// The original diagnostics that share a key, up to a cap.
#[derive(Default)]
struct Originals {
    ids: Vec<usize>,
    overflow: bool,
}

impl Originals {
    /// Adds an original; a bucket past the cap only remembers that it overflowed.
    fn add(&mut self, id: usize) {
        if self.ids.len() < MAX_ECHO_BUCKET {
            self.ids.push(id);
        } else {
            self.overflow = true;
        }
    }
}

/// Whether this is rustc's bookkeeping (`aborting due to`, `N warnings emitted`), not a diagnostic.
fn is_meta(d: &MappedDiagnostic) -> bool {
    let bare =
        d.primary.is_none() && d.secondary.is_empty() && d.children.is_empty() && d.code.is_none();
    match d.level {
        Level::FailureNote => true,
        Level::Error => bare && d.message.starts_with("aborting due to"),
        Level::Warning => {
            bare && (d.message.starts_with("aborting due to") || d.message.ends_with("emitted"))
        }
        _ => false,
    }
}

/// Errors sort first, then warnings, then everything else.
fn level_rank(l: &Level) -> u8 {
    match l {
        Level::Error | Level::Ice => 0,
        Level::Warning => 1,
        _ => 2,
    }
}

/// The word that starts the header line.
fn level_word(l: &Level) -> String {
    match l {
        Level::Ice => "internal compiler error".to_string(),
        Level::FailureNote => "note".to_string(),
        other => sanitize(other.as_str()),
    }
}

/// The colour of the header word.
fn level_style(l: &Level) -> Style {
    match l {
        Level::Error | Level::Ice => Style::Error,
        Level::Warning => Style::Warning,
        Level::Help => Style::Help,
        _ => Style::Note,
    }
}

/// The span that locates a diagnostic: the primary, else a secondary, else a child's.
fn anchor_of(d: &MappedDiagnostic) -> Option<(&MappedSpan, Role)> {
    if let Some(p) = d.primary.as_ref().filter(|p| p.marigold.is_some()) {
        return Some((p, Role::Primary));
    }
    if let Some(s) = d.secondary.iter().find(|s| s.marigold.is_some()) {
        return Some((s, Role::Secondary));
    }
    d.children
        .iter()
        .find_map(MappedDiagnostic::anchor)
        .map(|s| (s, Role::Child))
}

/// Whether the primary span is generated glue with no Marigold counterpart.
fn is_glue_primary(d: &MappedDiagnostic) -> bool {
    matches!(
        d.primary.as_ref().map(|p| p.precision),
        Some(Precision::Unmapped {
            reason: UnmappedReason::Glue
        })
    )
}

/// The canonical order: class, level, position, code, message, input order.
fn sort_key(e: &Entry<'_>) -> (Class, u8, usize, usize, String, String, usize) {
    let (s, t) = e
        .anchor
        .and_then(|(a, _)| a.marigold)
        .map_or((usize::MAX, usize::MAX), |m| (m.range.start, m.range.end));
    (
        e.class,
        level_rank(&e.d.level),
        s,
        t,
        e.d.code.clone().unwrap_or_default(),
        e.d.message.clone(),
        e.input_index,
    )
}

/// The first backticked name of a message.
fn backticked(s: &str) -> Option<&str> {
    let a = s.find('`')? + 1;
    let b = s[a..].find('`')? + a;
    Some(&s[a..b])
}

/// Whether a segment is a `.map`, `.filter` or `.filter_map` stage.
fn stage_kind(k: SegmentKind) -> bool {
    matches!(
        k,
        SegmentKind::StreamMap
            | SegmentKind::StreamFilter
            | SegmentKind::StreamFilterMap
            | SegmentKind::StreamFold
            | SegmentKind::StreamKeepFirstN
    )
}

/// A piece of an edit as the human output shows it: the text itself in backticks when it is short
/// and printable, else how many characters it has. The flag tells whether it is the text itself.
fn describe_text(text: &str) -> (String, bool) {
    let n = text.chars().count();
    let plain = !text.chars().any(|c| needs_escape(c) || c == '`');
    if plain && cols(text) <= MAX_EDIT_COLS {
        (format!("`{text}`"), true)
    } else if n == 1 {
        ("1 character".to_string(), false)
    } else {
        (format!("{n} characters"), false)
    }
}

/// The detail every [`RenderOptions`] starts with.
const DEFAULT_DETAIL: Detail = Detail::Snippet;

/// The arguments of a hint: ids, detail, limit and `--show-noise`, in that order, only those given.
fn hint_args(
    only: &[String],
    detail: Option<Detail>,
    limit: Option<usize>,
    show_noise: bool,
) -> Vec<String> {
    let mut args = Vec::new();
    if !only.is_empty() {
        args.push(flags::ONLY.to_string());
        args.push(only.join(","));
    }
    if let Some(d) = detail {
        args.push(flags::DETAIL.to_string());
        args.push(d.name().to_string());
    }
    if let Some(n) = limit {
        args.push(flags::LIMIT.to_string());
        args.push(n.to_string());
    }
    if show_noise {
        args.push(flags::SHOW_NOISE.to_string());
    }
    args
}

/// The detail a hint that does not change it must spell out: only one that is not the default.
fn kept_detail(opts: &RenderOptions) -> Option<Detail> {
    (opts.detail != DEFAULT_DETAIL).then_some(opts.detail)
}

/// The limit a hint that does not change it must spell out: only one that is not the default.
fn kept_limit(opts: &RenderOptions) -> Option<usize> {
    (opts.limit != DEFAULT_LIMIT).then_some(opts.limit)
}

/// The method name of a stage segment.
fn stage_word(k: SegmentKind) -> &'static str {
    match k {
        SegmentKind::StreamMap => "map",
        SegmentKind::StreamFilter => "filter",
        SegmentKind::StreamFold => "fold",
        SegmentKind::StreamKeepFirstN => "keep_first_n",
        _ => "filter_map",
    }
}

impl std::fmt::Debug for Report<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Report")
            .field("display_name", &self.ctx.display_name)
            .field("diagnostics", &self.entries.len())
            .field("counts", &self.counts())
            .finish()
    }
}

impl<'a> Report<'a> {
    /// Classifies (noise, echo, rule explanation), deduplicates, orders and numbers `diagnostics`.
    ///
    /// The input order does not matter. Diagnostics that are not real diagnostics (`aborting due to`,
    /// `N warnings emitted`) are counted apart and never shown.
    pub fn new(ctx: &ReportContext<'a>, diagnostics: &'a [MappedDiagnostic]) -> Report<'a> {
        let mut meta = 0;
        let mut entries: Vec<Entry<'a>> = Vec::new();
        for (i, d) in diagnostics.iter().enumerate() {
            if is_meta(d) {
                meta += 1;
                continue;
            }
            entries.push(Entry {
                id: String::new(),
                d,
                input_index: i,
                anchor: anchor_of(d),
                class: if d.likely_generated_noise() {
                    Class::Noise
                } else {
                    Class::Visible
                },
                repeats: 1,
                echoes: 0,
                echo_of: None,
                rule: None,
                same_cause: None,
                title_clash: false,
            });
        }
        let has_mapped_primary =
            |e: &Entry<'_>| e.d.primary.as_ref().is_some_and(|p| p.marigold.is_some());
        let mapped_keys: BTreeSet<EchoKey<'_>> = entries
            .iter()
            .filter(|e| e.class == Class::Visible && has_mapped_primary(e))
            .map(|e| echo_key(e.d))
            .collect();
        for e in &mut entries {
            if e.class == Class::Visible
                && level_rank(&e.d.level) <= 1
                && is_glue_primary(e.d)
                && mapped_keys.contains(&echo_key(e.d))
            {
                e.class = Class::Echo;
            }
        }
        let mut seen: BTreeMap<DupKey<'_>, usize> = BTreeMap::new();
        let mut merged: Vec<Entry<'a>> = Vec::new();
        for e in entries {
            let key = (
                echo_key(e.d),
                e.anchor
                    .and_then(|(a, _)| a.marigold)
                    .map(|m| (m.range.start, m.range.end)),
                e.class,
            );
            if let Some(&at) = seen.get(&key) {
                merged[at].repeats += 1;
                continue;
            }
            seen.insert(key, merged.len());
            merged.push(e);
        }
        let mut by_key: BTreeMap<EchoKey<'_>, Originals> = BTreeMap::new();
        let mut by_secondary: BTreeMap<(EchoKey<'_>, SecondaryKey), Originals> = BTreeMap::new();
        for (i, e) in merged.iter().enumerate() {
            if e.class == Class::Visible && has_mapped_primary(e) {
                by_key.entry(echo_key(e.d)).or_default().add(i);
                for k in secondary_keys(e.d) {
                    by_secondary.entry((echo_key(e.d), k)).or_default().add(i);
                }
            }
        }
        let mut echo_counts: Vec<(usize, usize, usize)> = Vec::new();
        for (at, e) in merged
            .iter()
            .enumerate()
            .filter(|(_, e)| e.class == Class::Echo)
        {
            let key = echo_key(e.d);
            let mut votes: BTreeMap<usize, usize> = BTreeMap::new();
            let mut crowded = false;
            let own_keys = secondary_keys(e.d);
            let spanless = own_keys.is_empty();
            for k in own_keys {
                if let Some(b) = by_secondary.get(&(key, k)) {
                    crowded |= b.overflow;
                    for &i in &b.ids {
                        #[cfg(test)]
                        bump(&ECHO_PROBES, 1);
                        *votes.entry(i).or_insert(0) += 1;
                    }
                }
            }
            #[cfg(test)]
            bump(&ECHO_PROBES, 1);
            let owner = if let Some(&most) = votes.values().max() {
                let mut best = votes.iter().filter(|(_, v)| **v == most).map(|(i, _)| *i);
                match (best.next(), best.next()) {
                    (Some(i), None) if !crowded => Some(i),
                    _ => None,
                }
            } else if spanless {
                by_key
                    .get(&key)
                    .filter(|b| b.ids.len() == 1)
                    .map(|b| b.ids[0])
            } else {
                None
            };
            if let Some(i) = owner {
                echo_counts.push((at, i, e.repeats));
            }
        }
        for (at, i, n) in echo_counts {
            merged[i].echoes += n;
            merged[at].echo_of = Some(merged[i].input_index);
        }
        merged.sort_by_key(sort_key);
        let position: BTreeMap<usize, usize> = merged
            .iter()
            .enumerate()
            .map(|(n, e)| (e.input_index, n))
            .collect();
        for (n, e) in merged.iter_mut().enumerate() {
            e.id = format!("d{}", n + 1);
            e.echo_of = e.echo_of.and_then(|input| position.get(&input).copied());
        }
        let mut report = Report {
            ctx: *ctx,
            entries: merged,
            meta,
            index: LineIndex::new(ctx.source),
            gen_index: LineIndex::new(&ctx.generated.rust),
            prefix_newlines: ctx.prefix.bytes().filter(|&b| b == b'\n').count(),
        };
        report.apply_rules();
        report
    }

    /// Attaches explanations and links diagnostics with the same cause.
    fn apply_rules(&mut self) {
        let rules: Vec<Option<Rule>> = self.entries.iter().map(|e| self.rule_for(e)).collect();
        let mut roots: BTreeMap<(&'static str, String), usize> = BTreeMap::new();
        for (i, rule) in rules.iter().enumerate() {
            if let Some(r) = rule {
                if let Some(subject) = &r.subject {
                    let root = *roots.entry((r.id, subject.clone())).or_insert(i);
                    if root != i {
                        self.entries[i].same_cause = Some(root);
                    }
                }
            }
        }
        for (e, r) in self.entries.iter_mut().zip(rules) {
            e.rule = r;
        }
        let mut by_start: BTreeMap<String, BTreeSet<String>> = BTreeMap::new();
        for e in &self.entries {
            let title = self.title(e);
            by_start
                .entry(title_start(&title))
                .or_default()
                .insert(title);
        }
        let clashes: Vec<bool> = self
            .entries
            .iter()
            .map(|e| by_start[&title_start(&self.title(e))].len() > 1)
            .collect();
        for (e, c) in self.entries.iter_mut().zip(clashes) {
            e.title_clash = c;
        }
    }

    /// The Marigold text a span maps to.
    fn slice(&self, span: &MappedSpan) -> Option<&'a str> {
        let m = span.marigold?;
        self.ctx.source.get(m.range.start..m.range.end)
    }

    /// The explanation rule whose evidence all holds for this diagnostic, if any.
    fn rule_for(&self, e: &Entry<'_>) -> Option<Rule> {
        let d = e.d;
        let primary = d.primary.as_ref().filter(|p| p.marigold.is_some())?;
        let kind = primary.segment.as_ref()?.kind;
        let code = d.code.as_deref()?;
        let text = self.slice(primary)?;
        let first = d.message.lines().next().unwrap_or("");
        match code {
            "E0425"
                if first.starts_with("cannot find value `")
                    || first.starts_with("cannot find function `") =>
            {
                let name = backticked(first).filter(|n| n.len() <= MAX_RULE_TEXT)?;
                let here = text == name
                    || (primary.precision == Precision::Segment && contains_ident(text, name));
                if kind == SegmentKind::InputVariable && here {
                    return Some(Rule {
                        id: "undefined-stream-variable",
                        title: Some(format!("stream variable `{name}` is not defined")),
                        help: format!("declare it before use, for example `{name} = range(0, 10)`"),
                        subject: None,
                    });
                }
                let called = first.starts_with("cannot find function `");
                let init_is_a_value = kind == SegmentKind::StreamFold;
                if stage_kind(kind) && here && (called || !init_is_a_value) {
                    return Some(Rule {
                        id: "undefined-function",
                        title: Some(format!("function `{name}` is not defined")),
                        help: format!(
                            "define `fn {name}(...)` in this program, or fix the name used in `.{}(...)`",
                            stage_word(kind)
                        ),
                        subject: None,
                    });
                }
                None
            }
            "E0277" | "E0599" => {
                let copy = "std::marker::Copy";
                let in_var = matches!(
                    kind,
                    SegmentKind::StreamVariable
                        | SegmentKind::StreamVariableRunner
                        | SegmentKind::InputVariable
                );
                let talks_copy =
                    first.contains(copy) || d.children.iter().any(|c| c.message.contains(copy));
                let method = code == "E0599"
                    && (first
                        .starts_with("the method `get` exists for struct `MultiConsumerStream")
                        || first.starts_with(
                            "the method `run` exists for struct `MultiConsumerStream",
                        ));
                let bound = code == "E0277" && first.contains(&format!("{copy}` is not satisfied"));
                if !(in_var && talks_copy && (method || bound)) {
                    return None;
                }
                let name = match primary.segment.as_ref()?.name.clone() {
                    Some(n) => n,
                    None => text.to_string(),
                };
                if name.len() > MAX_RULE_TEXT {
                    return None;
                }
                let item = first
                    .split_once('`')
                    .and_then(|(_, r)| r.split_once(&format!(": {copy}`")))
                    .map(|(t, _)| t.to_string())
                    .filter(|t| code == "E0277" && !t.contains('`') && t.len() <= MAX_RULE_TEXT);
                let title = match item {
                    Some(t) => format!("items of stream variable `{name}` are not Copy: `{t}`"),
                    None => format!("items of stream variable `{name}` are not Copy"),
                };
                Some(Rule {
                    id: "stream-variable-item-not-copy",
                    title: Some(title),
                    help: "a stream variable feeds several consumers, so its items are copied: use item types that are Copy (numbers, `bool`, structs and enums declared in this program)".to_string(),
                    subject: Some(name),
                })
            }
            "E0631" if stage_kind(kind) => {
                let f = self.stage_function(primary, text, kind);
                let help = match f {
                    Some(f) => format!(
                        "`.{}({f})` calls `{f}` once per item: the parameter of `{f}` must have the type of the stream's items",
                        stage_word(kind)
                    ),
                    None => format!(
                        "`.{}(...)` calls the function once per item: its parameter must have the type of the stream's items",
                        stage_word(kind)
                    ),
                };
                Some(Rule {
                    id: "stage-function-argument-type",
                    title: None,
                    help,
                    subject: None,
                })
            }
            "E0593" if stage_kind(kind) => {
                let help = match self.stage_function(primary, text, kind) {
                    Some(f) => format!(
                        "`.{}({f})` calls `{f}` with one argument per item",
                        stage_word(kind)
                    ),
                    None => format!(
                        "`.{}(...)` calls the function with one argument per item",
                        stage_word(kind)
                    ),
                };
                Some(Rule {
                    id: "stage-function-argument-count",
                    title: None,
                    help,
                    subject: None,
                })
            }
            "E0271"
                if kind == SegmentKind::StreamFilter && first.contains("resolves to `bool`") =>
            {
                let found = first
                    .rsplit_once("resolves to `")
                    .and_then(|(_, r)| r.strip_suffix('`'));
                let title = found
                    .filter(|f| !f.contains('`') && f.len() <= MAX_RULE_TEXT)
                    .map(|f| {
                        format!("the function given to `.filter(...)` must return `bool`, it returns `{f}`")
                    });
                let help = match self.stage_function(primary, text, kind) {
                    Some(f) => format!(
                        "`.filter({f})` keeps the items for which `{f}` returns true: `{f}` must return `bool`"
                    ),
                    None => "`.filter(...)` keeps the items for which the function returns true: it must return `bool`".to_string(),
                };
                Some(Rule {
                    id: "stage-function-return-type",
                    title,
                    help,
                    subject: None,
                })
            }
            _ => None,
        }
    }

    /// The name of the function a stage calls, read from the program text and the signature span.
    ///
    /// The text of the span is the argument itself (`f`), or the whole stage (`.map(f)`), or a
    /// longer construct that holds the stage; the name is used only when it is a plain identifier.
    fn stage_function(
        &self,
        primary: &MappedSpan,
        text: &str,
        kind: SegmentKind,
    ) -> Option<String> {
        let is_name = |t: &str| {
            !t.is_empty()
                && t.len() <= MAX_RULE_TEXT
                && t.chars().all(|c| c.is_alphanumeric() || c == '_')
                && !t.chars().next().is_some_and(|c| c.is_ascii_digit())
        };
        let text = text.trim();
        if is_name(text) {
            return Some(text.to_string());
        }
        let call = format!("{}(", stage_word(kind));
        if let Some(at) = text.match_indices(&call).map(|(i, _)| i).find(|&i| {
            !text[..i]
                .chars()
                .next_back()
                .is_some_and(|c| c.is_alphanumeric() || c == '_')
        }) {
            let rest = &text[at + call.len()..];
            if let Some(end) = rest.find(')') {
                let inner = rest[..end].trim();
                if is_name(inner) {
                    return Some(inner.to_string());
                }
            }
        }
        primary
            .segment
            .as_ref()
            .and_then(|s| s.name.clone())
            .filter(|n| is_name(n))
    }

    /// The explanation's title, else the first line of rustc's message, made printable and not empty.
    fn title_full(&self, e: &Entry<'_>) -> String {
        let t = match e.rule.as_ref().and_then(|r| r.title.as_deref()) {
            Some(t) => sanitize(t),
            None => sanitize(e.d.message.lines().next().unwrap_or("")),
        };
        if t.trim().is_empty() {
            "(no message)".to_string()
        } else {
            t
        }
    }

    /// The title as the human output shows it: at most [`MAX_TITLE_BYTES`] long.
    fn title(&self, e: &Entry<'_>) -> String {
        match e.rule.as_ref().and_then(|r| r.title.as_deref()) {
            Some(t) => sanitize(&capped(t, MAX_TITLE_BYTES)),
            None => {
                let first = e.d.message.lines().next().unwrap_or("");
                let t = sanitize(&capped(first, MAX_TITLE_BYTES));
                if t.trim().is_empty() {
                    "(no message)".to_string()
                } else {
                    t
                }
            }
        }
    }

    /// Occurrences of every kind of diagnostic, hidden ones included.
    ///
    /// Use it for the exit code: an error that is hidden as generated noise still counts. The
    /// numbers do not depend on [`RenderOptions`]. They cover only the diagnostics given to
    /// [`Report::new`]: the `errors` of [`crate::rustc_json::parse_messages`] (unreadable lines
    /// of the rustc stream) are not in them, so the caller must show them and fold them into the
    /// exit code itself.
    pub fn counts(&self) -> Counts {
        let mut c = Counts {
            errors: 0,
            warnings: 0,
            other: 0,
            hidden_noise: 0,
            hidden_echo: 0,
            meta: self.meta,
        };
        for e in &self.entries {
            let n = e.repeats;
            match level_rank(&e.d.level) {
                0 => c.errors += n,
                1 => c.warnings += n,
                _ => c.other += n,
            }
            match e.class {
                Class::Visible => {}
                Class::Noise => c.hidden_noise += n,
                Class::Echo => c.hidden_echo += n,
            }
        }
        c
    }

    /// The ids of every diagnostic, hidden ones included, in canonical order (`d1`, `d2`, ...).
    pub fn ids(&self) -> Vec<&str> {
        self.entries.iter().map(|e| e.id.as_str()).collect()
    }

    /// The command line of a hint: the prefix followed by the arguments.
    fn command(&self, opts: &RenderOptions, args: &[String]) -> String {
        let mut s = opts.command.clone();
        for a in args {
            s.push(' ');
            s.push_str(a);
        }
        s
    }

    /// The command line of a hint as it is printed: control characters are escaped.
    fn command_text(&self, opts: &RenderOptions, args: &[String]) -> String {
        oneline(&self.command(opts, args))
    }

    /// Decides which entries are expanded, listed, hidden, filtered or unknown.
    fn selection(&self, opts: &RenderOptions) -> Selection {
        let mut sel = Selection::default();
        if opts.only.is_empty() {
            for (i, e) in self.entries.iter().enumerate() {
                if e.class == Class::Visible || opts.show_noise {
                    sel.visible.push(i);
                } else if e.class == Class::Noise {
                    sel.hidden_noise.push(i);
                } else {
                    sel.hidden_echo.push(i);
                }
            }
            let expanded = if opts.detail == Detail::Summary {
                0
            } else {
                opts.limit
            };
            let split = expanded.min(sel.visible.len());
            sel.expanded = sel.visible[..split].to_vec();
            let cap = opts.limit.max(MAX_COLLAPSED);
            let rest = &sel.visible[split..];
            sel.collapsed = rest.iter().take(cap).copied().collect();
            sel.omitted = rest.len().saturating_sub(cap);
        } else {
            for id in &opts.only {
                match self.entries.iter().position(|e| &e.id == id) {
                    Some(i) => {
                        if !sel.visible.contains(&i) {
                            sel.visible.push(i);
                        }
                    }
                    None => {
                        if !sel.unknown.contains(id) {
                            sel.unknown.push(id.clone());
                        }
                    }
                }
            }
            if opts.show_noise {
                let selected: BTreeSet<usize> = sel.visible.iter().copied().collect();
                for (k, e) in self.entries.iter().enumerate() {
                    if e.echo_of.is_some_and(|o| selected.contains(&o)) && !selected.contains(&k) {
                        sel.visible.push(k);
                    }
                }
            }
            sel.visible.sort_unstable();
            let expanded = if opts.detail == Detail::Summary {
                0
            } else {
                MAX_ONLY_EXPANDED
            };
            let split = expanded.min(sel.visible.len());
            sel.expanded = sel.visible[..split].to_vec();
            sel.collapsed = sel.visible[split..]
                .iter()
                .take(MAX_COLLAPSED)
                .copied()
                .collect();
            sel.omitted = sel.visible[split..].len().saturating_sub(MAX_COLLAPSED);
            let listed: BTreeSet<usize> = sel.visible.iter().copied().collect();
            sel.filtered = (0..self.entries.len())
                .filter(|i| !listed.contains(i))
                .collect();
        }
        sel
    }

    /// The display name, shortened from the left when it is long.
    fn name_for_display(&self) -> String {
        self.name_within(MAX_NAME_COLS)
    }

    /// The display name within `max` columns.
    fn name_within(&self, max: usize) -> String {
        let name = oneline(self.ctx.display_name);
        if cols(&name) <= max {
            return name;
        }
        let chars: Vec<char> = name.chars().collect();
        let mut tail = String::new();
        let mut used = 3;
        for c in chars.iter().rev() {
            if used + char_cols(*c) > max {
                break;
            }
            tail.insert(0, *c);
            used += char_cols(*c);
        }
        format!("...{tail}")
    }

    /// The `file:line:column` text with its precision tags, within `room` columns.
    fn loc_text(&self, e: &Entry<'_>, room: usize, compact: bool) -> String {
        let digits = e.anchor.and_then(|(a, _)| a.marigold).map_or(14, |m| {
            m.start.line.to_string().len() + m.start.column.to_string().len() + 2
        });
        let suffix = e.anchor.map_or(0, |(span, role)| {
            let tilde = match span.precision {
                Precision::Segment => 1,
                Precision::Expression => 2,
                _ => 0,
            };
            tilde
                + if role != Role::Primary {
                    " (related)".len()
                } else {
                    0
                }
        });
        let name_for = |reserve: usize| {
            self.name_within(
                room.saturating_sub(digits + reserve)
                    .clamp(10, MAX_NAME_COLS),
            )
        };
        let mut name = name_for(if compact { suffix } else { 0 });
        match e
            .anchor
            .and_then(|(span, role)| Some((span, role, span.marigold?)))
        {
            Some((span, role, m)) => {
                let mut s = format!("{name}:{}:{}", m.start.line, m.start.column);
                if compact {
                    match span.precision {
                        Precision::Segment => s.push('~'),
                        Precision::Expression => s.push_str("~~"),
                        _ => {}
                    }
                    if role != Role::Primary {
                        s.push_str(" (related)");
                    }
                    return s;
                }
                let mut tags: Vec<String> = Vec::new();
                match span.precision {
                    Precision::Segment => tags.push("whole construct".to_string()),
                    Precision::Expression => tags.push("whole expression".to_string()),
                    _ => {}
                }
                if role != Role::Primary {
                    tags.push(match span.label.as_deref().filter(|l| !l.is_empty()) {
                        Some(l) => format!("related: {}", oneline(l)),
                        None => "related".to_string(),
                    });
                }
                if !tags.is_empty() {
                    let full = format!(" ({})", tags.join(", "));
                    let avail = room.saturating_sub(cols(&s));
                    if cols(&full) <= avail {
                        s.push_str(&full);
                    } else {
                        name = name_for(suffix);
                        s = format!("{name}:{}:{}", m.start.line, m.start.column);
                        match span.precision {
                            Precision::Segment => s.push('~'),
                            Precision::Expression => s.push_str("~~"),
                            _ => {}
                        }
                        if role != Role::Primary {
                            s.push_str(" (related)");
                        }
                    }
                }
                s
            }
            None if compact => format!("{} (no location)", name_for(" (no location)".len())),
            None => {
                let full = format!("{name} (no source location: {})", self.why_unmapped(e.d));
                if cols(&full) <= room {
                    full
                } else {
                    format!("{} (no location)", name_for(" (no location)".len()))
                }
            }
        }
    }

    /// The words that say why a diagnostic has no location.
    fn why_unmapped(&self, d: &MappedDiagnostic) -> &'static str {
        match d.primary.as_ref().map(|p| p.precision) {
            None => "rustc gave no span",
            Some(Precision::Unmapped { reason }) => reason_words(reason),
            Some(_) => "unknown",
        }
    }

    /// The `[dN]` or `[dN xK]` tag.
    fn id_tag(&self, e: &Entry<'_>) -> String {
        if e.repeats > 1 {
            format!("[{} x{}]", e.id, e.repeats)
        } else {
            format!("[{}]", e.id)
        }
    }

    /// The `error[CODE]: title` header, wrapped.
    fn header_lines(&self, e: &Entry<'_>, width: usize) -> Vec<Line> {
        let word = level_word(&e.d.level);
        let style = level_style(&e.d.level);
        let code = e.d.code.as_ref().map(|c| truncate_cols(&oneline(c), 24));
        let mut prefix = Line::default();
        prefix.push(&word, Some(style));
        if let Some(c) = &code {
            prefix.push(&format!("[{c}]"), Some(style));
        }
        prefix.push(": ", None);
        let indent = prefix_cols(&word, code.as_deref());
        let room = width.saturating_sub(indent).max(10);
        let title = self.title(e);
        let mut parts = wrap(&title, room);
        let cut = parts.len() > MAX_HEADER_LINES;
        parts.truncate(MAX_HEADER_LINES);
        if cut {
            if let Some(last) = parts.last_mut() {
                *last = truncate_cols(&format!("{last}..."), room);
            }
        }
        let mut out = Vec::new();
        for (i, part) in parts.into_iter().enumerate() {
            if i == 0 {
                let mut l = prefix.clone();
                l.push(&part, None);
                out.push(l);
            } else {
                out.push(Line::plain(format!("{}{part}", " ".repeat(4))));
            }
        }
        if out.is_empty() {
            out.push(prefix);
        }
        out
    }

    /// Blanks as wide as the line-number gutter.
    fn gutter(&self, w: usize) -> String {
        " ".repeat(w)
    }

    /// The one-line form of a diagnostic.
    fn summary_lines(&self, e: &Entry<'_>, width: usize) -> Vec<Line> {
        let word = level_word(&e.d.level);
        let code = e.d.code.as_ref().map(|c| truncate_cols(&oneline(c), 24));
        let id = self.id_tag(e);
        let title = self.title(e);
        let mut code_room = 24;
        let mut with_title = true;
        loop {
            let code_shown = code.as_ref().map(|c| truncate_cols(c, code_room));
            let head = cols(&word) + code_shown.as_ref().map_or(0, |c| cols(c) + 2) + 2;
            let fixed = head + 6 + cols(&id);
            let loc_room = width
                .saturating_sub(fixed + if with_title { title_min(&title) } else { 0 })
                .max(14);
            let loc = self.loc_text(e, loc_room, true);
            let room = width.saturating_sub(fixed + cols(&loc));
            let title_shown = if !with_title {
                String::new()
            } else {
                if e.title_clash {
                    truncate_title(&title, room)
                } else {
                    truncate_words(&title, room)
                }
            };
            if with_title && (room < 4 && cols(&title) > room) {
                with_title = false;
                continue;
            }
            let total = fixed + cols(&loc) + cols(&title_shown);
            if total > width && code_room > 8 {
                code_room = 8;
                continue;
            }
            let mut line = Line::default();
            line.push(&word, Some(level_style(&e.d.level)));
            if let Some(c) = &code_shown {
                line.push(&format!("[{c}]"), Some(level_style(&e.d.level)));
            }
            line.push(": ", None);
            line.push(&title_shown, None);
            line.push(" ", None);
            line.push("-->", Some(Style::Gutter));
            line.push(&format!(" {loc} "), None);
            line.push(&id, Some(Style::Dim));
            return vec![line];
        }
    }

    /// Renders text for a terminal, ending in a newline, with a footer that counts what is shown and
    /// hidden and the commands that show more.
    ///
    /// Every line fits `opts.width` except the `more:` command lines and the verbatim rustc text
    /// of [`Detail::Raw`]. Control characters in any input are shown as `\u{..}` escapes.
    pub fn render_human(&self, opts: &RenderOptions) -> String {
        let width = opts.width();
        let sel = self.selection(opts);
        let mut lines: Vec<Line> = Vec::new();
        let mut first = true;
        let mut approx = false;
        for &i in &sel.expanded {
            if !first {
                lines.push(Line::plain(""));
            }
            first = false;
            let (block, drew_approx) = self.block(&self.entries[i], opts, width);
            approx |= drew_approx;
            lines.extend(block);
        }
        if !sel.collapsed.is_empty() {
            if !first {
                lines.push(Line::plain(""));
            }
            first = false;
            for &i in &sel.collapsed {
                approx |= self.entries[i].anchor.is_some_and(|(a, _)| {
                    matches!(a.precision, Precision::Segment | Precision::Expression)
                });
                lines.extend(self.summary_lines(&self.entries[i], width));
            }
            if sel.omitted > 0 {
                let n = sel.omitted;
                let total = n + sel.collapsed.len() + sel.expanded.len();
                let rest = if n == 1 { "diagnostic" } else { "diagnostics" };
                if opts.only.is_empty() {
                    let args = hint_args(&[], Some(Detail::Summary), Some(total), opts.show_noise);
                    lines.push(Line::plain(format!(
                        "... and {n} more {rest}: {}",
                        self.command_text(opts, &args)
                    )));
                } else {
                    lines.push(fit(
                        Line::plain(format!(
                            "... and {n} more selected {rest} (select fewer ids to see them)"
                        )),
                        width,
                    ));
                }
            }
        }
        for (n, id) in sel.unknown.iter().enumerate() {
            if n == 0 && !first {
                lines.push(Line::plain(""));
            }
            first = false;
            let listed = if opts.show_noise {
                self.entries.len()
            } else {
                self.entries
                    .iter()
                    .filter(|e| e.class == Class::Visible)
                    .count()
            };
            let hidden = self.entries.len() - listed;
            let mut valid = if self.entries.is_empty() {
                "there are none".to_string()
            } else if listed == 0 {
                "none is listed by default".to_string()
            } else {
                format!("ids run from d1 to d{listed}")
            };
            if hidden > 0 && listed > 0 {
                let more = if hidden == 1 {
                    "1 more is hidden".to_string()
                } else {
                    format!("{hidden} more are hidden")
                };
                valid.push_str(&format!("; {more}, see {}", flags::SHOW_NOISE));
            } else if hidden > 0 {
                valid.push_str(&format!(
                    "; {hidden} more are hidden, see {}",
                    flags::SHOW_NOISE
                ));
            }
            lines.extend(hanging(
                &format!(
                    "error: no diagnostic with id `{}` ({valid})",
                    sanitize(&capped(id, MAX_LABEL_BYTES / 4))
                ),
                width,
            ));
        }
        if !first || self.meta > 0 || !self.entries.is_empty() {
            if !lines.is_empty() {
                lines.push(Line::plain(""));
            }
            lines.extend(self.footer(opts, &sel, width, approx));
        }
        paint(lines, opts.color)
    }

    /// The counts line and the commands that show more.
    fn footer(
        &self,
        opts: &RenderOptions,
        sel: &Selection,
        width: usize,
        approx: bool,
    ) -> Vec<Line> {
        let mut shown = (0usize, 0usize, 0usize);
        for &i in sel.expanded.iter().chain(&sel.collapsed) {
            let e = &self.entries[i];
            match level_rank(&e.d.level) {
                0 => shown.0 += e.repeats,
                1 => shown.1 += e.repeats,
                _ => shown.2 += e.repeats,
            }
        }
        let mut parts: Vec<String> = Vec::new();
        if shown.0 > 0 {
            parts.push(plural(shown.0, "error", "errors"));
        }
        if shown.1 > 0 {
            parts.push(plural(shown.1, "warning", "warnings"));
        }
        if shown.2 > 0 {
            parts.push(plural(shown.2, "other message", "other messages"));
        }
        let mut text = if parts.is_empty() {
            "no diagnostics shown".to_string()
        } else {
            format!("{} shown", parts.join(", "))
        };
        let noise: usize = sel
            .hidden_noise
            .iter()
            .map(|&i| self.entries[i].repeats)
            .sum();
        let echo: usize = sel
            .hidden_echo
            .iter()
            .map(|&i| self.entries[i].repeats)
            .sum();
        let mut hidden: Vec<String> = Vec::new();
        if noise > 0 {
            hidden.push(format!(
                "{} from generated code",
                plural(noise, "warning", "warnings")
            ));
        }
        if echo > 0 {
            hidden.push(format!(
                "{} repeated inside generated code",
                plural(echo, "error", "errors")
            ));
        }
        if !hidden.is_empty() {
            text.push_str(&format!("; hidden: {}", hidden.join(", ")));
        }
        let filtered: usize = sel.filtered.iter().map(|&i| self.entries[i].repeats).sum();
        if filtered > 0 {
            text.push_str(&format!(
                "; not selected by --only: {}",
                plural(filtered, "diagnostic", "diagnostics")
            ));
        }
        let mut out = vec![fit(Line::plain(text), width)];
        if approx {
            out.extend(hanging(
                "~ marks an approximate position: the whole construct (~~: the whole expression)",
                width,
            ));
        }
        if noise + echo > 0 {
            let args = hint_args(&[], kept_detail(opts), kept_limit(opts), true);
            out.push(Line::plain(format!(
                "more: {}   (show hidden generated-code diagnostics)",
                self.command_text(opts, &args)
            )));
        }
        if opts.detail == Detail::Summary {
            if let Some(&first) = sel.collapsed.first() {
                let args = hint_args(
                    std::slice::from_ref(&self.entries[first].id),
                    Some(Detail::Snippet),
                    None,
                    opts.show_noise,
                );
                out.push(Line::plain(format!(
                    "more: {}   (expand one diagnostic)",
                    self.command_text(opts, &args)
                )));
            }
        }
        if sel.expanded.len() < sel.visible.len()
            && opts.only.is_empty()
            && opts.detail != Detail::Summary
        {
            let args = hint_args(
                &[],
                kept_detail(opts),
                Some(opts.limit + 3),
                opts.show_noise,
            );
            out.push(Line::plain(format!(
                "more: {}   (expand more diagnostics)",
                self.command_text(opts, &args)
            )));
        }
        out
    }

    /// The expanded form of a diagnostic at the given detail.
    fn block(&self, e: &Entry<'_>, opts: &RenderOptions, width: usize) -> (Vec<Line>, bool) {
        let detail = opts.detail;
        let mut out: Vec<Line> = Vec::new();
        let head_lines = self.header_lines(e, width);
        let snippet = if detail >= Detail::Snippet {
            Some(self.snippet_for(e, width))
        } else {
            None
        };
        let mut approx = snippet.as_ref().is_some_and(|s| s.2);
        let w = snippet.as_ref().map_or(1, |s| s.0);
        let pad = self.gutter(w);
        out.extend(head_lines);
        let id = self.id_tag(e);
        let room = width.saturating_sub(pad.len() + 5 + cols(&id) + 1);
        let loc = self.loc_text(e, room, false);
        let mut arrow = Line::plain(format!("{pad}--> {loc} {id}"));
        let a = pad.len();
        arrow = arrow.styled(a, a + 3, Style::Gutter);
        out.push(arrow);
        if let Some((_, rows, _)) = snippet {
            if !rows.is_empty() {
                let mut blank = Line::default();
                blank.push(&format!("{pad} "), None);
                blank.push("|", Some(Style::Gutter));
                out.push(blank);
            }
            out.extend(rows);
        }
        let mut notes: Vec<(Style, &'static str, String)> = Vec::new();
        if let Some((span, _)) = e.anchor {
            if let Some(seg) = &span.segment {
                notes.push((Style::Note, "", self.construct(seg).sentence));
            }
        }
        if let Some(rule) = &e.rule {
            notes.push((Style::Help, "help", rule.help.clone()));
        }
        if let Some(root) = e.same_cause {
            notes.push((
                Style::Note,
                "note",
                format!(
                    "same cause as {} (fix that one first)",
                    self.entries[root].id
                ),
            ));
        }
        if let Some(original) = e.echo_of {
            notes.push((
                Style::Note,
                "note",
                format!(
                    "repeat of {} (the same error reported inside generated code)",
                    self.entries[original].id
                ),
            ));
        }
        if e.echoes > 0 && !opts.show_noise {
            notes.push((
                Style::Note,
                "note",
                format!(
                    "also reported {} inside generated code (hidden; use {})",
                    plural(e.echoes, "time", "times"),
                    flags::SHOW_NOISE
                ),
            ));
        }
        if detail >= Detail::Context {
            let first = e.d.message.lines().next().unwrap_or("");
            let title = self.title(e);
            if sanitize(first) != title
                || e.d.message.lines().count() > 1
                || cols(&title) + 16 > width
            {
                let (msg, cut) = truncate_bytes(&e.d.message, MAX_MESSAGE_BYTES);
                let mut m = sanitize(&msg);
                if cut {
                    m.push_str(" [truncated]");
                }
                notes.push((Style::Note, "rustc", m));
            }
            notes.push((Style::Note, "mapped", self.provenance(e)));
        }
        for (style, label, text) in notes {
            out.extend(self.note_lines(&pad, style, label, &text, width));
        }
        if detail >= Detail::Context {
            let (children, children_approx) = self.children_lines(e, &pad, width);
            approx |= children_approx;
            out.extend(children);
            out.extend(self.generated_lines(e, &pad, width));
        }
        if detail >= Detail::Raw {
            out.extend(self.raw_lines(e, &pad, width));
        }
        if let Some(next) = detail.deeper() {
            let args = hint_args(
                std::slice::from_ref(&e.id),
                Some(next),
                None,
                opts.show_noise,
            );
            out.extend(self.note_lines(
                &pad,
                Style::Dim,
                "more",
                &self.command(opts, &args),
                usize::MAX / 4,
            ));
        }
        (out, approx)
    }

    /// A `= label: text` note, wrapped under its text.
    fn note_lines(
        &self,
        pad: &str,
        style: Style,
        label: &str,
        text: &str,
        width: usize,
    ) -> Vec<Line> {
        let prefix = if label.is_empty() {
            format!("{pad} = ")
        } else {
            format!("{pad} = {label}: ")
        };
        let indent = " ".repeat(cols(&prefix));
        let avail = width.saturating_sub(cols(&prefix)).max(10);
        let wrapped = wrap(&sanitize(text), avail);
        let mut lines = Vec::new();
        for (i, w) in wrapped.into_iter().enumerate() {
            let mut line = Line::default();
            if i == 0 {
                line.push(&format!("{pad} "), None);
                line.push("=", Some(Style::Gutter));
                line.push(" ", None);
                if !label.is_empty() {
                    line.push(&format!("{label}:"), Some(style));
                    if !w.is_empty() {
                        line.push(" ", None);
                    }
                }
            } else {
                line.push(&indent, None);
            }
            line.push(&w, None);
            lines.push(fit(line, width));
        }
        lines
    }

    /// One sentence on how precisely the location was found.
    fn provenance(&self, e: &Entry<'_>) -> String {
        let Some(p) = e.d.primary.as_ref() else {
            return match e.anchor {
                Some(_) => "rustc gave no primary span; the location is a related span".to_string(),
                None => "rustc gave no span".to_string(),
            };
        };
        let via = p
            .via_macro
            .as_ref()
            .map(|m| format!(" (through the call of `{}`)", sanitize(m)))
            .unwrap_or_default();
        match p.precision {
            Precision::Exact => format!("exactly: the generated text is identical to yours{via}"),
            Precision::Segment => format!(
                "to the whole construct: rustc pointed into generated code produced from it{via}"
            ),
            Precision::Expression => format!(
                "to the whole expression: rustc pointed into code produced from several parts of it{via}"
            ),
            Precision::Unmapped { reason } => {
                format!("nowhere in your program: the span is in {}", reason_words(reason))
            }
        }
    }

    /// Notes, help and edits of the child diagnostics.
    fn children_lines(&self, e: &Entry<'_>, pad: &str, width: usize) -> (Vec<Line>, bool) {
        let mut out = Vec::new();
        let mut approx = false;
        let mut shown = 0;
        let flat = flatten_children(e.d);
        let mut hidden = 0;
        for (c, depth) in flat {
            if is_volatile_note(&c.message) {
                hidden += 1;
                continue;
            }
            if shown >= MAX_NOTES {
                hidden += 1;
                continue;
            }
            shown += 1;
            let (label, style) = match c.level {
                Level::Help => ("help", Style::Help),
                _ => ("note", Style::Note),
            };
            let (mut text, cut) = truncate_bytes(&c.message, MAX_MESSAGE_BYTES);
            if cut {
                text.push_str(" [truncated]");
            }
            let others: Vec<String> = c
                .primary
                .iter()
                .chain(&c.secondary)
                .filter(|s| s.marigold.is_none())
                .filter_map(|s| s.label.as_deref())
                .filter(|l| !l.is_empty())
                .fold(Vec::new(), |mut acc, l| {
                    let l = capped(l, MAX_LABEL_BYTES / 4);
                    if !acc.contains(&l) {
                        acc.push(l);
                    }
                    acc
                });
            if c.level == Level::Help && others.len() > 1 {
                let shown_labels = others
                    .iter()
                    .take(MAX_CHILD_LABELS)
                    .cloned()
                    .collect::<Vec<_>>();
                text.push_str(": ");
                text.push_str(&shown_labels.join("; "));
                if others.len() > MAX_CHILD_LABELS {
                    text.push_str(&format!(" (and {} more)", others.len() - MAX_CHILD_LABELS));
                }
            }
            let has_edit = edit_is_applicable(&c.suggestion_spans());
            if let Some((span, _)) = anchor_of(c).filter(|_| !has_edit) {
                if let Some(m) = span.marigold {
                    let tilde = match span.precision {
                        Precision::Segment => "~",
                        Precision::Expression => "~~",
                        _ => "",
                    };
                    approx |= !tilde.is_empty();
                    text.push_str(&format!(
                        " (at {}:{}:{}{tilde})",
                        self.name_for_display(),
                        m.start.line,
                        m.start.column
                    ));
                }
            }
            let indent = "  ".repeat(depth);
            let t = text;
            let lbl = format!("{indent}{label}");
            out.extend(self.note_lines(pad, style, &lbl, &t, width));
            out.extend(self.suggestion_lines(c, pad, width));
        }
        if hidden > 0 {
            out.extend(self.note_lines(
                pad,
                Style::Dim,
                "note",
                &format!("{} hidden (long type names and lint switches that mean nothing in Marigold; see the raw level)", plural(hidden, "more note", "more notes")),
                width,
            ));
        }
        (out, approx)
    }

    /// The edit of a help child: exact Marigold ranges when proven, else a refusal.
    fn suggestion_lines(&self, c: &MappedDiagnostic, pad: &str, width: usize) -> Vec<Line> {
        let spans = c.suggestion_spans();
        if spans.is_empty() {
            return Vec::new();
        }
        if !edit_is_applicable(&spans) {
            return self.note_lines(
                pad,
                Style::Dim,
                "edit",
                "rustc's edit is for the generated Rust and cannot be applied to your source",
                width,
            );
        }
        let parts = spans.len();
        let mut literal = true;
        let mut text = if parts > 1 {
            format!("one edit with {parts} parts, apply all or none:")
        } else {
            "one edit:".to_string()
        };
        for (n, s) in spans.iter().enumerate() {
            let (Some(m), Some(g)) = (s.marigold, s.suggestion.as_ref()) else {
                continue;
            };
            let old_text = self
                .ctx
                .source
                .get(m.range.start..m.range.end)
                .unwrap_or("");
            let at = format!("{}:{}", m.start.line, m.start.column);
            let (new, new_literal) = describe_text(&g.replacement);
            let (old, old_literal) = describe_text(old_text);
            literal &= new_literal && old_literal;
            let step = if old_text.is_empty() {
                format!("insert {new} at {at}")
            } else if g.replacement.is_empty() {
                format!("delete {old} at {at}")
            } else {
                format!("replace {old} at {at} with {new}")
            };
            if parts > 1 {
                text.push_str(&format!(" ({}) {step};", n + 1));
            } else {
                text.push_str(&format!(" {step}"));
            }
        }
        if !literal {
            text.push_str(" (the full text is in the JSON output)");
        }
        self.note_lines(pad, Style::Help, "edit", &text, width)
    }

    /// The annotated line of generated Rust rustc pointed at, when it is in the program.
    fn generated_lines(&self, e: &Entry<'_>, pad: &str, width: usize) -> Vec<Line> {
        let Some(p) = e.d.primary.as_ref() else {
            return Vec::new();
        };
        let Some(raw) = p.raw.as_ref() else {
            return Vec::new();
        };
        let in_generated = p.via_macro.is_none()
            && matches!(
                p.precision,
                Precision::Exact
                    | Precision::Segment
                    | Precision::Expression
                    | Precision::Unmapped {
                        reason: UnmappedReason::Glue | UnmappedReason::MultipleExpressions
                    }
            );
        let rust = &self.ctx.generated.rust;
        let start = raw.byte_start.checked_sub(self.ctx.prefix.len());
        let (Some(start), true) = (start, in_generated) else {
            return self.note_lines(
                pad,
                Style::Dim,
                "generated",
                &format!(
                    "rustc pointed at {}:{}:{}, which is not in the generated program",
                    display_file(&raw.file_name),
                    raw.line_start,
                    raw.column_start
                ),
                width,
            );
        };
        let end = raw.byte_end.saturating_sub(self.ctx.prefix.len());
        if start > rust.len() || !rust.is_char_boundary(start) {
            return Vec::new();
        }
        #[cfg(test)]
        bump(&EXCERPTS, 1);
        let line_no = self.gen_index.line_col(start, ColumnUnit::Chars).line;
        let line_end = self
            .gen_index
            .line_range(line_no)
            .map_or(rust.len(), |r| r.end);
        let end = end.clamp(start, line_end);
        let ann = Ann {
            start,
            end,
            primary: true,
            approx: false,
            label: None,
        };
        let w = (line_no + self.prefix_newlines)
            .to_string()
            .len()
            .max(pad.len());
        let (rows, _) = snippet_rows(
            rust,
            &self.gen_index,
            self.prefix_newlines,
            &[ann],
            width,
            w,
            level_style(&e.d.level),
        );
        let mut out = self.note_lines(
            pad,
            Style::Dim,
            "generated Rust",
            &format!(
                "{}:{}:{}",
                display_file(&raw.file_name),
                raw.line_start,
                raw.column_start
            ),
            width,
        );
        out.extend(rows);
        out
    }

    /// rustc's own rendered text, verbatim.
    fn raw_lines(&self, e: &Entry<'_>, pad: &str, width: usize) -> Vec<Line> {
        let Some(r) = e.d.rendered.as_ref() else {
            return self.note_lines(pad, Style::Dim, "rustc", "gave no rendered text", width);
        };
        let (t, cut) = truncate_bytes(r.trim_end_matches('\n'), MAX_RAW_BYTES);
        let mut out = self.note_lines(
            pad,
            Style::Dim,
            "rustc said (about the generated Rust, verbatim)",
            "",
            width,
        );
        for l in t.split('\n') {
            out.push(Line::plain(format!(
                "{pad}   | {}",
                sanitize(l.trim_end_matches('\r'))
            )));
        }
        if cut {
            out.push(Line::plain(format!("{pad}   | [truncated]")));
        }
        out
    }

    /// Every mapped span of a diagnostic, once each, primary first.
    fn annotations<'e>(&self, e: &'e Entry<'a>) -> Vec<(&'e MappedSpan, Role)> {
        fn push<'x>(out: &mut Vec<(&'x MappedSpan, Role)>, span: &'x MappedSpan, role: Role) {
            if let Some(m) = span.marigold {
                let dup = out.iter().any(|(x, r)| {
                    x.marigold.map(|n| n.range) == Some(m.range)
                        && (*r == Role::Primary) == (role == Role::Primary)
                        && x.label == span.label
                });
                if !dup {
                    out.push((span, role));
                }
            }
        }
        let mut out: Vec<(&'e MappedSpan, Role)> = Vec::new();
        if let Some(p) = &e.d.primary {
            push(&mut out, p, Role::Primary);
        }
        for s in &e.d.secondary {
            push(
                &mut out,
                s,
                if s.is_primary {
                    Role::Primary
                } else {
                    Role::Secondary
                },
            );
        }
        if out.is_empty() {
            if let Some((span, role)) = e.anchor {
                push(&mut out, span, role);
            }
        }
        out
    }

    /// The snippet rows and the gutter width for a diagnostic.
    fn snippet_for(&self, e: &Entry<'_>, width: usize) -> (usize, Vec<Line>, bool) {
        let anns: Vec<Ann> = self
            .annotations(e)
            .into_iter()
            .filter_map(|(span, role)| {
                let m = span.marigold?;
                Some(Ann {
                    start: m.range.start,
                    end: m.range.end,
                    primary: role == Role::Primary
                        || e.anchor.is_some_and(|(a, _)| std::ptr::eq(a, span)),
                    approx: matches!(span.precision, Precision::Segment | Precision::Expression),
                    label: span
                        .label
                        .as_ref()
                        .filter(|l| !l.is_empty())
                        .map(|l| oneline(&capped(l, MAX_LABEL_BYTES))),
                })
            })
            .collect();
        if anns.is_empty() {
            return (1, Vec::new(), false);
        }
        #[cfg(test)]
        bump(&SNIPPETS, 1);
        let max_line = anns
            .iter()
            .map(|a| {
                self.index
                    .line_col(a.end.max(a.start), ColumnUnit::Chars)
                    .line
            })
            .max()
            .unwrap_or(1);
        let w = max_line.to_string().len();
        let (rows, approx) = snippet_rows(
            self.ctx.source,
            &self.index,
            0,
            &anns,
            width,
            w,
            level_style(&e.d.level),
        );
        (w, rows, approx)
    }

    /// The constructs a segment is part of, innermost first, with a sentence that names them.
    ///
    /// The chain follows [`crate::source_map::SourceMap::parent`] for at most eight steps.
    pub fn construct(&self, segment: &SegmentRef) -> Construct {
        let map = &self.ctx.generated.map;
        let segs = map.segments();
        let mut steps = Vec::new();
        let mut at = Some(segment.index);
        while let Some(i) = at {
            if steps.len() >= MAX_STEPS || i >= segs.len() {
                break;
            }
            let s = &segs[i];
            let text = self
                .ctx
                .source
                .get(s.source.start..s.source.end)
                .map(|t| {
                    truncate_cols(
                        &t.split_whitespace().collect::<Vec<_>>().join(" "),
                        MAX_TEXT_COLS,
                    )
                })
                .map(|t| sanitize(&t));
            steps.push(ConstructStep {
                kind: s.kind,
                name: s.name.clone(),
                range: s.source,
                text,
            });
            at = map.parent(i);
        }
        let mut phrases: Vec<String> = Vec::new();
        for (n, step) in steps.iter().enumerate() {
            let enclosing = steps[n..].iter().find_map(|s| s.name.clone());
            let after_part = n > 0
                && step.kind == SegmentKind::Function
                && matches!(
                    steps[n - 1].kind,
                    SegmentKind::FunctionBody | SegmentKind::FunctionSignature
                );
            if !after_part {
                phrases.push(self.phrase(step, enclosing));
            }
        }
        let sentence = if phrases.is_empty() {
            "in code that has no counterpart in your source".to_string()
        } else {
            format!("in {}", phrases.join(" of "))
        };
        Construct { steps, sentence }
    }

    /// The words for one step of a construct path.
    fn phrase(&self, s: &ConstructStep, enclosing: Option<String>) -> String {
        let name = s.name.as_deref().map(sanitize).unwrap_or_default();
        let text = s.text.clone().unwrap_or_default();
        let anon = |what: &str| {
            let at = self.index.line_col(s.range.start, ColumnUnit::Chars);
            format!("the {what} at {}:{}", at.line, at.column)
        };
        match s.kind {
            SegmentKind::Struct => format!("struct `{name}`"),
            SegmentKind::Enum => format!("enum `{name}`"),
            SegmentKind::Function => format!("fn `{name}`"),
            SegmentKind::StreamVariable => format!("stream variable `{name}`"),
            SegmentKind::StreamVariableRunner => format!("the runner of stream variable `{name}`"),
            SegmentKind::ReturningStream => anon("returned stream"),
            SegmentKind::NonReturningStream => anon("output stream"),
            SegmentKind::InputRange | SegmentKind::InputReadFile | SegmentKind::InputSelectAll => {
                format!("input `{text}`")
            }
            SegmentKind::InputVariable => format!("the use of stream variable `{text}`"),
            SegmentKind::SelectAllBranch => format!("`select_all` branch `{text}`"),
            SegmentKind::FunctionSignature => {
                format!(
                    "the signature of fn `{}`",
                    sanitize(&enclosing.unwrap_or_default())
                )
            }
            SegmentKind::FunctionBody => {
                format!(
                    "the body of fn `{}`",
                    sanitize(&enclosing.unwrap_or_default())
                )
            }
            SegmentKind::StructField => format!("field `{name}`"),
            SegmentKind::EnumVariant => format!("variant `{name}`"),
            _ => format!("`.{text}`"),
        }
    }
}

/// Every nested child of a diagnostic with its depth, parents before children.
fn flatten_children(d: &MappedDiagnostic) -> Vec<(&MappedDiagnostic, usize)> {
    fn walk<'x>(
        d: &'x MappedDiagnostic,
        depth: usize,
        out: &mut Vec<(&'x MappedDiagnostic, usize)>,
    ) {
        for c in &d.children {
            out.push((c, depth));
            walk(c, depth + 1, out);
        }
    }
    let mut out = Vec::new();
    walk(d, 0, &mut out);
    out
}

/// Whether every suggestion part of a help child was proven applicable to the Marigold source.
fn edit_is_applicable(spans: &[&MappedSpan]) -> bool {
    !spans.is_empty()
        && spans.iter().all(|s| {
            s.marigold.is_some()
                && s.suggestion
                    .as_ref()
                    .is_some_and(|g| g.applicable_to_marigold)
        })
}

/// A file name of rustc made printable; `/rustc/<hash>/` becomes `rustc:`.
fn display_file(name: &str) -> String {
    let n = oneline(name);
    match n.strip_prefix("/rustc/").and_then(|r| r.split_once('/')) {
        Some((hash, rest)) if hash.len() >= 7 && hash.bytes().all(|b| b.is_ascii_hexdigit()) => {
            format!("rustc:{rest}")
        }
        _ => n,
    }
}

/// Notes whose text changes from run to run or means nothing in Marigold.
fn is_volatile_note(m: &str) -> bool {
    m.contains("the full name for the type has been written to")
        || m.contains("consider using `--verbose` to print the full type name")
        || (m.starts_with("`#[") && m.ends_with("on by default"))
}

/// The words for an unmapped reason.
fn reason_words(r: UnmappedReason) -> &'static str {
    match r {
        UnmappedReason::Glue => "generated code",
        UnmappedReason::ForeignFile => "library or macro code",
        UnmappedReason::MultipleExpressions => "several expressions",
        UnmappedReason::OutsideGeneratedRegion => "outside the generated program",
        UnmappedReason::StaleGeneratedFile => "stale generated file",
        UnmappedReason::InvalidSpan => "invalid span",
        UnmappedReason::StaleSourceMap => "stale source map",
    }
}

/// The bytes and columns of the first unit of `s`: a `\\u{hex}` escape as written by
/// [`sanitize`], which is never split, or one character.
fn unit_of(s: &str) -> (usize, usize) {
    if let Some(body) = s.strip_prefix("\\u{") {
        if let Some(end) = body.bytes().take(9).position(|b| b == b'}') {
            if end > 0 && body.as_bytes()[..end].iter().all(u8::is_ascii_hexdigit) {
                return (end + 4, end + 4);
            }
        }
    }
    let c = s.chars().next().unwrap_or(' ');
    (c.len_utf8(), char_cols(c))
}

/// Greedy word wrap; words wider than the line are split. The work is linear in the text.
fn wrap(text: &str, width: usize) -> Vec<String> {
    let mut lines: Vec<String> = Vec::new();
    for para in text.split('\n') {
        let mut cur = String::new();
        let mut cur_cols = 0;
        for word in para.split(' ') {
            #[cfg(test)]
            bump(&WRAPPED, word.chars().count() + 1);
            let word_cols = cols(word);
            if word_cols <= width {
                if cur.is_empty() {
                    cur.push_str(word);
                    cur_cols = word_cols;
                } else if cur_cols + 1 + word_cols <= width {
                    cur.push(' ');
                    cur.push_str(word);
                    cur_cols += 1 + word_cols;
                } else {
                    lines.push(std::mem::take(&mut cur));
                    cur.push_str(word);
                    cur_cols = word_cols;
                }
                continue;
            }
            if !cur.is_empty() {
                lines.push(std::mem::take(&mut cur));
            }
            let mut used = 0;
            let mut rest = word;
            while !rest.is_empty() {
                let (n, w) = unit_of(rest);
                if used + w > width && !cur.is_empty() {
                    lines.push(std::mem::take(&mut cur));
                    used = 0;
                }
                cur.push_str(&rest[..n]);
                used += w;
                rest = &rest[n..];
            }
            cur_cols = used;
        }
        lines.push(cur);
    }
    lines
}

/// Which entries each part of the output shows.
#[derive(Default)]
struct Selection {
    visible: Vec<usize>,
    expanded: Vec<usize>,
    collapsed: Vec<usize>,
    omitted: usize,
    hidden_noise: Vec<usize>,
    hidden_echo: Vec<usize>,
    filtered: Vec<usize>,
    unknown: Vec<String>,
}

/// One step of a construct path.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct ConstructStep {
    /// What the segment is, for example [`SegmentKind::StreamMap`].
    pub kind: SegmentKind,
    /// The declared name of a function, struct, enum, field, variant or stream variable.
    pub name: Option<String>,
    /// Byte range of the segment in the Marigold source.
    pub range: ByteRange,
    /// The segment's Marigold text with whitespace collapsed and shortened to about 30 columns.
    pub text: Option<String>,
}

/// Where a span sits in the program's constructs, as steps and as a sentence.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct Construct {
    /// The segment chain, innermost first.
    pub steps: Vec<ConstructStep>,
    /// An English sentence that starts with `in` and names the constructs, for example ``in the body of fn `f` ``.
    pub sentence: String,
}

/// An annotation on a text: byte range, marks and label.
struct Ann {
    start: usize,
    end: usize,
    primary: bool,
    approx: bool,
    label: Option<String>,
}

/// The text of one shown character.
struct Cell {
    text: String,
}

/// A line without its terminator and carriage return.
fn line_body(text: &str, range: ByteRange) -> &str {
    let body = &text[range.start..range.end];
    body.strip_suffix('\r').unwrap_or(body)
}

/// What a character is shown as and its columns.
fn cell_of(c: char, at: usize) -> (String, usize) {
    if c == '\t' {
        ("    ".to_string(), 4)
    } else if c == '\u{feff}' && at == 0 {
        (String::new(), 0)
    } else if needs_escape(c) {
        let t = format!("\\u{{{:x}}}", c as u32);
        let w = t.len();
        (t, w)
    } else {
        (c.to_string(), char_cols(c))
    }
}

/// The columns of a character as shown.
fn cell_width(c: char, at: usize) -> usize {
    if c == '\t' {
        4
    } else if c == '\u{feff}' && at == 0 {
        0
    } else if needs_escape(c) {
        format!("\\u{{{:x}}}", c as u32).len()
    } else {
        char_cols(c)
    }
}

/// The display column of a byte offset within a line.
fn col_of(text: &str, range: ByteRange, upto: usize) -> usize {
    let body = line_body(text, range);
    let mut cols = 0;
    for (i, c) in body.char_indices() {
        #[cfg(test)]
        bump(&SCANNED, 1);
        if range.start + i >= upto {
            break;
        }
        cols += cell_width(c, range.start + i);
    }
    cols
}

/// The characters of a line whose columns lie in `w0..w1`, keeping combining marks with their base.
fn window_cells(text: &str, range: ByteRange, w0: usize, w1: usize) -> (Vec<Cell>, usize, usize) {
    let body = line_body(text, range);
    let mut at = 0;
    let mut out: Vec<Cell> = Vec::new();
    let mut first: Option<usize> = None;
    let mut last = 0;
    let mut base_kept = w0 == 0;
    for (i, c) in body.char_indices() {
        #[cfg(test)]
        bump(&SCANNED, 1);
        let (t, w) = cell_of(c, range.start + i);
        let (cs, ce) = (at, at + w);
        at = ce;
        if cs > w1 {
            break;
        }
        let keep = if w == 0 {
            base_kept && cs <= w1
        } else {
            let k = cs >= w0 && ce <= w1;
            base_kept = k;
            k
        };
        if keep {
            #[cfg(test)]
            bump(&CELLS, 1);
            if first.is_none() {
                first = Some(cs);
            }
            last = last.max(ce);
            out.push(Cell { text: t });
        }
    }
    let first = first.unwrap_or(w0);
    (out, first, last.max(first))
}

/// The display width of a line.
fn total_cols(text: &str, range: ByteRange) -> usize {
    col_of(text, range, usize::MAX)
}

/// The part of an annotation that falls on one source line, in display columns.
struct PortionAnn {
    c0: usize,
    c1: usize,
    start: usize,
    primary: bool,
    approx: bool,
    label: Option<String>,
}

/// The slice of a source line that is shown, in display columns of the full line.
struct Window {
    start: usize,
    end: usize,
    cut_left: bool,
    cut_right: bool,
}

impl Window {
    /// Whether an annotation lies entirely outside the shown part of a cut line.
    fn hides(&self, p: &PortionAnn) -> bool {
        (self.cut_left && p.c1 <= self.start) || (self.cut_right && p.c0 >= self.end)
    }

    /// Column in the shown row of a column of the full line.
    fn offset(&self, column: usize) -> usize {
        column.saturating_sub(self.start) + if self.cut_left { 3 } else { 0 }
    }

    /// First and one-past-last shown column of an annotation, at least one mark wide.
    fn shift(&self, p: &PortionAnn) -> (usize, usize) {
        let from = p.c0.max(self.start);
        (
            self.offset(from),
            self.offset(p.c1.min(self.end).max(from + 1)),
        )
    }
}

/// The largest character boundary of `text` that is at most `at`.
fn snap(text: &str, at: usize) -> usize {
    let mut at = at.min(text.len());
    while !text.is_char_boundary(at) {
        at -= 1;
    }
    at
}

/// Splits every annotation into the pieces that lie on each line, trimmed of blanks.
///
/// The result maps a 1-based line number to `(annotation index, start byte, end byte)`. An
/// annotation longer than `MAX_MULTI_LINES + 1` lines keeps only its first and last line.
fn portions_per_line(
    text: &str,
    index: &LineIndex<'_>,
    anns: &[Ann],
) -> BTreeMap<usize, Vec<(usize, usize, usize)>> {
    let mut per_line: BTreeMap<usize, Vec<(usize, usize, usize)>> = BTreeMap::new();
    for (ai, a) in anns.iter().enumerate() {
        let s = snap(text, a.start);
        let e = snap(text, a.end.max(a.start));
        let first = index.line_col(s, ColumnUnit::Chars).line;
        let last = if e > s {
            index.line_col(e - 1, ColumnUnit::Chars).line
        } else {
            first
        };
        let span_lines: Vec<usize> = if last - first <= MAX_MULTI_LINES {
            (first..=last).collect()
        } else {
            vec![first, last]
        };
        for l in span_lines {
            let lr = index
                .line_range(l)
                .unwrap_or(ByteRange { start: 0, end: 0 });
            let mut ps = if l == first { s } else { snap(text, lr.start) };
            let mut pe = if l == last { e } else { snap(text, lr.end) };
            let seg = &text[ps..pe.max(ps)];
            if l != first {
                let lead = seg.len() - seg.trim_start().len();
                ps += lead;
            }
            if l != last {
                let trimmed = text[ps..pe.max(ps)].trim_end().len();
                pe = ps + trimmed;
            }
            per_line.entry(l).or_default().push((ai, ps, pe.max(ps)));
        }
    }
    per_line
}

/// The columns to keep in view on a long line: the primary marks first, then every other
/// annotation that still fits next to them, nearest first.
fn focus(pas: &[PortionAnn], avail: usize) -> (usize, usize) {
    let room = avail.saturating_sub(6);
    let seeds: Vec<usize> = if pas.iter().any(|p| p.primary) {
        (0..pas.len()).filter(|&i| pas[i].primary).collect()
    } else {
        (0..pas.len())
            .min_by_key(|&i| (pas[i].c0, i))
            .into_iter()
            .collect()
    };
    let Some(&first) = seeds.first() else {
        return (0, 0);
    };
    let mut lo = pas[first].c0;
    let mut hi = pas[first].c1;
    let mut order: Vec<usize> = (0..pas.len()).filter(|i| *i != first).collect();
    order.sort_by_key(|&i| (!pas[i].primary, pas[i].c0.abs_diff(pas[first].c0), i));
    for i in order {
        let (l, h) = (lo.min(pas[i].c0), hi.max(pas[i].c1));
        if h - l <= room {
            lo = l;
            hi = h;
        }
    }
    (lo, hi.min(lo + room.max(1)).max(lo + 1))
}

/// The window of a long line that keeps the annotated columns `lo..hi` in view.
fn choose_window(total: usize, avail: usize, lo: usize, hi: usize) -> (usize, usize) {
    if total <= avail {
        return (0, total.max(hi));
    }
    let need = hi.saturating_sub(lo);
    let room = avail.saturating_sub(6);
    if need >= room {
        (lo, lo + room)
    } else {
        let start = lo.saturating_sub((room - need) / 2);
        (start, (start + room).min(total.max(hi)))
    }
}

/// One `NN | text` row, windowed to the room available.
fn plain_row(
    text: &str,
    lr: ByteRange,
    number: usize,
    gw: usize,
    avail: usize,
    width: usize,
) -> Line {
    let total = total_cols(text, lr);
    let (cells, _, last) = window_cells(
        text,
        lr,
        0,
        if total <= avail {
            total
        } else {
            avail.saturating_sub(3)
        },
    );
    let mut shown: String = cells.iter().map(|c| c.text.as_str()).collect();
    if last < total {
        shown.push_str("...");
    }
    let mut l = Line::default();
    l.push(&format!("{number:>gw$} "), None);
    l.push("|", Some(Style::Gutter));
    l.push(" ", None);
    l.push(&shown, None);
    fit(l, width)
}

/// Draws annotated source lines: the source row, the mark row and the label rows.
struct LineRows<'t> {
    text: &'t str,
    line_base: usize,
    anns: &'t [Ann],
    width: usize,
    gw: usize,
    primary_style: Style,
    approx: std::cell::Cell<bool>,
}

impl LineRows<'_> {
    /// Blanks as wide as the line-number gutter.
    fn gutter(&self) -> String {
        " ".repeat(self.gw)
    }

    /// All rows of one annotated line.
    fn rows_for_line(
        &self,
        index: &LineIndex<'_>,
        l: usize,
        parts: &[(usize, usize, usize)],
        avail: usize,
    ) -> Vec<Line> {
        let lr = index
            .line_range(l)
            .unwrap_or(ByteRange { start: 0, end: 0 });
        let all = self.portions(index, l, lr, parts);
        let (window, source_row) = self.source_row(lr, l, avail, &all);
        let (pas, hidden): (Vec<PortionAnn>, Vec<PortionAnn>) =
            all.into_iter().partition(|p| !window.hides(p));
        let mut rows = vec![source_row];
        let labelled: Vec<usize> = (0..pas.len()).filter(|&i| pas[i].label.is_some()).collect();
        let owner = labelled
            .iter()
            .copied()
            .max_by_key(|&i| (window.shift(&pas[i]).1, window.shift(&pas[i]).0, i))
            .filter(|&i| {
                window.shift(&pas[i]).1
                    + 1
                    + cols(pas[i].label.as_deref().unwrap_or(""))
                    + self.gw
                    + 3
                    <= self.width
            });
        rows.push(self.mark_row(&window, &pas, owner));
        let mut pending: Vec<usize> = labelled.into_iter().filter(|&i| Some(i) != owner).collect();
        pending.sort_by_key(|&i| (window.shift(&pas[i]).0, i));
        if !pending.is_empty() {
            rows.extend(self.label_rows(&window, &pas, &pending, owner, avail));
        }
        rows.extend(self.hidden_rows(index, &hidden));
        rows
    }

    /// One `= also: at column N: label` row for each annotation that is out of view on a cut line.
    fn hidden_rows(&self, index: &LineIndex<'_>, hidden: &[PortionAnn]) -> Vec<Line> {
        let mut rows = Vec::new();
        for p in hidden.iter().take(MAX_HIDDEN_ROWS) {
            let column = index.line_col(p.start, ColumnUnit::Chars).column;
            let mut text = format!("at column {column}");
            if let Some(label) = p.label.as_deref() {
                text.push_str(": ");
                text.push_str(label);
            }
            let room = self.width.saturating_sub(self.gw + 9).max(10);
            let mut row = Line::default();
            row.push(&format!("{} ", self.gutter()), None);
            row.push("=", Some(Style::Gutter));
            row.push(" ", None);
            row.push("also:", Some(Style::Note));
            row.push(" ", None);
            row.push(&truncate_cols(&text, room), None);
            rows.push(fit(row, self.width));
        }
        if hidden.len() > MAX_HIDDEN_ROWS {
            let more = hidden.len() - MAX_HIDDEN_ROWS;
            rows.push(fit(
                Line::plain(format!(
                    "{} = also: and {more} more out of view",
                    self.gutter()
                )),
                self.width,
            ));
        }
        rows
    }

    /// The pieces of the annotations on line `l`, in display columns.
    fn portions(
        &self,
        index: &LineIndex<'_>,
        l: usize,
        lr: ByteRange,
        parts: &[(usize, usize, usize)],
    ) -> Vec<PortionAnn> {
        parts
            .iter()
            .map(|&(ai, ps, pe)| {
                let a = &self.anns[ai];
                let c0 = col_of(self.text, lr, ps);
                let c1 = col_of(self.text, lr, pe).max(c0 + 1);
                let last_line = index
                    .line_col(
                        a.end
                            .max(a.start)
                            .saturating_sub(usize::from(a.end > a.start)),
                        ColumnUnit::Chars,
                    )
                    .line;
                PortionAnn {
                    c0,
                    c1,
                    start: ps,
                    primary: a.primary,
                    approx: a.approx,
                    label: if last_line == l {
                        a.label.clone()
                    } else {
                        None
                    },
                }
            })
            .collect()
    }

    /// The `NN | text` row, windowed around the annotations, and the window it shows.
    fn source_row(
        &self,
        lr: ByteRange,
        l: usize,
        avail: usize,
        pas: &[PortionAnn],
    ) -> (Window, Line) {
        let total = total_cols(self.text, lr);
        let (lo, hi) = focus(pas, avail);
        let (w0, w1) = choose_window(total, avail, lo, hi);
        let (cells, first, last) = window_cells(self.text, lr, w0, w1);
        let start = if w0 == 0 { 0 } else { first };
        let window = Window {
            start,
            end: last,
            cut_left: start > 0,
            cut_right: last < total,
        };
        let mut shown = String::new();
        if window.cut_left {
            shown.push_str("...");
        }
        for c in &cells {
            shown.push_str(&c.text);
        }
        if last < total {
            shown.push_str("...");
        }
        let mut row = Line::default();
        row.push(&format!("{:>gw$} ", l + self.line_base, gw = self.gw), None);
        row.push("|", Some(Style::Gutter));
        row.push(" ", None);
        row.push(&shown, None);
        (window, fit(row, self.width))
    }

    /// The row of `^`, `-` and `~` marks, with the label that fits inline.
    fn mark_row(&self, window: &Window, pas: &[PortionAnn], owner: Option<usize>) -> Line {
        let mut order: Vec<usize> = (0..pas.len()).collect();
        order.sort_by_key(|&i| pas[i].primary);
        let mut buf: Vec<Option<(char, Style)>> = Vec::new();
        for i in order {
            let p = &pas[i];
            let (a, b) = window.shift(p);
            if buf.len() < b {
                buf.resize(b, None);
            }
            let (ch, st) = match (p.approx, p.primary) {
                (true, true) => ('~', self.primary_style),
                (true, false) => ('~', Style::Secondary),
                (false, true) => ('^', self.primary_style),
                (false, false) => ('-', Style::Secondary),
            };
            for slot in buf.iter_mut().take(b).skip(a) {
                *slot = Some((ch, st));
            }
        }
        if buf.iter().any(|c| matches!(c, Some(('~', _)))) {
            self.approx.set(true);
        }
        let mut body = Line::default();
        for slot in &buf {
            match slot {
                Some((ch, st)) => body.push(&ch.to_string(), Some(*st)),
                None => body.push(" ", None),
            }
        }
        if let Some(o) = owner {
            let (_, b) = window.shift(&pas[o]);
            while cols(&body.text) < b {
                body.push(" ", None);
            }
            body.push(" ", None);
            body.push(pas[o].label.as_deref().unwrap_or(""), None);
        }
        let mut row = self.gutter_row();
        let base = row.text.len();
        row.text.push_str(&body.text);
        for m in &body.marks {
            row.marks.push((m.0 + base, m.1 + base, m.2));
        }
        fit(trim_end(row), self.width)
    }

    /// An empty `  |` row.
    fn gutter_row(&self) -> Line {
        let mut row = Line::default();
        row.push(&format!("{} ", self.gutter()), None);
        row.push("|", Some(Style::Gutter));
        row.push(" ", None);
        row
    }

    /// The stacked labels that did not fit inline, rightmost first, joined to their marks by stems.
    fn label_rows(
        &self,
        window: &Window,
        pas: &[PortionAnn],
        pending: &[usize],
        owner: Option<usize>,
        avail: usize,
    ) -> Vec<Line> {
        let stem_row = |upto: usize, label: Option<&str>| -> Line {
            let mut r = String::new();
            let mut at = 0;
            for &j in &pending[..upto] {
                let c = window.shift(&pas[j]).0;
                if c < at {
                    continue;
                }
                r.push_str(&" ".repeat(c - at));
                r.push('|');
                at = c + 1;
            }
            if let Some(label) = label {
                let c = window
                    .shift(&pas[pending[upto]])
                    .0
                    .min(avail.saturating_sub(20));
                r.push_str(&" ".repeat(c.saturating_sub(at)));
                r.push_str(label);
            }
            let mut l = self.gutter_row();
            l.push(&r, None);
            trim_end(l)
        };
        let mut rows = Vec::new();
        if !(pending.len() == 1 && owner.is_none()) {
            rows.push(fit(stem_row(pending.len(), None), self.width));
        }
        for upto in (0..pending.len()).rev() {
            let label = pas[pending[upto]].label.clone().unwrap_or_default();
            let c = window
                .shift(&pas[pending[upto]])
                .0
                .min(avail.saturating_sub(20));
            for part in wrap(&label, avail.saturating_sub(c).max(10)) {
                rows.push(fit(stem_row(upto, Some(&part)), self.width));
            }
        }
        rows
    }
}

/// Source rows with marks and labels for a set of annotations of one text.
///
/// `line_base` is added to the displayed line numbers, `gw` is the width of the line-number
/// gutter and `primary_style` colours the marks of primary annotations.
fn snippet_rows(
    text: &str,
    index: &LineIndex<'_>,
    line_base: usize,
    anns: &[Ann],
    width: usize,
    gw: usize,
    primary_style: Style,
) -> (Vec<Line>, bool) {
    let per_line = portions_per_line(text, index, anns);
    let renderer = LineRows {
        text,
        line_base,
        anns,
        width,
        gw,
        primary_style,
        approx: std::cell::Cell::new(false),
    };
    let avail = width.saturating_sub(gw + 3).max(10);
    let mut rows: Vec<Line> = Vec::new();
    let mut prev: Option<usize> = None;
    for (l, parts) in &per_line {
        if let Some(p) = prev {
            let gap = l - p - 1;
            if gap == 1 {
                if let Some(lr) = index.line_range(p + 1) {
                    rows.push(plain_row(text, lr, p + 1 + line_base, gw, avail, width));
                }
            } else if gap > 1 {
                rows.push(fit(
                    Line::plain(format!("{} : ... {gap} more lines", renderer.gutter())),
                    width,
                ));
            }
        }
        prev = Some(*l);
        rows.extend(renderer.rows_for_line(index, *l, parts, avail));
    }
    (rows, renderer.approx.get())
}

/// Removes trailing blanks, keeping the colour runs inside the remaining text.
fn trim_end(mut l: Line) -> Line {
    let t = l.text.trim_end().len();
    l.text.truncate(t);
    l.marks.retain(|m| m.0 < t);
    for m in &mut l.marks {
        m.1 = m.1.min(t);
    }
    l
}

impl<'a> Report<'a> {
    /// The JSON document as a [`serde_json::Value`]; its key order is not the document order.
    ///
    /// Strings hold the exact text, invisible characters included: whoever prints the value
    /// should escape them, as [`Report::json_string`] does.
    pub fn json_value(&self, opts: &RenderOptions) -> Value {
        serde_json::to_value(self.document(opts)).unwrap_or(Value::Null)
    }

    /// The JSON document as pretty-printed text in the documented key order, ending in a newline.
    ///
    /// Every character that is escaped in the human output (control, bidirectional and other
    /// invisible characters, private use characters) is written as a `\uXXXX` escape, so the
    /// text is safe to print and the parsed strings are unchanged.
    pub fn json_string(&self, opts: &RenderOptions) -> String {
        let mut s = serde_json::to_string_pretty(&self.document(opts)).unwrap_or_default();
        s.push('\n');
        escape_json_invisibles(s)
    }
}

/// Writes the characters that [`needs_escape`] as `\uXXXX` escapes. They can only be inside JSON
/// strings, where the escape means the same character.
fn escape_json_invisibles(text: String) -> String {
    if !text.chars().any(|c| c != '\n' && needs_escape(c)) {
        return text;
    }
    let mut out = String::with_capacity(text.len() + 32);
    for c in text.chars() {
        if c != '\n' && needs_escape(c) {
            let mut units = [0u16; 2];
            for unit in c.encode_utf16(&mut units) {
                out.push_str(&format!("\\u{unit:04x}"));
            }
        } else {
            out.push(c);
        }
    }
    out
}

/// The JSON document.
#[derive(Serialize)]
struct Doc {
    version: u32,
    file: String,
    detail: DetailJson,
    counts: CountsJson,
    diagnostics: Vec<DiagJson>,
    hidden: Vec<HiddenJson>,
    unknown_ids: Vec<String>,
    disclosure: TopDisclosure,
}

/// The detail of the document.
#[derive(Serialize)]
struct DetailJson {
    level: u8,
    name: &'static str,
}

/// The counts of the document.
#[derive(Serialize)]
struct CountsJson {
    errors: usize,
    warnings: usize,
    other: usize,
    shown: usize,
    hidden_noise: usize,
    hidden_echo: usize,
    omitted: usize,
    filtered: usize,
    meta: usize,
}

/// A hidden diagnostic and why.
#[derive(Serialize)]
struct HiddenJson {
    id: String,
    reason: &'static str,
}

/// Hints for the whole document.
#[derive(Serialize)]
struct TopDisclosure {
    next: Vec<Hint>,
}

/// A command that shows more.
#[derive(Serialize, Clone)]
struct Hint {
    why: &'static str,
    detail: Option<u8>,
    detail_name: Option<&'static str>,
    adds: Vec<&'static str>,
    args: Vec<String>,
    command: String,
}

/// The level of a diagnostic and the commands that go deeper.
#[derive(Serialize)]
struct DiagDisclosure {
    level: u8,
    next: Vec<Hint>,
}

/// A location in the Marigold source.
#[derive(Serialize)]
struct LocJson {
    role: &'static str,
    label: Option<String>,
    precision: &'static str,
    approximate: bool,
    range: EmitRange,
}

/// A diagnostic; keys of deeper levels are absent below those levels.
#[derive(Serialize)]
struct DiagJson {
    id: String,
    level: String,
    code: Option<String>,
    title: String,
    rustc_message: String,
    location: Option<LocJson>,
    unmapped: Option<&'static str>,
    repeats: usize,
    disclosure: DiagDisclosure,
    #[serde(skip_serializing_if = "Option::is_none")]
    snippet: Option<Vec<SnippetLine>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    construct: Option<Option<ConstructJson>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    explanation: Option<Option<ExplanationJson>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    same_cause_as: Option<Option<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    echoes: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    echo_of: Option<Option<String>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    provenance: Option<ProvenanceJson>,
    #[serde(skip_serializing_if = "Option::is_none")]
    related: Option<Vec<LocJson>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    notes: Option<Vec<NoteJson>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    suggestions: Option<Vec<SuggestionJson>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    generated: Option<Option<GeneratedJson>>,
    #[serde(skip_serializing_if = "Option::is_none")]
    rendered: Option<Option<String>>,
}

/// A source line with its annotations.
#[derive(Serialize)]
struct SnippetLine {
    line: usize,
    text: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    text_start_column: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    text_end_column: Option<usize>,
    annotations: Vec<AnnJson>,
}

/// An annotation on a source line.
#[derive(Serialize)]
struct AnnJson {
    role: &'static str,
    start_column: usize,
    end_line: usize,
    end_column: usize,
    marks: &'static str,
    label: Option<String>,
}

/// The construct path of a diagnostic.
#[derive(Serialize)]
struct ConstructJson {
    sentence: String,
    path: Vec<StepJson>,
}

/// A step of the construct path.
#[derive(Serialize)]
struct StepJson {
    kind: SegmentKind,
    name: Option<String>,
    text: Option<String>,
    range: EmitRange,
}

/// The explanation rule that applied.
#[derive(Serialize)]
struct ExplanationJson {
    rule: &'static str,
    help: String,
}

/// How the location was found.
#[derive(Serialize)]
struct ProvenanceJson {
    precision: &'static str,
    reason: Option<&'static str>,
    segment: Option<SegmentJson>,
    via_macro: Option<String>,
}

/// The segment a span maps to.
#[derive(Serialize)]
struct SegmentJson {
    index: usize,
    kind: SegmentKind,
    name: Option<String>,
    expr_index: usize,
}

/// A note or help child.
#[derive(Serialize)]
struct NoteJson {
    level: String,
    message: String,
    depth: usize,
    location: Option<LocJson>,
}

/// A suggestion of rustc and whether it can be applied to the source.
#[derive(Serialize)]
struct SuggestionJson {
    message: String,
    applicable: bool,
    applicability: Option<String>,
    alternatives: usize,
    parts: Vec<PartJson>,
}

/// One part of a suggestion.
#[derive(Serialize)]
struct PartJson {
    range: Option<EmitRange>,
    old: Option<String>,
    replacement: String,
}

/// The generated Rust rustc pointed at.
#[derive(Serialize)]
struct GeneratedJson {
    file: String,
    line: usize,
    column: usize,
    text: Option<String>,
}

/// The JSON word of a precision.
fn precision_name(p: Precision) -> &'static str {
    match p {
        Precision::Exact => "exact",
        Precision::Segment => "segment",
        Precision::Expression => "expression",
        _ => "unmapped",
    }
}

/// The JSON word of an unmapped reason.
fn reason_name(p: Precision) -> Option<&'static str> {
    match p {
        Precision::Unmapped { reason } => Some(match reason {
            UnmappedReason::ForeignFile => "foreign_file",
            UnmappedReason::OutsideGeneratedRegion => "outside_generated_region",
            UnmappedReason::Glue => "glue",
            UnmappedReason::MultipleExpressions => "multiple_expressions",
            UnmappedReason::StaleGeneratedFile => "stale_generated_file",
            UnmappedReason::InvalidSpan => "invalid_span",
            UnmappedReason::StaleSourceMap => "stale_source_map",
        }),
        _ => None,
    }
}

impl<'a> Report<'a> {
    /// A mapped span as a location.
    fn loc_json(&self, span: &MappedSpan, role: Role) -> Option<LocJson> {
        let m = span.marigold?;
        Some(LocJson {
            role: role.name(),
            label: span.label.clone(),
            precision: precision_name(span.precision),
            approximate: !matches!(span.precision, Precision::Exact),
            range: EmitRange::new(m.range, &self.index),
        })
    }

    /// The commands that go deeper than `from`.
    fn hints_for(&self, e: &Entry<'_>, from: Detail, opts: &RenderOptions) -> Vec<Hint> {
        let mut out = Vec::new();
        let mut next = from.deeper();
        while let Some(d) = next {
            let args = hint_args(std::slice::from_ref(&e.id), Some(d), None, opts.show_noise);
            out.push(Hint {
                why: "expand",
                detail: Some(d.number()),
                detail_name: Some(d.name()),
                adds: d.adds().to_vec(),
                command: self.command(opts, &args),
                args,
            });
            next = d.deeper();
        }
        out
    }

    /// The whole JSON document.
    fn document(&self, opts: &RenderOptions) -> Doc {
        let sel = self.selection(opts);
        let mut diagnostics = Vec::new();
        for &i in sel.expanded.iter().chain(&sel.collapsed) {
            let level = if sel.expanded.contains(&i) {
                opts.detail
            } else {
                Detail::Summary
            };
            diagnostics.push(self.diag_json(&self.entries[i], level, opts));
        }
        let mut hidden = Vec::new();
        for &i in &sel.hidden_noise {
            hidden.push(HiddenJson {
                id: self.entries[i].id.clone(),
                reason: "generated_noise",
            });
        }
        for &i in &sel.hidden_echo {
            hidden.push(HiddenJson {
                id: self.entries[i].id.clone(),
                reason: "generated_echo",
            });
        }
        let counts = self.counts();
        let mut next = Vec::new();
        if !sel.hidden_noise.is_empty() || !sel.hidden_echo.is_empty() {
            let args = hint_args(&[], kept_detail(opts), kept_limit(opts), true);
            next.push(Hint {
                why: "show_hidden",
                detail: None,
                detail_name: None,
                adds: vec!["hidden"],
                command: self.command(opts, &args),
                args,
            });
        }
        if opts.only.is_empty()
            && sel.expanded.len() < sel.visible.len()
            && opts.detail != Detail::Summary
        {
            let args = hint_args(
                &[],
                kept_detail(opts),
                Some(opts.limit + 3),
                opts.show_noise,
            );
            next.push(Hint {
                why: "expand_more",
                detail: None,
                detail_name: None,
                adds: vec!["more_diagnostics"],
                command: self.command(opts, &args),
                args,
            });
        }
        if opts.only.is_empty() && sel.omitted > 0 {
            let total = sel.omitted + sel.collapsed.len() + sel.expanded.len();
            let args = hint_args(&[], Some(Detail::Summary), Some(total), opts.show_noise);
            next.push(Hint {
                why: "list_omitted",
                detail: Some(Detail::Summary.number()),
                detail_name: Some(Detail::Summary.name()),
                adds: vec!["omitted_diagnostics"],
                command: self.command(opts, &args),
                args,
            });
        }
        Doc {
            version: REPORT_SCHEMA_VERSION,
            file: self.ctx.display_name.to_string(),
            detail: DetailJson {
                level: opts.detail.number(),
                name: opts.detail.name(),
            },
            counts: CountsJson {
                errors: counts.errors,
                warnings: counts.warnings,
                other: counts.other,
                shown: sel.expanded.len() + sel.collapsed.len(),
                hidden_noise: sel
                    .hidden_noise
                    .iter()
                    .map(|&i| self.entries[i].repeats)
                    .sum(),
                hidden_echo: sel
                    .hidden_echo
                    .iter()
                    .map(|&i| self.entries[i].repeats)
                    .sum(),
                omitted: sel.omitted,
                filtered: sel.filtered.len(),
                meta: self.meta,
            },
            diagnostics,
            hidden,
            unknown_ids: sel.unknown.clone(),
            disclosure: TopDisclosure { next },
        }
    }

    /// A diagnostic at the given level.
    fn diag_json(&self, e: &Entry<'_>, level: Detail, opts: &RenderOptions) -> DiagJson {
        let location = e.anchor.and_then(|(s, r)| self.loc_json(s, r));
        let mut j = DiagJson {
            id: e.id.clone(),
            level: e.d.level.as_str().to_string(),
            code: e.d.code.clone(),
            title: self.title_full(e),
            rustc_message: e.d.message.clone(),
            unmapped: if location.is_none() {
                Some(
                    match e.d.primary.as_ref().and_then(|p| reason_name(p.precision)) {
                        Some(r) => r,
                        None => "no_span",
                    },
                )
            } else {
                None
            },
            location,
            repeats: e.repeats,
            disclosure: DiagDisclosure {
                level: level.number(),
                next: self.hints_for(e, level, opts),
            },
            snippet: None,
            construct: None,
            explanation: None,
            provenance: None,
            related: None,
            notes: None,
            suggestions: None,
            generated: None,
            same_cause_as: None,
            echoes: None,
            echo_of: None,
            rendered: None,
        };
        if level >= Detail::Snippet {
            j.snippet = Some(self.snippet_json(e));
            j.construct = Some(e.anchor.and_then(|(s, _)| s.segment.as_ref()).map(|seg| {
                let c = self.construct(seg);
                ConstructJson {
                    sentence: c.sentence,
                    path: c
                        .steps
                        .iter()
                        .rev()
                        .map(|s| StepJson {
                            kind: s.kind,
                            name: s.name.clone(),
                            text: s.text.clone(),
                            range: EmitRange::new(s.range, &self.index),
                        })
                        .collect(),
                }
            }));
            j.explanation = Some(e.rule.as_ref().map(|r| ExplanationJson {
                rule: r.id,
                help: r.help.clone(),
            }));
            j.same_cause_as = Some(e.same_cause.map(|i| self.entries[i].id.clone()));
            j.echoes = Some(e.echoes);
            j.echo_of = Some(e.echo_of.map(|i| self.entries[i].id.clone()));
        }
        if level >= Detail::Context {
            j.provenance = Some(match e.d.primary.as_ref() {
                Some(p) => ProvenanceJson {
                    precision: precision_name(p.precision),
                    reason: reason_name(p.precision),
                    segment: p.segment.as_ref().map(|s| SegmentJson {
                        index: s.index,
                        kind: s.kind,
                        name: s.name.clone(),
                        expr_index: s.expr_index,
                    }),
                    via_macro: p.via_macro.clone(),
                },
                None => ProvenanceJson {
                    precision: "unmapped",
                    reason: Some("no_span"),
                    segment: None,
                    via_macro: None,
                },
            });
            let mut related = Vec::new();
            for s in &e.d.secondary {
                if let Some(l) = self.loc_json(s, Role::Secondary) {
                    related.push(l);
                }
            }
            j.related = Some(related);
            let mut notes = Vec::new();
            let mut suggestions = Vec::new();
            for (c, depth) in flatten_children(e.d) {
                if !is_volatile_note(&c.message) && notes.len() < MAX_NOTES {
                    notes.push(NoteJson {
                        level: c.level.as_str().to_string(),
                        message: c.message.clone(),
                        depth,
                        location: anchor_of(c).and_then(|(s, r)| self.loc_json(s, r)),
                    });
                }
                let spans = c.suggestion_spans();
                if !spans.is_empty() {
                    let ok = edit_is_applicable(&spans);
                    suggestions.push(SuggestionJson {
                        message: c.message.clone(),
                        applicable: ok,
                        applicability: spans[0]
                            .suggestion
                            .as_ref()
                            .and_then(|g| g.applicability.clone()),
                        alternatives: spans[0].suggestion.as_ref().map_or(1, |g| g.alternatives),
                        parts: spans
                            .iter()
                            .map(|s| PartJson {
                                range: if ok {
                                    s.marigold.map(|m| EmitRange::new(m.range, &self.index))
                                } else {
                                    None
                                },
                                old: if ok {
                                    s.marigold
                                        .and_then(|m| {
                                            self.ctx.source.get(m.range.start..m.range.end)
                                        })
                                        .map(str::to_string)
                                } else {
                                    None
                                },
                                replacement: s
                                    .suggestion
                                    .as_ref()
                                    .map(|g| g.replacement.clone())
                                    .unwrap_or_default(),
                            })
                            .collect(),
                    });
                }
            }
            j.notes = Some(notes);
            j.suggestions = Some(suggestions);
            j.generated = Some(e.d.primary.as_ref().and_then(|p| p.raw.as_ref()).map(|r| {
                GeneratedJson {
                    file: r.file_name.clone(),
                    line: r.line_start,
                    column: r.column_start,
                    text: r
                        .byte_start
                        .checked_sub(self.ctx.prefix.len())
                        .and_then(|s| {
                            let e = r.byte_end.checked_sub(self.ctx.prefix.len())?;
                            self.ctx.generated.rust.get(s..e)
                        })
                        .map(|t| truncate_bytes(t, 200).0),
                }
            }));
        }
        if level >= Detail::Raw {
            j.rendered = Some(
                e.d.rendered
                    .as_ref()
                    .map(|r| truncate_bytes(r, MAX_RAW_BYTES).0),
            );
        }
        j
    }

    /// The annotated source lines.
    fn snippet_json(&self, e: &Entry<'_>) -> Vec<SnippetLine> {
        let mut by_line: BTreeMap<usize, Vec<AnnJson>> = BTreeMap::new();
        for (span, role) in self.annotations(e) {
            let Some(m) = span.marigold else {
                continue;
            };
            by_line.entry(m.start.line).or_default().push(AnnJson {
                role: role.name(),
                start_column: m.start.column,
                end_line: m.end.line,
                end_column: m.end.column,
                marks: if matches!(span.precision, Precision::Exact) {
                    "exact"
                } else {
                    "approximate"
                },
                label: span.label.clone(),
            });
        }
        by_line
            .into_iter()
            .map(|(line, annotations)| {
                let full = self
                    .index
                    .line_range(line)
                    .and_then(|r| self.ctx.source.get(r.start..r.end))
                    .unwrap_or("")
                    .trim_end_matches('\r');
                let (text, window) = json_line_text(full, &annotations);
                SnippetLine {
                    line,
                    text,
                    text_start_column: window.map(|w| w.0),
                    text_end_column: window.map(|w| w.1),
                    annotations,
                }
            })
            .collect()
    }
}

/// The text of a snippet line for the JSON document: the whole line, or for a very long line
/// the columns around its annotations, with the 1-based first column and one past the last.
fn json_line_text(full: &str, anns: &[AnnJson]) -> (String, Option<(usize, usize)>) {
    if full.len() <= MAX_JSON_LINE_COLS {
        return (full.to_string(), None);
    }
    let total = full.chars().count();
    if total <= MAX_JSON_LINE_COLS {
        return (full.to_string(), None);
    }
    let first = anns
        .iter()
        .map(|a| a.start_column.saturating_sub(1))
        .min()
        .unwrap_or(0);
    let from = first
        .saturating_sub(JSON_LINE_LEAD)
        .min(total.saturating_sub(MAX_JSON_LINE_COLS));
    let to = (from + MAX_JSON_LINE_COLS).min(total);
    let text: String = full.chars().skip(from).take(to - from).collect();
    (text, Some((from + 1, to + 1)))
}

/// Columns taken by `error[CODE]: `.
fn prefix_cols(word: &str, code: Option<&str>) -> usize {
    cols(word) + code.map_or(0, |c| cols(c) + 2) + 2
}

/// Columns of the title that are kept before anything else is cut.
fn title_min(title: &str) -> usize {
    cols(title).min(8)
}

/// Whether `name` occurs in the text as a whole identifier.
fn contains_ident(text: &str, name: &str) -> bool {
    let is_id = |c: char| c.is_alphanumeric() || c == '_';
    text.match_indices(name).any(|(i, m)| {
        !text[..i].chars().next_back().is_some_and(is_id)
            && !text[i + m.len()..].chars().next().is_some_and(is_id)
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::marigold_generate;
    use crate::remap::Remapper;
    use crate::rustc_json::RustcDiagnostic;
    use serde_json::json;

    fn reset() {
        for c in [
            &SNIPPETS,
            &EXCERPTS,
            &CELLS,
            &SCANNED,
            &WRAPPED,
            &ECHO_PROBES,
        ] {
            c.with(|c| c.set(0));
        }
    }

    fn read(c: &'static std::thread::LocalKey<std::cell::Cell<usize>>) -> usize {
        c.with(|c| c.get())
    }

    fn mapped_many(
        src: &str,
        program: &GeneratedProgram,
        n: usize,
        at: usize,
        len: usize,
    ) -> Vec<MappedDiagnostic> {
        let is_gen = |f: &str| f == "gen.rs";
        let remapper = Remapper::new(program, src, &is_gen);
        (0..n)
            .map(|i| {
                let d: RustcDiagnostic = serde_json::from_value(json!({
                    "message": format!("mismatched types {i}"), "code": {"code": "E0308"}, "level": "error",
                    "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + len, "is_primary": true, "label": "x"}],
                    "children": [], "rendered": null
                }))
                .unwrap();
                remapper.remap(&d)
            })
            .collect()
    }

    #[test]
    fn only_the_expanded_diagnostics_build_snippets_and_excerpts() {
        let src = "fn f(x: i32) -> i32 { x + 1 }\nrange(0, 2).map(f).return";
        let program = marigold_generate(src).unwrap();
        let at = program.rust.find("x + 1").unwrap();
        let mapped = mapped_many(src, &program, 3000, at, 1);
        let ctx = ReportContext::new(src, "p.marigold", &program, "");
        let report = Report::new(&ctx, &mapped);
        for (detail, limit, snippets, excerpts) in [
            (Detail::Summary, 3, 0, 0),
            (Detail::Snippet, 3, 3, 0),
            (Detail::Snippet, 0, 0, 0),
            (Detail::Context, 2, 2, 2),
            (Detail::Raw, 1, 1, 1),
        ] {
            reset();
            let o = RenderOptions::default()
                .with_detail(detail)
                .with_limit(limit);
            let h = report.render_human(&o);
            assert!(h.len() < 32 * 1024);
            assert_eq!(
                (read(&SNIPPETS), read(&EXCERPTS)),
                (snippets, excerpts),
                "{detail:?} limit {limit}"
            );
            reset();
            let _ = report.json_string(&o);
            assert_eq!(read(&SNIPPETS), 0, "the JSON builds no human snippets");
        }
    }

    #[test]
    fn a_huge_single_line_is_scanned_a_bounded_number_of_times_and_only_a_window_is_materialised() {
        let long = "let a = 1; ".repeat(20_000);
        let src = format!("fn f(x: i32) -> i32 {{ {long}x + 1 }}\nrange(0, 2).map(f).return");
        let program = marigold_generate(&src).unwrap();
        let at = program.rust.find("x + 1 }").unwrap();
        let mapped = mapped_many(&src, &program, 5, at, 1);
        let ctx = ReportContext::new(&src, "p.marigold", &program, "");
        let report = Report::new(&ctx, &mapped);
        for width in [60usize, 80, 400] {
            reset();
            let o = RenderOptions::default()
                .with_detail(Detail::Context)
                .with_limit(3)
                .with_width(width);
            let h = report.render_human(&o);
            let line_len = src.find('\n').unwrap();
            assert!(
                read(&SCANNED) > 0 && read(&CELLS) > 0,
                "the counters must be live"
            );
            assert!(
                read(&SCANNED) <= 3 * 2 * 5 * line_len,
                "{width}: scanned {} for a line of {line_len}",
                read(&SCANNED)
            );
            assert!(
                read(&CELLS) <= 3 * 2 * (width + 8),
                "{width}: {} cells materialised",
                read(&CELLS)
            );
            assert!(h.lines().all(|l| cols(l) <= width
                || l.trim_start().starts_with("= more:")
                || l.starts_with("more: ")));
        }
    }

    #[test]
    fn display_columns_follow_the_documented_table() {
        assert_eq!(
            (
                char_cols('a'),
                char_cols('é'),
                char_cols('日'),
                char_cols('\u{301}'),
                char_cols('😀'),
                char_cols('\u{200d}')
            ),
            (1, 1, 2, 0, 2, 0)
        );
        assert_eq!(cols("日本語"), 6);
        assert_eq!(sanitize("a\tb\u{1b}c\u{202e}"), "a    b\\u{1b}c\\u{202e}");
        assert_eq!(truncate_cols("日本語日本語", 7), "日本...");
        assert_eq!(truncate_cols("abc", 3), "abc");
        assert_eq!(wrap("aaa bbb ccc", 7), ["aaa bbb", "ccc"]);
        assert_eq!(wrap("abcdefgh", 3), ["abc", "def", "gh"]);
        assert_eq!(wrap("a\nb", 10), ["a", "b"]);
    }

    #[test]
    fn work_does_not_depend_on_the_number_of_diagnostics_beyond_sorting_them() {
        let src = "fn f(x: i32) -> i32 { x + 1 }\nrange(0, 2).map(f).return";
        let program = marigold_generate(src).unwrap();
        let at = program.rust.find("x + 1").unwrap();
        for n in [10usize, 10_000] {
            let mapped = mapped_many(src, &program, n, at, 1);
            let ctx = ReportContext::new(src, "p.marigold", &program, "");
            reset();
            let report = Report::new(&ctx, &mapped);
            let _ = report.render_human(&RenderOptions::default());
            assert_eq!(read(&SNIPPETS), 3);
            assert!(
                read(&SCANNED) <= 3 * 4 * src.len(),
                "{n}: {}",
                read(&SCANNED)
            );
        }
    }
    fn remap_values(
        src: &str,
        program: &GeneratedProgram,
        values: Vec<serde_json::Value>,
    ) -> Vec<MappedDiagnostic> {
        let is_gen = |f: &str| f == "gen.rs";
        let remapper = Remapper::new(program, src, &is_gen);
        values
            .into_iter()
            .map(|v| {
                let d: RustcDiagnostic = serde_json::from_value(v).unwrap();
                remapper.remap(&d)
            })
            .collect()
    }

    fn span(at: usize, len: usize, primary: bool, label: &str) -> serde_json::Value {
        json!({"file_name": "gen.rs", "byte_start": at, "byte_end": at + len,
               "is_primary": primary, "label": label})
    }

    const FN_SRC: &str = "fn f(x: i32) -> i32 { x + 1 }\nrange(0, 2).map(f).return";

    #[test]
    fn nested_children_keep_their_depth_in_both_outputs() {
        let program = marigold_generate(FN_SRC).unwrap();
        let at = program.rust.find("x + 1").unwrap();
        let mapped = remap_values(
            FN_SRC,
            &program,
            vec![json!({
                "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
                "spans": [span(at, 1, true, "here")],
                "children": [{
                    "message": "outer note", "level": "note", "spans": [],
                    "children": [{"message": "inner help", "level": "help", "spans": [], "children": []}]
                }],
                "rendered": null
            })],
        );
        let ctx = ReportContext::new(FN_SRC, "p.marigold", &program, "");
        let report = Report::new(&ctx, &mapped);
        let opts = RenderOptions::default().with_detail(Detail::Context);
        let human = report.render_human(&opts);
        assert!(human.contains("  = note: outer note\n"), "{human}");
        assert!(human.contains("  =   help: inner help\n"), "{human}");
        let json = report.json_value(&opts);
        let depths: Vec<_> = json["diagnostics"][0]["notes"]
            .as_array()
            .unwrap()
            .iter()
            .map(|n| (n["message"].as_str().unwrap(), n["depth"].as_u64().unwrap()))
            .collect();
        assert_eq!(depths, [("outer note", 0), ("inner help", 1)]);
    }

    #[test]
    fn a_note_with_a_location_and_no_edit_says_where_it_points() {
        let program = marigold_generate(FN_SRC).unwrap();
        let at = program.rust.find("x + 1").unwrap();
        let mapped = remap_values(
            FN_SRC,
            &program,
            vec![json!({
                "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
                "spans": [span(at, 1, true, "here")],
                "children": [{
                    "message": "see this", "level": "note", "children": [],
                    "spans": [span(at + 4, 1, true, "")]
                }],
                "rendered": null
            })],
        );
        let ctx = ReportContext::new(FN_SRC, "p.marigold", &program, "");
        let report = Report::new(&ctx, &mapped);
        let human = report.render_human(&RenderOptions::default().with_detail(Detail::Context));
        assert!(
            human.contains("= note: see this (at p.marigold:1:27)\n"),
            "{human}"
        );
        assert!(!human.contains("edit:"), "{human}");
    }

    const LONG_FN: &str = "fn f(x: i32) -> i32 {\n    let a = 1;\n    let b = 2;\n    let c = 3;\n    x + a + b + c\n}\nrange(0, 2).map(f).return";

    fn two_line_snippet(first: &str, second: &str) -> String {
        let program = marigold_generate(LONG_FN).unwrap();
        let a = program.rust.find(first).unwrap();
        let b = program.rust.find(second).unwrap();
        let mapped = remap_values(
            LONG_FN,
            &program,
            vec![json!({
                "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
                "spans": [span(b, 1, true, "later"), span(a, 1, false, "earlier")],
                "children": [], "rendered": null
            })],
        );
        let ctx = ReportContext::new(LONG_FN, "p.marigold", &program, "");
        Report::new(&ctx, &mapped).render_human(&RenderOptions::default())
    }

    #[test]
    fn unannotated_lines_between_annotated_ones_are_shown_or_summarised() {
        let far = two_line_snippet("x: i32", "x + a");
        assert!(far.contains("1 | fn f(x: i32)"), "{far}");
        assert!(far.contains("  : ... 3 more lines\n"), "{far}");
        assert!(far.contains("5 |     x + a + b + c"), "{far}");
        assert!(!far.contains("let b = 2"), "{far}");
        let near = two_line_snippet("let b", "let c");
        assert!(!near.contains("more lines"), "{near}");
        let two = two_line_snippet("x: i32", "let c");
        assert!(two.contains("  : ... 2 more lines\n"), "{two}");
        assert!(!two.contains("let b = 2"), "{two}");
        let apart = two_line_snippet("let a", "let c");
        assert!(apart.contains("3 |     let b = 2;"), "{apart}");
        assert!(!apart.contains("more lines"), "{apart}");
    }

    #[test]
    fn labels_that_do_not_fit_inline_are_stacked_from_the_rightmost_to_the_leftmost() {
        let program = marigold_generate(FN_SRC).unwrap();
        let at = |needle: &str| program.rust.find(needle).unwrap();
        let mapped = remap_values(
            FN_SRC,
            &program,
            vec![json!({
                "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
                "spans": [
                    span(at("x + 1"), 5, true, "sum"),
                    span(at("x: i32"), 6, false, "param"),
                    span(at("-> i32") + 3, 3, false, "ret")
                ],
                "children": [], "rendered": null
            })],
        );
        let ctx = ReportContext::new(FN_SRC, "p.marigold", &program, "");
        let human = Report::new(&ctx, &mapped).render_human(&RenderOptions::default());
        let expected = "1 | fn f(x: i32) -> i32 { x + 1 }\n  |      ------     ---   ^^^^^ sum\n  |      |          |\n  |      |          ret\n  |      param\n";
        assert!(human.contains(expected), "{human}");
    }
    fn glue_and_mapped(src: &str, program: &GeneratedProgram, n: usize) -> Vec<MappedDiagnostic> {
        let at = program.rust.find("x + 1").unwrap();
        let is_gen = |f: &str| f == "gen.rs";
        let remapper = Remapper::new(program, src, &is_gen);
        let mut out = Vec::new();
        for i in 0..n {
            for (pos, len) in [(at, 1), (0, 1)] {
                let d: RustcDiagnostic = serde_json::from_value(json!({
                    "message": format!("mismatched types {i}"), "code": {"code": "E0308"}, "level": "error",
                    "spans": [{"file_name": "gen.rs", "byte_start": pos, "byte_end": pos + len, "is_primary": true, "label": "x"}],
                    "children": [], "rendered": null
                }))
                .unwrap();
                out.push(remapper.remap(&d));
            }
        }
        out
    }

    #[test]
    fn matching_echoes_to_their_originals_does_a_bounded_amount_of_work_per_diagnostic() {
        let src = "fn f(x: i32) -> i32 { x + 1 }\nrange(0, 2).map(f).return";
        let program = marigold_generate(src).unwrap();
        let mut probes = Vec::new();
        for n in [200usize, 4000] {
            let mapped = glue_and_mapped(src, &program, n);
            let ctx = ReportContext::new(src, "p.marigold", &program, "");
            reset();
            let report = Report::new(&ctx, &mapped);
            assert_eq!(
                report.counts().hidden_echo,
                n,
                "every glue error echoes a mapped one"
            );
            probes.push((n, read(&ECHO_PROBES)));
        }
        assert!(probes[0].1 > 0, "the counter must be live: {probes:?}");
        assert!(
            probes[1].1 <= 8 * probes[1].0,
            "echo matching must be linear, probes: {probes:?}"
        );
    }

    #[test]
    fn wrapping_a_long_unbroken_word_is_linear() {
        let mut work = Vec::new();
        for n in [10_000usize, 40_000] {
            reset();
            let lines = wrap(&"a".repeat(n), 20);
            assert_eq!(lines.len(), n / 20);
            work.push((n, read(&WRAPPED)));
        }
        assert!(work[0].1 > 0, "the counter must be live: {work:?}");
        assert!(work[1].1 <= 3 * work[1].0, "{work:?}");
    }

    #[test]
    fn titles_and_labels_are_capped_before_they_are_wrapped() {
        let src = "fn f(x: i32) -> i32 { x + 1 }\nrange(0, 2).map(f).return";
        let program = marigold_generate(src).unwrap();
        let at = program.rust.find("x + 1").unwrap();
        let is_gen = |f: &str| f == "gen.rs";
        let remapper = Remapper::new(&program, src, &is_gen);
        let huge = "z".repeat(1 << 20);
        let d: RustcDiagnostic = serde_json::from_value(json!({
            "message": huge, "code": {"code": "E0308"}, "level": "error",
            "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 1, "is_primary": true, "label": huge}],
            "children": [{"message": huge, "level": "note", "spans": [], "children": []}], "rendered": null
        }))
        .unwrap();
        let mapped = vec![remapper.remap(&d)];
        let ctx = ReportContext::new(src, "p.marigold", &program, "");
        let report = Report::new(&ctx, &mapped);
        for detail in Detail::ALL.iter().copied() {
            reset();
            let human = report.render_human(&RenderOptions::default().with_detail(detail));
            assert!(human.len() < 32 * 1024, "{detail:?}: {}", human.len());
            let bound = [64, 1700, 6200, 6200][detail as usize];
            assert!(
                read(&WRAPPED) <= bound,
                "{detail:?}: {} characters wrapped, at most {bound} expected",
                read(&WRAPPED)
            );
            if detail >= Detail::Snippet {
                assert!(read(&WRAPPED) > 0, "the counter must be live");
                assert!(human.contains("..."), "a cut title says so: {detail:?}");
            }
        }
    }

    #[test]
    fn the_construct_chain_stops_after_eight_steps_and_names_the_innermost_ones() {
        let mut src = "range(0, 3)".to_string();
        for i in 0..12 {
            src = format!("select_all({src}, range({i}, {}))", i + 9);
        }
        src.push_str(".return");
        let program = marigold_generate(&src).unwrap();
        let segs = program.map.segments();
        let depth = |i: usize| {
            let mut d = 0;
            let mut at = Some(i);
            while let Some(a) = at {
                d += 1;
                at = program.map.parent(a);
            }
            d
        };
        let deepest = (0..segs.len()).max_by_key(|&i| depth(i)).unwrap();
        assert!(
            depth(deepest) > 10,
            "the program must be deeper than the cap"
        );
        let ctx = ReportContext::new(&src, "p.marigold", &program, "");
        let report = Report::new(&ctx, &[]);
        let seg = |i: usize| SegmentRef {
            index: i,
            kind: segs[i].kind,
            expr_index: 0,
            name: None,
        };
        assert_eq!(report.construct(&seg(deepest)).steps.len(), 8);
        let shallow = (0..segs.len()).find(|&i| depth(i) == 8).unwrap();
        assert_eq!(report.construct(&seg(shallow)).steps.len(), 8);
        let shorter = (0..segs.len()).find(|&i| depth(i) == 7).unwrap();
        assert_eq!(report.construct(&seg(shorter)).steps.len(), 7);
    }

    #[test]
    fn snapping_moves_back_to_the_character_and_never_past_the_end() {
        let text = "a日😀b";
        assert_eq!(snap(text, 0), 0);
        assert_eq!(snap(text, 1), 1);
        assert_eq!(snap(text, 2), 1);
        assert_eq!(snap(text, 3), 1);
        assert_eq!(snap(text, 4), 4);
        assert_eq!(snap(text, 5), 4);
        assert_eq!(snap(text, 7), 4);
        assert_eq!(snap(text, 8), 8);
        assert_eq!(snap(text, 9), 9);
        assert_eq!(snap(text, 10), 9);
        assert_eq!(snap(text, usize::MAX), 9);
        assert_eq!(snap("", 5), 0);
    }

    #[test]
    fn wrapping_never_splits_an_escape_and_breaks_long_words_at_the_width() {
        assert_eq!(
            wrap("aaaaaaa\\u{202e}b", 10),
            vec!["aaaaaaa".to_string(), "\\u{202e}b".to_string()]
        );
        assert_eq!(
            wrap("ab\\u{1b}cd", 9),
            vec!["ab\\u{1b}c".to_string(), "d".to_string()]
        );
        assert_eq!(wrap("abcdefghij", 4), vec!["abcd", "efgh", "ij"]);
        assert_eq!(
            wrap("aaaaaa\\u{1b}", 8),
            vec!["aaaaaa".to_string(), "\\u{1b}".to_string()]
        );
        assert_eq!(wrap("a \\u{zz} b", 20), vec!["a \\u{zz} b"]);
    }

    fn pa(c0: usize, c1: usize, primary: bool) -> PortionAnn {
        PortionAnn {
            c0,
            c1,
            start: c0,
            primary,
            approx: false,
            label: None,
        }
    }

    fn ann(start: usize, end: usize, primary: bool, label: Option<&str>) -> Ann {
        Ann {
            start,
            end,
            primary,
            approx: false,
            label: label.map(str::to_string),
        }
    }

    fn rows_of(text: &str, anns: &[Ann], width: usize) -> Vec<String> {
        let index = LineIndex::new(text);
        let (rows, _) = snippet_rows(text, &index, 0, anns, width, 1, Style::Error);
        rows.into_iter().map(|l| l.text).collect()
    }

    #[test]
    fn the_focus_of_a_long_line_seeds_on_the_primary_and_adds_the_nearest_that_fit() {
        assert_eq!(focus(&[pa(100, 101, false), pa(3, 4, false)], 36), (3, 4));
        assert_eq!(
            focus(
                &[pa(100, 101, true), pa(125, 126, true), pa(90, 91, false)],
                36
            ),
            (100, 126)
        );
        assert_eq!(
            focus(
                &[pa(100, 101, true), pa(92, 93, false), pa(114, 115, false)],
                21
            ),
            (92, 101)
        );
        assert_eq!(
            focus(&[pa(100, 101, true), pa(110, 111, false)], 21),
            (100, 111)
        );
        assert_eq!(
            focus(&[pa(100, 101, true), pa(115, 116, false)], 21),
            (100, 101)
        );
        assert_eq!(focus(&[], 36), (0, 0));
    }

    #[test]
    fn a_window_keeps_the_marked_columns_and_centres_them_in_the_room() {
        assert_eq!(choose_window(100, 200, 10, 20), (0, 100));
        assert_eq!(choose_window(100, 40, 50, 60), (38, 72));
        assert_eq!(choose_window(100, 40, 50, 90), (50, 84));
        assert_eq!(choose_window(100, 40, 50, 84), (50, 84));
        assert_eq!(choose_window(100, 40, 50, 83), (50, 84));
    }

    #[test]
    fn an_annotation_is_hidden_exactly_when_it_ends_before_or_starts_after_the_shown_columns() {
        let both = Window {
            start: 10,
            end: 50,
            cut_left: true,
            cut_right: true,
        };
        assert!(both.hides(&pa(8, 10, false)));
        assert!(!both.hides(&pa(8, 11, false)));
        assert!(both.hides(&pa(50, 51, false)));
        assert!(!both.hides(&pa(49, 51, false)));
        let none = Window {
            start: 10,
            end: 50,
            cut_left: false,
            cut_right: false,
        };
        assert!(!none.hides(&pa(8, 10, false)));
        assert!(!none.hides(&pa(50, 51, false)));
    }

    #[test]
    fn a_zero_width_annotation_is_one_column_wide_and_multi_line_pieces_are_trimmed() {
        let text = "abc def\nxyz";
        let index = LineIndex::new(text);
        let anns = [ann(4, 4, true, None)];
        let rows = LineRows {
            text,
            line_base: 0,
            anns: &anns,
            width: 80,
            gw: 1,
            primary_style: Style::Error,
            approx: std::cell::Cell::new(false),
        };
        let lr = index.line_range(1).unwrap();
        let p = rows.portions(&index, 1, lr, &[(0, 4, 4)]);
        assert_eq!((p[0].c0, p[0].c1), (4, 5));
        let text = "ab   \n   cd";
        let index = LineIndex::new(text);
        let pieces = portions_per_line(text, &index, &[ann(0, 11, true, None)]);
        assert_eq!(pieces[&1], vec![(0, 0, 2)]);
        assert_eq!(pieces[&2], vec![(0, 9, 11)]);
    }

    #[test]
    fn marks_are_drawn_secondary_first_so_the_primary_stays_visible() {
        let text = "let a = foo(bar);";
        let rows = rows_of(
            text,
            &[
                ann(9, 17, false, Some("outer")),
                ann(13, 16, true, Some("inner")),
            ],
            60,
        );
        assert_eq!(
            rows,
            vec![
                "1 | let a = foo(bar);",
                "  |          ----^^^- outer",
                "  |              |",
                "  |              inner",
            ]
        );
    }

    #[test]
    fn a_label_stays_inline_exactly_when_it_fits_the_width() {
        let text = "abcdefghijklmnopqrstuvwxyzabcdefghijklmn";
        let a = [ann(0, 3, true, Some("0123456789012345678901"))];
        assert_eq!(
            rows_of(text, &a, 30),
            vec![
                "1 | abcdefghijklmnopqrst...",
                "  | ^^^ 0123456789012345678901",
            ]
        );
        assert_eq!(
            rows_of(text, &a, 29),
            vec![
                "1 | abcdefghijklmnopqrs...",
                "  | ^^^",
                "  | 0123456789012345678901",
            ]
        );
    }

    #[test]
    fn a_stacked_label_starts_at_most_twenty_columns_before_the_right_edge() {
        let text = "0123456789".repeat(10);
        let rows = rows_of(
            &text,
            &[
                ann(10, 12, false, Some("first")),
                ann(45, 47, true, Some("this is a rather long label for it")),
            ],
            60,
        );
        assert_eq!(
            rows,
            vec![
                "1 | ...45678901234567890123456789012345678901234567890123...",
                "  |          --                                 ^^",
                "  |          |                                  |",
                "  |          |                          this is a rather",
                "  |          |                          long label for it",
                "  |          first",
            ]
        );
    }

    #[test]
    fn every_class_of_invisible_character_is_escaped_and_the_joiners_are_not() {
        for code in [
            0x00u32, 0x1B, 0x7F, 0x80, 0x85, 0x9F, 0xAD, 0x600, 0x605, 0x61C, 0x6DD, 0x70F, 0x890,
            0x891, 0x8E2, 0x180E, 0x200B, 0x200E, 0x200F, 0x2028, 0x2029, 0x202A, 0x202E, 0x2060,
            0x2064, 0x2065, 0x2066, 0x2069, 0x206A, 0x206F, 0xE000, 0xF8FF, 0xFEFF, 0xFFF9, 0xFFFA,
            0xFFFB, 0x110BD, 0x110CD, 0x13430, 0x1343F, 0x1BCA0, 0x1BCA3, 0x1D173, 0x1D17A,
            0xE0001, 0xE0020, 0xE007F, 0xF0000, 0xFFFFD, 0x100000, 0x10FFFD,
        ] {
            let c = char::from_u32(code).unwrap();
            assert!(needs_escape(c), "U+{code:X}");
        }
        for code in [
            0x20u32, 0x41, 0xA0, 0xE9, 0x200C, 0x200D, 0x2010, 0x2027, 0x202F, 0x205F, 0x3000,
            0xFE0F, 0xFFFC, 0xE0100, 0xE01EF, 0x1F600,
        ] {
            let c = char::from_u32(code).unwrap();
            assert!(!needs_escape(c), "U+{code:X}");
        }
    }

    #[test]
    fn combining_marks_of_every_script_take_no_column() {
        for code in [
            0x300u32, 0x483, 0x489, 0x591, 0x5BD, 0x610, 0x64B, 0x65F, 0x670, 0x900, 0x93C, 0xE31,
            0xE47, 0x1AB0, 0x1DC0, 0x20D0, 0x3099, 0xFE20, 0x1D167, 0xE0100,
        ] {
            let c = char::from_u32(code).unwrap();
            assert_eq!(char_cols(c), 0, "U+{code:X}");
        }
        for code in [0x5BE, 0x5D0, 0x627, 0x905, 0xE01, 0x3042, 0x1F600] {
            let c = char::from_u32(code).unwrap();
            assert!(char_cols(c) >= 1, "U+{code:X}");
        }
    }

    #[test]
    fn a_stage_function_is_read_from_a_call_that_is_not_part_of_a_longer_name() {
        let src = "fn f(x: i32) -> i32 { x + 1 }\nrange(0, 2).map(f).return";
        let program = marigold_generate(src).unwrap();
        let at = program.rust.find("x + 1").unwrap();
        let mapped = mapped_many(src, &program, 1, at, 1);
        let ctx = ReportContext::new(src, "p.marigold", &program, "");
        let report = Report::new(&ctx, &mapped);
        let span = mapped[0].primary.as_ref().unwrap();
        let name = |text: &str, kind| report.stage_function(span, text, kind);
        assert_eq!(
            name("xmap(h).map(g)", SegmentKind::StreamMap).as_deref(),
            Some("g")
        );
        assert_eq!(
            name("range(0, 3).filter_map(g).map(f)", SegmentKind::StreamMap).as_deref(),
            Some("f")
        );
        assert_eq!(
            name(".filter_map( g )", SegmentKind::StreamFilterMap).as_deref(),
            Some("g")
        );
        assert_eq!(name("  f ", SegmentKind::StreamMap).as_deref(), Some("f"));
        assert_eq!(name(".map(f, g)", SegmentKind::StreamMap), None);
    }

    #[test]
    fn an_escape_is_one_unit_of_up_to_eight_hex_digits_and_is_never_split() {
        assert_eq!(unit_of("\\u{e0041}x"), (9, 9));
        assert_eq!(unit_of("\\u{10ffff}x"), (10, 10));
        assert_eq!(unit_of("\\u{12345678}x"), (12, 12));
        assert_eq!(unit_of("\\u{123456789}x"), (1, 1));
        assert_eq!(unit_of("\\u{}x"), (1, 1));
        assert_eq!(unit_of("\\u{1g}x"), (1, 1));
        assert_eq!(unit_of("日x"), (3, 2));
        assert_eq!(
            wrap("aaaa\\u{e0041}", 10),
            vec!["aaaa".to_string(), "\\u{e0041}".to_string()]
        );
        assert_eq!(
            wrap("ab\\u{10ffff}cd", 9),
            vec![
                "ab".to_string(),
                "\\u{10ffff}".to_string(),
                "cd".to_string()
            ]
        );
        assert_eq!(wrap("\\u{12345678}", 5), vec!["\\u{12345678}".to_string()]);
        for width in 1..=14 {
            let text = "x\\u{e0041}y\\u{1b}z\\u{10ffff}w".repeat(3);
            let lines = wrap(&text, width);
            assert_eq!(lines.concat(), text, "{width}");
            for line in &lines {
                let opens = line.matches("\\u{").count();
                let closes = line.matches('}').count();
                assert_eq!(opens, closes, "{width}: {line:?} in {lines:?}");
            }
        }
    }

    #[test]
    fn titles_are_cut_at_words_unless_that_would_keep_less_than_half_of_the_room() {
        assert_eq!(
            truncate_words("abcdefghi klmnopqrstuvwxyz", 19),
            "abcdefghi klmnop..."
        );
        assert_eq!(
            truncate_words("abcdefghij klmnopqrstuvwxyz", 20),
            "abcdefghij..."
        );
        assert_eq!(truncate_words("abc", 3), "abc");
    }

    #[test]
    fn a_title_keeps_its_last_words_after_dots_from_sixteen_columns_of_room() {
        assert_eq!(
            truncate_title("aaaa bbbb cccc dddd eeee fff", 16),
            "aaaa ... fff"
        );
        assert_eq!(
            truncate_title("aaaa bbbb cccc dddd eeee fff", 15),
            "aaaa bbbb cc..."
        );
        let long = "head words go here and more words then tailwordsixteen6";
        assert_eq!(
            truncate_title(long, 48),
            "head words go here and more ... tailwordsixteen6"
        );
        assert_eq!(
            truncate_title(long, 54),
            "head words go here and more words ... tailwordsixteen6"
        );
        assert_eq!(truncate_title(long, 60), long);
    }

    #[test]
    fn a_note_whose_label_is_wider_than_the_line_still_wraps_its_text_at_ten_columns() {
        let src = "fn f(x: i32) -> i32 { x + 1 }\nrange(0, 2).map(f).return";
        let program = marigold_generate(src).unwrap();
        let ctx = ReportContext::new(src, "p.marigold", &program, "");
        let report = Report::new(&ctx, &[]);
        let label = "x".repeat(45);
        let lines = report.note_lines("", Style::Note, &label, "abcdefghij klm", 55);
        assert_eq!(lines.len(), 2);
        assert!(lines.iter().all(|l| cols(&l.text) <= 55));
        assert_eq!(lines[1].text.trim(), "klm");
    }

    #[test]
    fn a_hint_joins_several_ids_with_commas_and_keeps_its_flags_in_order() {
        let only = ["d1".to_string(), "d2".to_string()];
        assert_eq!(
            hint_args(&only, Some(Detail::Raw), Some(7), true),
            [
                "--only",
                "d1,d2",
                "--detail",
                "raw",
                "--limit",
                "7",
                "--show-noise"
            ]
        );
        assert!(hint_args(&[], None, None, false).is_empty());
    }

    #[test]
    fn a_hanging_line_wraps_at_the_width_less_the_indent_and_never_exceeds_the_width() {
        let lines = hanging("aaaa bbbbbb cc", 13);
        let texts: Vec<String> = lines.iter().map(|l| l.text.clone()).collect();
        assert_eq!(texts, ["aaaa bbbbbb", "  cc"]);
        assert_eq!(hanging("aaaa bbbbb", 10)[0].text, "aaaa bbbbb");
        for width in [3usize, 5, 8, 11] {
            for l in hanging(&"x".repeat(40), width) {
                assert!(cols(&l.text) <= width, "{width}: {:?}", l.text);
            }
        }
    }
}
