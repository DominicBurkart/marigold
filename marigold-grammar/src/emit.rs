//! The JSON document printed by `marigold emit --format json`: a Marigold program, the
//! Rust code generated from it and the [`SourceMap`] between them, with line and column
//! positions.
//!
//! [`EmitDocument`] only holds data and implements [`serde::Serialize`]; the command line
//! tool prints it with `serde_json::to_string_pretty`. Other tools (a source viewer, an
//! editor plugin, an agent) read that JSON, so its layout is versioned and documented
//! here.
//!
//! # Schema, version 1
//!
//! ```text
//! Document := { "version": 1,                        // integer, EMIT_SCHEMA_VERSION
//!               "features": [ string ],              // grammar features in effect, sorted, e.g. ["io"]
//!               "source":  string,                   // the Marigold program, verbatim
//!               "rust":    string,                   // the generated code, == marigold_parse(source)
//!               "segments": [ Segment ] }            // generated order, outer segments first
//! Segment  := { "kind": string,                      // snake_case of SegmentKind, see "Kinds" below
//!               "name": string | null,               // declared name (also of a struct field / enum variant); null otherwise
//!               "ident": string | null,              // Rust identifier the generated code defines; null for nested segments
//!               "expr_index": integer,               // position of the top-level expression in the source
//!               "parent": integer | null,            // index into "segments"; always less than this index
//!               "source": Range,                     // where the expression is, in "source"
//!               "generated": Range }                 // where its code is, in "rust"
//! Range    := { "start": integer, "end": integer,    // 0-based UTF-8 byte offsets, half-open, start < end
//!               "start_line": integer, "start_column": integer,   // 1-based; columns count Unicode scalar values
//!               "end_line": integer,   "end_column": integer }    // position of the (exclusive) end offset
//! ```
//!
//! Top-level `source` and `rust` are the two texts; `segments[i].source` and
//! `segments[i].generated` are ranges into them. The round trip is normative:
//! `document.source[seg.source.start..seg.source.end]` and
//! `document.rust[seg.generated.start..seg.generated.end]`, as byte slices of the
//! UTF-8 strings, are the expression and the code it produced.
//!
//! * **`features` says which code `rust` is.** The generated Rust depends on the cargo
//!   features of `marigold-grammar` that were compiled in: `io` adds the I/O code,
//!   `tokio` and `async-std` switch stream functions to their async forms. `features` lists
//!   the ones in effect for the program that produced the document (`"async-std"`, `"io"`,
//!   `"tokio"`, sorted), so a tool that pairs the document with a compilation can notice
//!   that it was produced for another feature set. The `marigold` command line tool is
//!   built with `["io"]`, which is what the `m!` macro sees. `marigold build` and `marigold run`
//!   compile this document's `rust` from a file, whatever features the tool was built with.
//! * **Offsets are bytes, columns are scalar values.** A column counts Unicode scalar
//!   values like `rustc` does, so a multibyte character takes one column but several
//!   offsets. The `\r` of a `\r\n` line ending takes a column; a line ends at `\n`.
//!   Consumers that need UTF-16 or byte columns can convert from the embedded texts
//!   with [`crate::line_index::LineIndex`].
//! * **The offsets are valid for the embedded texts.** `source` is the exact input
//!   (not trimmed, line endings and a byte order mark preserved), and `rust` is the
//!   code exactly as [`crate::marigold_generate`] returned it. Inside `m!()` neither
//!   exists; see [`crate::source_map`].
//! * **`segments` is in generated order**, the order of [`SourceMap::segments`]: ascending
//!   `generated.start`, an enclosing segment before the segments inside it. That is not
//!   source order. `parent` is the index of the innermost earlier segment whose
//!   `generated` range contains this one (`null` for top-level segments), so it is
//!   always smaller than the segment's own index. It is [`SourceMap::parent`].
//!   The top-level segments are the statement-level ones (one per top-level expression,
//!   two for a stream variable); the others are the parts of a statement, see
//!   [`crate::source_map`]. A nested segment has the `expr_index` of its statement, and its
//!   `source` lies inside its parent's `source`.
//! * **`ident`** is the Rust identifier the code of a top-level segment defines:
//!   `returning_stream_0`, `non_returning_stream_0` or `stream_variable_runners_0` (counted
//!   within that kind in generated order, like the emitted `let`), or the declared name of a
//!   struct, enum, function or stream variable. It is `null` for nested segments. Use it to
//!   connect a tool that reads names out of the generated Rust (rustc diagnostics, backtraces,
//!   symbol names) to the Marigold source. The `_{k}` names are positional: adding or removing
//!   a statement before one renumbers every later one of its kind, so an `ident` names a place
//!   in one emitted document and not a construct across edits. Telemetry names node ids
//!   ([`crate::node_ids`]), which [`crate::node_join`] joins to these segments.
//! * A stream variable has two segments with the same `expr_index` and `source`: its
//!   declaration and its runner.
//! * The Rust code of a segment can span several lines, and can start in the middle of a
//!   line (the code after the preamble is indented).
//!
//! # Kinds
//!
//! `kind` is the snake_case name of a [`SegmentKind`]: `"struct"`, `"enum"`, `"function"`,
//! `"stream_variable"` (the declaration of `x = ...`), `"stream_variable_runner"` (the task
//! that drives it; same `source` as its declaration), `"returning_stream"` (ends in
//! `.return`) and `"non_returning_stream"` (ends in a sink such as `.write_file`), and the
//! parts nested in them: `"input_range"`, `"input_read_file"`, `"input_select_all"`,
//! `"input_variable"`, `"select_all_branch"`, `"stream_map"`, `"stream_filter"`,
//! `"stream_filter_map"`, `"stream_permutations"`, `"stream_permutations_with_replacement"`,
//! `"stream_combinations"`, `"stream_keep_first_n"`, `"stream_fold"`, `"stream_ok"`,
//! `"stream_ok_or_panic"`, `"output_write_file"` (two segments per `write_file`: the code
//! before the stream and after it), `"function_signature"`, `"function_body"`,
//! `"struct_field"` and `"enum_variant"`. More kinds may be added without changing the
//! version.
//!
//! # Compatibility
//!
//! * Producers (this module) write exactly the keys above for `"version": 1`. Adding a
//!   key (`ident` was added to version 1 when nested segments were) or a `kind` does not
//!   change the version; removing or renaming a key, changing a
//!   unit or changing the meaning of a field does.
//! * The types in this module only implement [`serde::Serialize`]; consumers in Rust define
//!   their own types for the layout above.
//! * Consumers must check `"version"`, ignore keys they do not know, treat unknown
//!   `kind` strings as opaque and not rely on the order of keys. They should not assume
//!   `parent` is always `null`.
//!
//! ```
//! use marigold_grammar::{emit::EmitDocument, marigold_generate};
//!
//! let src = "x = range(0, 5)\nx.return";
//! let program = marigold_generate(src).unwrap();
//! let doc = EmitDocument::new(src, &program.rust, &program.map);
//! let json = serde_json::to_value(&doc).unwrap();
//! assert_eq!(json["version"], 1);
//! let first = &json["segments"][0];
//! assert_eq!(first["kind"], "stream_variable");
//! assert_eq!(first["ident"], "x");
//! assert_eq!(first["source"]["end_column"], 16);
//! assert_eq!(first["parent"], serde_json::Value::Null);
//! // its input is nested in it
//! let input = &json["segments"][1];
//! assert_eq!(input["kind"], "input_range");
//! assert_eq!(input["parent"], 0);
//! ```

use crate::diagnostics::ByteRange;
use crate::line_index::{ColumnUnit, LineIndex};
use crate::source_map::{SegmentKind, SourceMap};
use serde::Serialize;

/// The `"version"` written to every document. See the [module documentation](self) for
/// what changes it.
///
/// ```
/// assert_eq!(marigold_grammar::emit::EMIT_SCHEMA_VERSION, 1);
/// ```
pub const EMIT_SCHEMA_VERSION: u32 = 1;

/// The features of this crate that change the generated code, sorted.
fn enabled_features() -> Vec<&'static str> {
    let mut features = Vec::new();
    if cfg!(feature = "async-std") {
        features.push("async-std");
    }
    if cfg!(feature = "io") {
        features.push("io");
    }
    if cfg!(feature = "tokio") {
        features.push("tokio");
    }
    features
}

/// A byte range with the line and column of both ends. See the
/// [module documentation](self) for the units.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct EmitRange {
    /// First byte, 0-based.
    pub start: usize,
    /// One past the last byte.
    pub end: usize,
    /// Line of `start`, 1-based.
    pub start_line: usize,
    /// Column of `start` in Unicode scalar values, 1-based.
    pub start_column: usize,
    /// Line of `end`, 1-based.
    pub end_line: usize,
    /// Column of `end` in Unicode scalar values, 1-based.
    pub end_column: usize,
}

impl EmitRange {
    /// Describe `range` of the text `index` was built from. Offsets past the end of the
    /// text are reported as they are, but their line and column are those of the end of
    /// the text (see [`LineIndex::line_col`]).
    ///
    /// ```
    /// use marigold_grammar::diagnostics::ByteRange;
    /// use marigold_grammar::emit::EmitRange;
    /// use marigold_grammar::line_index::LineIndex;
    ///
    /// let text = "ab\n\u{e9}d";
    /// let range = EmitRange::new(ByteRange { start: 1, end: text.len() }, &LineIndex::new(text));
    /// assert_eq!((range.start, range.end), (1, 6));
    /// assert_eq!((range.start_line, range.start_column), (1, 2));
    /// assert_eq!((range.end_line, range.end_column), (2, 3));
    /// ```
    pub fn new(range: ByteRange, index: &LineIndex<'_>) -> EmitRange {
        let start = index.line_col(range.start, ColumnUnit::Chars);
        let end = index.line_col(range.end, ColumnUnit::Chars);
        EmitRange {
            start: range.start,
            end: range.end,
            start_line: start.line,
            start_column: start.column,
            end_line: end.line,
            end_column: end.column,
        }
    }
}

/// One entry of [`EmitDocument::segments`]: a [`crate::source_map::Segment`] with
/// positions and the index of its parent.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct EmitSegment {
    /// What the expression is; serialized as its snake_case name.
    pub kind: SegmentKind,
    /// The declared name; also the name of a struct field or an enum variant. `null`
    /// otherwise.
    pub name: Option<String>,
    /// The Rust identifier the generated code defines, `null` for nested segments. See
    /// [`crate::source_map::Segment::ident`].
    pub ident: Option<String>,
    /// Position of the top-level expression in the source.
    pub expr_index: usize,
    /// Index into [`EmitDocument::segments`] of the innermost enclosing segment
    /// ([`SourceMap::parent`]).
    pub parent: Option<usize>,
    /// Where the expression is in [`EmitDocument::source`].
    pub source: EmitRange,
    /// Where its code is in [`EmitDocument::rust`].
    pub generated: EmitRange,
}

/// A Marigold program, its generated Rust and the map between them, ready to serialize.
/// The layout is described in the [module documentation](self).
///
/// Field order is the key order of the serialized document.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct EmitDocument {
    /// Always [`EMIT_SCHEMA_VERSION`].
    pub version: u32,
    /// The cargo features of this crate that were compiled in, sorted: `"async-std"`,
    /// `"io"` and `"tokio"`. They change the generated Rust.
    pub features: Vec<&'static str>,
    /// The Marigold program the map's source ranges refer to, verbatim.
    pub source: String,
    /// The generated Rust the map's generated ranges refer to.
    pub rust: String,
    /// The segments of the map, in the order of [`SourceMap::segments`].
    pub segments: Vec<EmitSegment>,
}

impl EmitDocument {
    /// Combine a program with the code and map [`crate::marigold_generate`] produced
    /// for it.
    ///
    /// Takes `O(n + s)` for `n` bytes of text and `s` segments (plus a scan of the
    /// line for each position when the text is not ASCII, see [`LineIndex`]). Nothing
    /// is checked: if `map` does not belong to `source` and `rust`, ranges outside a
    /// text or inside a character keep their offsets, and their line and column are
    /// clamped like [`LineIndex::line_col`] does. `parent` is [`SourceMap::parent`]: the
    /// closest earlier segment whose generated range contains the segment's own. A map
    /// whose generated ranges overlap only partly has no defined nesting (see
    /// [`SourceMap::new`]); the document still lists every segment once.
    ///
    /// ```
    /// use marigold_grammar::{emit::EmitDocument, marigold_generate};
    ///
    /// let src = "range(0, 3)\n  .return";
    /// let program = marigold_generate(src).unwrap();
    /// let doc = EmitDocument::new(src, &program.rust, &program.map);
    /// // the stream and its input
    /// assert_eq!(doc.segments.len(), 2);
    /// let range = &doc.segments[0].source;
    /// assert_eq!((range.start_line, range.start_column), (1, 1));
    /// assert_eq!((range.end_line, range.end_column), (2, 10));
    /// ```
    pub fn new(source: &str, rust: &str, map: &SourceMap) -> EmitDocument {
        let source_index = LineIndex::new(source);
        let rust_index = LineIndex::new(rust);

        let segments = map
            .segments()
            .iter()
            .enumerate()
            .map(|(index, segment)| EmitSegment {
                kind: segment.kind,
                name: segment.name.clone(),
                ident: segment.ident.clone(),
                expr_index: segment.expr_index,
                parent: map.parent(index),
                source: EmitRange::new(segment.source, &source_index),
                generated: EmitRange::new(segment.generated, &rust_index),
            })
            .collect();

        EmitDocument {
            version: EMIT_SCHEMA_VERSION,
            features: enabled_features(),
            source: source.to_string(),
            rust: rust.to_string(),
            segments,
        }
    }
}
