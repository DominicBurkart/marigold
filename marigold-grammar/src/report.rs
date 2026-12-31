//! Render mapped rustc diagnostics for the people and agents who write Marigold.
//!
//! Stub of the public surface: every method body is `todo!()` until the implementation lands.
//! Diagnostics of generated code that went through the `m!()` macro path are not mappable.

use crate::diagnostics::ByteRange;
use crate::remap::MappedDiagnostic;
use crate::remap::SegmentRef;
use crate::source_map::{GeneratedProgram, SegmentKind};
use serde::Serialize;
use serde_json::Value;
use std::marker::PhantomData;

/// The `"version"` of the JSON document.
pub const REPORT_SCHEMA_VERSION: u32 = 1;
/// Narrowest width honoured.
pub const MIN_WIDTH: usize = 60;
/// Widest width honoured.
pub const MAX_WIDTH: usize = 400;
/// Default width.
pub const DEFAULT_WIDTH: usize = 80;
/// Default number of expanded diagnostics.
pub const DEFAULT_LIMIT: usize = 3;
/// Most one-line entries listed after the expanded ones.
pub const MAX_COLLAPSED: usize = 20;
/// Most diagnostics expanded when ids are given explicitly.
pub const MAX_ONLY_EXPANDED: usize = 50;
/// Longest message shown, in bytes.
pub const MAX_MESSAGE_BYTES: usize = 2048;
/// Longest raw rustc text shown per diagnostic, in bytes.
pub const MAX_RAW_BYTES: usize = 16 * 1024;
/// Most notes and help lines shown per diagnostic.
pub const MAX_NOTES: usize = 12;

/// Flag spellings used in hints; the command line must accept exactly these.
pub mod flags {
    /// Restrict to diagnostic ids.
    pub const ONLY: &str = "--only";
    /// Detail level.
    pub const DETAIL: &str = "--detail";
    /// Number of expanded diagnostics.
    pub const LIMIT: &str = "--limit";
    /// Show hidden generated-code diagnostics.
    pub const SHOW_NOISE: &str = "--show-noise";
}

/// How much of each diagnostic is shown.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
#[non_exhaustive]
pub enum Detail {
    /// One line.
    Summary,
    /// Source snippet and construct path.
    Snippet,
    /// Notes, help, generated Rust, provenance.
    Context,
    /// rustc's own text.
    Raw,
}

impl Detail {
    /// Every level, shallowest first.
    pub const ALL: [Detail; 4] = [
        Detail::Summary,
        Detail::Snippet,
        Detail::Context,
        Detail::Raw,
    ];

    /// 0 to 3.
    pub fn number(self) -> u8 {
        todo!()
    }

    /// `summary`, `snippet`, `context`, `raw`.
    pub fn name(self) -> &'static str {
        todo!()
    }

    /// From a number 0 to 3 or a name.
    pub fn parse(_s: &str) -> Option<Detail> {
        todo!()
    }

    /// The next deeper level.
    pub fn deeper(self) -> Option<Detail> {
        todo!()
    }
}

/// How to render.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct RenderOptions {
    /// Level for the expanded diagnostics.
    pub detail: Detail,
    /// How many diagnostics are expanded.
    pub limit: usize,
    /// Use ANSI colours.
    pub color: bool,
    /// Terminal width in columns.
    pub width: usize,
    /// Show only these ids.
    pub only: Vec<String>,
    /// Include hidden generated-code diagnostics.
    pub show_noise: bool,
    /// The command line prefix hints are built on.
    pub command: String,
}

impl Default for RenderOptions {
    fn default() -> Self {
        todo!()
    }
}

impl RenderOptions {
    /// Set the detail.
    #[must_use]
    pub fn with_detail(self, _detail: Detail) -> Self {
        todo!()
    }
    /// Set the limit.
    #[must_use]
    pub fn with_limit(self, _limit: usize) -> Self {
        todo!()
    }
    /// Set colour.
    #[must_use]
    pub fn with_color(self, _color: bool) -> Self {
        todo!()
    }
    /// Set the width.
    #[must_use]
    pub fn with_width(self, _width: usize) -> Self {
        todo!()
    }
    /// Set the id filter.
    #[must_use]
    pub fn with_only<I: IntoIterator<Item = S>, S: Into<String>>(self, _only: I) -> Self {
        todo!()
    }
    /// Set show-noise.
    #[must_use]
    pub fn with_show_noise(self, _show_noise: bool) -> Self {
        todo!()
    }
    /// Set the command prefix.
    #[must_use]
    pub fn with_command(self, _command: impl Into<String>) -> Self {
        todo!()
    }
}

/// What the renderer needs to know about the program.
#[derive(Debug, Clone, Copy)]
#[non_exhaustive]
pub struct ReportContext<'a> {
    /// The Marigold source the remapper was built for.
    pub source: &'a str,
    /// The name shown for it.
    pub display_name: &'a str,
    /// The generated program.
    pub generated: &'a GeneratedProgram,
    /// The text of the generated file before `generated.rust`.
    pub prefix: &'a str,
}

impl<'a> ReportContext<'a> {
    /// Build a context.
    pub fn new(
        _source: &'a str,
        _display_name: &'a str,
        _generated: &'a GeneratedProgram,
        _prefix: &'a str,
    ) -> Self {
        todo!()
    }
}

/// One step of a construct path.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct ConstructStep {
    /// What the segment is.
    pub kind: SegmentKind,
    /// Declared name.
    pub name: Option<String>,
    /// Source range.
    pub range: ByteRange,
    /// Source text, shortened.
    pub text: Option<String>,
}

/// Where a span sits in the program's constructs.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct Construct {
    /// Innermost first.
    pub steps: Vec<ConstructStep>,
    /// A sentence about them.
    pub sentence: String,
}

/// A set of mapped diagnostics prepared for rendering.
pub struct Report<'a> {
    marker: PhantomData<&'a MappedDiagnostic>,
}

impl<'a> Report<'a> {
    /// Classify, deduplicate and order the diagnostics.
    pub fn new(_ctx: &ReportContext<'a>, _diagnostics: &'a [MappedDiagnostic]) -> Report<'a> {
        todo!()
    }

    /// Errors, warnings and other diagnostics, hidden ones included.
    pub fn counts(&self) -> (usize, usize, usize) {
        todo!()
    }

    /// Ids in canonical order.
    pub fn ids(&self) -> Vec<&str> {
        todo!()
    }

    /// Text for people.
    pub fn render_human(&self, _opts: &RenderOptions) -> String {
        todo!()
    }

    /// The JSON document as a value.
    pub fn json_value(&self, _opts: &RenderOptions) -> Value {
        todo!()
    }

    /// The JSON document as pretty text.
    pub fn json_string(&self, _opts: &RenderOptions) -> String {
        todo!()
    }

    /// The construct path of a segment.
    pub fn construct(&self, _segment: &SegmentRef) -> Construct {
        todo!()
    }
}

#[cfg(test)]
mod tests {}
