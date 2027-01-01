//! Structured, position-aware diagnostics for Marigold source.
//!
//! Unlike [`crate::marigold_parse`], which stops at the first error and returns
//! a flat message, [`crate::marigold_check`] returns every diagnostic it can
//! find (errors, warnings and information), each carrying a byte range into the original source. Ranges always lie
//! on `char` boundaries within the input, so they can be converted to any
//! editor position encoding.
//!
//! ```
//! use marigold_grammar::marigold_check;
//! use marigold_grammar::diagnostics::Severity;
//!
//! let src = "range(Color).return";
//! let diags = marigold_check(src);
//! assert_eq!(diags.len(), 1);
//! assert_eq!(diags[0].code, "undefined-enum");
//! assert_eq!(diags[0].severity, Severity::Error);
//! assert!(diags[0].range.end <= src.len());
//! ```

use crate::bound_resolution::ResolutionError;
use crate::span_index::SpanIndex;
use serde::Serialize;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
pub struct ByteRange {
    pub start: usize,
    pub end: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "lowercase")]
#[non_exhaustive]
pub enum Severity {
    Error,
    Warning,
    Information,
}

impl Severity {
    /// ```
    /// use marigold_grammar::diagnostics::Severity;
    ///
    /// assert_eq!(Severity::Error.as_str(), "error");
    /// assert_eq!(Severity::Warning.as_str(), "warning");
    /// assert_eq!(Severity::Information.as_str(), "information");
    /// ```
    pub fn as_str(self) -> &'static str {
        match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Information => "information",
        }
    }
}

/// Largest input, in bytes, that `marigold_check` will parse.
///
/// ```
/// use marigold_grammar::{diagnostics::MAX_CHECK_INPUT_BYTES, marigold_check};
///
/// let oversized = " ".repeat(MAX_CHECK_INPUT_BYTES + 1);
/// assert_eq!(marigold_check(&oversized)[0].code, "input-too-large");
/// ```
pub const MAX_CHECK_INPUT_BYTES: usize = 10 * 1024 * 1024;

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[non_exhaustive]
pub struct Diagnostic {
    pub range: ByteRange,
    pub severity: Severity,
    pub code: &'static str,
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub help: Option<String>,
}

impl Diagnostic {
    /// ```
    /// let diags = marigold_grammar::marigold_check("range(Color).return");
    /// assert!(diags[0].is_error());
    /// ```
    pub fn is_error(&self) -> bool {
        self.severity == Severity::Error
    }

    pub(crate) fn error(range: ByteRange, code: &'static str, message: String) -> Self {
        Self {
            range,
            severity: Severity::Error,
            code,
            message,
            help: None,
        }
    }

    pub(crate) fn input_too_large(src: &str) -> Self {
        Self::whole(
            src,
            "input-too-large",
            format!(
                "input exceeds the {} MiB limit for diagnostics",
                MAX_CHECK_INPUT_BYTES / (1024 * 1024)
            ),
        )
    }

    pub(crate) fn new(
        range: ByteRange,
        severity: Severity,
        code: &'static str,
        message: String,
    ) -> Self {
        Self {
            severity,
            ..Self::error(range, code, message)
        }
    }

    pub(crate) fn information(range: ByteRange, code: &'static str, message: String) -> Self {
        Self {
            severity: Severity::Information,
            ..Self::error(range, code, message)
        }
    }

    pub(crate) fn whole(src: &str, code: &'static str, message: String) -> Self {
        Self::error(
            ByteRange {
                start: 0,
                end: src.len(),
            },
            code,
            message,
        )
    }

    pub(crate) fn from_pest<R: pest::RuleType>(src: &str, e: &pest::error::Error<R>) -> Self {
        let (start, end) = match e.location {
            pest::error::InputLocation::Pos(p) => {
                let start = floor_char_boundary(src, p);
                let end = src[start..]
                    .chars()
                    .next()
                    .map_or(start, |c| start + c.len_utf8());
                (start, end)
            }
            pest::error::InputLocation::Span((s, e)) => {
                let start = floor_char_boundary(src, s);
                (start, floor_char_boundary(src, e).max(start))
            }
        };
        Self::error(
            ByteRange { start, end },
            "syntax-error",
            syntax_error_message(&e.variant),
        )
    }

    pub(crate) fn rebased(mut self, offset: usize, limit: usize) -> Self {
        let start = (self.range.start + offset).min(limit);
        let end = (self.range.end + offset).clamp(start, limit);
        self.range = ByteRange { start, end };
        self
    }

    pub(crate) fn with_help(mut self, help: String) -> Self {
        self.help = Some(help);
        self
    }

    pub(crate) fn from_resolution(src: &str, index: &SpanIndex, e: &ResolutionError) -> Vec<Self> {
        let refs_named = |names: &[&str]| -> Vec<ByteRange> {
            index
                .bound_type_refs
                .iter()
                .filter(|(n, _)| names.contains(&n.as_str()))
                .map(|(_, r)| *r)
                .collect()
        };
        let (code, ranges) = match e {
            ResolutionError::CyclicDependency { cycle } => {
                let names: Vec<&str> = cycle.iter().map(String::as_str).collect();
                ("cyclic-bound", refs_named(&names))
            }
            ResolutionError::UndefinedType(name) => ("undefined-type", refs_named(&[name])),
            ResolutionError::InvalidOperation { type_name, .. } => {
                ("invalid-bound-operation", refs_named(&[type_name]))
            }
            ResolutionError::DivisionByZero => ("bound-division-by-zero", Vec::new()),
            ResolutionError::BoundsViolation { field, .. } => (
                "bounds-violation",
                index
                    .bounded_field_types
                    .iter()
                    .filter(|(f, _)| f == field)
                    .map(|(_, r)| *r)
                    .collect(),
            ),
        };
        if ranges.is_empty() {
            return vec![Self::whole(src, code, e.to_string())];
        }
        ranges
            .into_iter()
            .map(|r| Self::error(r, code, e.to_string()))
            .collect()
    }
}

fn floor_char_boundary(src: &str, i: usize) -> usize {
    let mut i = i.min(src.len());
    while !src.is_char_boundary(i) {
        i -= 1;
    }
    i
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn warning_constructor_sets_severity() {
        let d = Diagnostic::new(
            ByteRange { start: 1, end: 3 },
            Severity::Warning,
            "w",
            "m".into(),
        );
        assert_eq!(d.severity, Severity::Warning);
        assert_eq!(d.code, "w");
        assert_eq!(d.range, ByteRange { start: 1, end: 3 });
        assert_eq!(d.help, None);
    }

    #[test]
    fn information_constructor_sets_severity_and_is_not_an_error() {
        let d = Diagnostic::information(ByteRange { start: 0, end: 1 }, "i", "m".into());
        assert_eq!(d.severity, Severity::Information);
        assert!(!d.is_error());
    }

    #[test]
    fn error_constructor_sets_severity() {
        let d = Diagnostic::error(ByteRange { start: 0, end: 0 }, "e", "m".into());
        assert_eq!(d.severity, Severity::Error);
    }

    #[test]
    fn severity_serializes_lowercase() {
        assert_eq!(
            serde_json::to_string(&Severity::Error).unwrap(),
            "\"error\""
        );
        assert_eq!(
            serde_json::to_string(&Severity::Warning).unwrap(),
            "\"warning\""
        );
        assert_eq!(
            serde_json::to_string(&Severity::Information).unwrap(),
            "\"information\""
        );
    }
}

/// What the grammar expected at a syntax error, in words: `expected stream_function or
/// output_function` becomes `expected a stream function such as `.map(f)`, or an output function
/// (`.return` or `.write_file(...)`)`. Rules without a phrase here are named by their own name
/// with spaces for underscores, so a rule added to the grammar later is still readable.
pub(crate) fn rule_words(rule: &str) -> String {
    let words = match rule {
        "program" | "expr" => "a stream, a stream variable, a struct, an enum or a fn",
        "EOI" => "the end of the program",
        "stream" | "input_and_maybe_stream_functions" => "a stream such as `range(0, 10).return`",
        "stream_variable_declaration" => "a stream variable such as `x = range(0, 10)`",
        "input_function" | "range_input" => {
            "an input such as `range(0, 10)`, `read_file(...)` or `select_all(...)`"
        }
        "stream_function" => "a stream function such as `.map(f)`",
        "output_function" => "an output function (`.return` or `.write_file(...)`)",
        "identifier" | "free_text_identifier" => "a name",
        "type_identifier" | "type_expr" | "type_annotation" => "a type",
        "free_text_literal" => "a number or a name",
        "inclusive_marker" => "`=`",
        "quoted_string" => "a string in double quotes",
        "number" => "a number",
        "struct_decl" => "a struct declaration",
        "enum_decl" => "an enum declaration",
        "fn_decl" => "a fn declaration",
        "fn_body" => "a function body in braces",
        "field_type" | "optional_type" | "primitive_type" => "a field type",
        "default_variant" => "a `default` variant",
        "write_file_format" => "a file format such as `csv`",
        "compression_type" => "`none` or `gz`",
        "boolean_value" => "`true` or `false`",
        other => return other.replace('_', " "),
    };
    words.to_string()
}

fn join_words(rules: &[String]) -> String {
    let mut words: Vec<String> = Vec::new();
    for word in rules.iter().map(|r| rule_words(r)) {
        if !words.contains(&word) {
            words.push(word);
        }
    }
    match words.as_slice() {
        [] => String::new(),
        [one] => one.clone(),
        [first, last] => format!("{first} or {last}"),
        [init @ .., last] => format!("{}, or {last}", init.join(", ")),
    }
}

fn syntax_error_message<R: pest::RuleType>(variant: &pest::error::ErrorVariant<R>) -> String {
    match variant {
        pest::error::ErrorVariant::ParsingError {
            positives,
            negatives,
        } => {
            let names =
                |rules: &[R]| -> Vec<String> { rules.iter().map(|r| format!("{r:?}")).collect() };
            match (positives.is_empty(), negatives.is_empty()) {
                (false, true) => format!("expected {}", join_words(&names(positives))),
                (true, false) => format!("unexpected {}", join_words(&names(negatives))),
                (false, false) => format!(
                    "unexpected {}; expected {}",
                    join_words(&names(negatives)),
                    join_words(&names(positives))
                ),
                (true, true) => "unknown parsing error".to_string(),
            }
        }
        pest::error::ErrorVariant::CustomError { message } => message.clone(),
    }
}
