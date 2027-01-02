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
        if let Some(at) = first_unclosed_block_comment(src, start) {
            return Self::error(
                ByteRange {
                    start: at,
                    end: at + 2,
                },
                "syntax-error",
                "this block comment is never closed (block comments nest, so every `/*` needs its own `*/`)"
                    .to_string(),
            );
        }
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
/// (`.return` or `.write_file(...)`)`. Every rule of the grammar that pest can report has a phrase
/// (`every_reportable_rule_has_a_phrase` in this module's tests keeps it so); a rule without one
/// is named by its own name with spaces for underscores, so that a rule added to the grammar
/// later is still readable until it gets its phrase.
pub(crate) fn rule_words(rule: &str) -> String {
    rule_phrase(rule).map_or_else(|| rule.replace('_', " "), str::to_string)
}

/// The phrase for one rule of the grammar, or `None` for a rule that pest never reports (a
/// silent one) or that is new.
fn rule_phrase(rule: &str) -> Option<&'static str> {
    Some(match rule {
        "program" | "expr" => "a stream, a stream variable, a struct, an enum or a fn",
        "EOI" => "the end of the program",
        "stream" | "input_and_maybe_stream_functions" => "a stream such as `range(0, 10).return`",
        "stream_variable_declaration" => "a stream variable such as `x = range(0, 10)`",
        "input_function" | "range_input" | "read_file_csv_input" | "select_all_input" => {
            "an input such as `range(0, 10)`, `read_file(...)` or `select_all(...)`"
        }
        "stream_function"
        | "map_fn"
        | "filter_fn"
        | "filter_map_fn"
        | "permutations_fn"
        | "permutations_with_replacement_fn"
        | "combinations_fn"
        | "keep_first_n_fn"
        | "fold_fn"
        | "ok_fn"
        | "ok_or_panic_fn" => "a stream function such as `.map(f)`",
        "output_function" | "return_fn" | "write_file_fn" => {
            "an output function (`.return` or `.write_file(...)`)"
        }
        "identifier" | "free_text_identifier" => "a name",
        "type_identifier"
        | "type_expr"
        | "type_annotation"
        | "fn_param_type"
        | "fn_param_type_segment"
        | "fn_param_type_inner_segment"
        | "fn_return_type" => "a type",
        "bound_type_name" => "a type name",
        "generic_params" => "generic parameters in `<...>`",
        "free_text_literal" => "a number or a name",
        "inclusive_marker" => "`=`",
        "quoted_string" => "a string in double quotes",
        "number" => "a number",
        "bounded_int_type" => "an `int[min, max]` type",
        "bounded_uint_type" => "a `uint[min, max]` type",
        "bound_expr"
        | "bound_additive_expr"
        | "bound_multiplicative_expr"
        | "bound_unary_expr"
        | "bound_primary_expr"
        | "bound_literal"
        | "bound_type_ref" => "a bound such as `0` or `Color.len()`",
        "bound_method" => "`len`, `min`, `max` or `cardinality`",
        "bound_add_op" => "`+` or `-`",
        "bound_mul_op" => "`*` or `/`",
        "struct_decl" => "a struct declaration",
        "struct_body" => "a struct body in braces",
        "struct_field" | "struct_field_list" => "a field such as `name: i32`",
        "enum_decl" => "an enum declaration",
        "enum_body" => "an enum body in braces",
        "enum_variant" | "enum_variant_list" => "an enum variant",
        "enum_value" => "an enum value such as `= \"text\"`",
        "fn_decl" => "a fn declaration",
        "fn_param_list" | "fn_param" => "a fn parameter such as `x: i32`",
        "fn_param_ref" => "`&`",
        "fn_body" => "a function body in braces",
        "fn_body_braced"
        | "fn_body_content"
        | "fn_string_literal"
        | "fn_raw_string_literal"
        | "fn_raw_string_hashes"
        | "fn_raw_string_body"
        | "fn_char_literal"
        | "fn_escape_sequence"
        | "fn_line_comment"
        | "fn_block_comment" => "Rust code in the function body",
        "field_type" | "optional_type" | "primitive_type" | "string_type" => "a field type",
        "default_variant" => "a `default` variant",
        "default_variant_type" => "a type in parentheses for the default variant",
        "write_file_format" => "a file format such as `csv`",
        "write_file_compression" => "a `compression=` setting",
        "compression_type" => "`none` or `gz`",
        "boolean_value" => "`true` or `false`",
        _ => return None,
    })
}

/// The offset of the first `/*` at or after `from` that never closes, skipping line comments and
/// closed block comments. rustc reports such a comment as the error whatever else is wrong, and
/// pest's own error sits at the token before it. The scan gives up at the first `"`, `'` or `\`
/// outside a comment: past that point the text may be the body of a function, where Rust's string
/// and character rules apply (`"\"/*"`, `'"'`, `r#"a"b"#`), and a generic message beats a wrong one.
fn first_unclosed_block_comment(src: &str, from: usize) -> Option<usize> {
    let mut at = from;
    while at < src.len() {
        let rest = &src[at..];
        if rest.starts_with("//") {
            at += rest.find('\n').unwrap_or(rest.len());
        } else if rest.starts_with("/*") {
            match crate::sub_spans::block_comment_len(rest) {
                Some(len) => at += len,
                None => return Some(at),
            }
        } else if rest.starts_with(['"', '\'', '\\']) {
            return None;
        } else {
            at += rest.chars().next().map_or(1, char::len_utf8);
        }
    }
    None
}

fn join_words(rules: &[String]) -> String {
    let mut words: Vec<String> = Vec::new();
    for word in rules.iter().map(|r| rule_words(r)) {
        if !words.contains(&word) {
            words.push(word);
        }
    }
    if words.iter().any(|w| w == "a number or a name") {
        words.retain(|w| w != "a number" && w != "a name");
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

#[cfg(test)]
mod phrase_tests {
    use super::rule_phrase;

    const GRAMMAR: &str = include_str!("marigold.pest");

    fn reportable_rules() -> Vec<&'static str> {
        GRAMMAR
            .lines()
            .filter_map(|line| {
                let (name, rest) = line.split_once('=')?;
                let (name, rest) = (name.trim(), rest.trim_start());
                let plain =
                    !name.is_empty() && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
                let silent = rest.starts_with("_{");
                (plain && rest.contains('{') && !silent && name != "WHITESPACE").then_some(name)
            })
            .collect()
    }

    #[test]
    fn every_reportable_rule_has_a_phrase() {
        let rules = reportable_rules();
        assert!(rules.len() > 70, "{} rules found", rules.len());
        let missing: Vec<_> = rules
            .iter()
            .filter(|rule| rule_phrase(rule).is_none() && **rule != "SOI")
            .collect();
        assert!(missing.is_empty(), "rules without a phrase: {missing:?}");
    }

    #[test]
    fn the_phrases_are_a_closed_list_of_plain_words() {
        let mut phrases: Vec<&str> = reportable_rules()
            .iter()
            .filter_map(|rule| rule_phrase(rule))
            .collect();
        phrases.sort_unstable();
        phrases.dedup();
        let allowed = [
            "Rust code in the function body",
            "`&`",
            "`*` or `/`",
            "`+` or `-`",
            "`=`",
            "`len`, `min`, `max` or `cardinality`",
            "`none` or `gz`",
            "`true` or `false`",
            "a `compression=` setting",
            "a `default` variant",
            "a `uint[min, max]` type",
            "a bound such as `0` or `Color.len()`",
            "a field such as `name: i32`",
            "a field type",
            "a file format such as `csv`",
            "a fn declaration",
            "a fn parameter such as `x: i32`",
            "a function body in braces",
            "a name",
            "a number",
            "a number or a name",
            "a stream function such as `.map(f)`",
            "a stream such as `range(0, 10).return`",
            "a stream variable such as `x = range(0, 10)`",
            "a stream, a stream variable, a struct, an enum or a fn",
            "a string in double quotes",
            "a struct body in braces",
            "a struct declaration",
            "a type",
            "a type in parentheses for the default variant",
            "a type name",
            "an `int[min, max]` type",
            "an enum body in braces",
            "an enum declaration",
            "an enum value such as `= \"text\"`",
            "an enum variant",
            "an input such as `range(0, 10)`, `read_file(...)` or `select_all(...)`",
            "an output function (`.return` or `.write_file(...)`)",
            "generic parameters in `<...>`",
        ];
        assert_eq!(phrases, allowed);
        for phrase in phrases {
            let outside_code: String = phrase.split('`').step_by(2).collect();
            assert!(!outside_code.contains('_'), "{phrase}");
        }
    }

    #[test]
    fn a_syntax_error_message_is_made_of_phrases_from_the_list_and_nothing_else() {
        let mut phrases: Vec<&str> = reportable_rules()
            .iter()
            .filter_map(|rule| rule_phrase(rule))
            .collect();
        phrases.push(rule_phrase("EOI").unwrap());
        phrases.sort_unstable_by_key(|p| std::cmp::Reverse(p.len()));
        phrases.dedup();
        let programs = [
            "range(0, 3).map(double",
            "range(0 3).return",
            "x = ",
            "struct { a: i32 }",
            "range(0,3).map(.return",
            "enum E {",
            "fn f( -> i32 { 1 }",
            "fn f(x) -> i32 { 1 }",
            "struct S { a: int[1, ] }",
            "struct S { a: uint[Color.len( }",
            "range(0, 3).write_file(\"o.csv\", csv, compression=zip)",
            "read_file(\"a.csv\", csv, struct=).return",
            "read_file(\"a.csv\", csv, struct=S, infer_compression=maybe).return",
            "select_all(range(0, 3)",
            "x = range(0, 3)\nx.",
            "enum E { A = }",
            "enum E { default D( }",
            "range(0, =).return",
            "range(0, 3).return 7",
            "range(0, 3).return)",
            "range(",
            "range(0,",
            "range(0, 3).permutations(",
            "range(0, 3).keep_first_n(2,",
            "range(0, 3).fold(0,",
            "fn f(x: i32) -> i32 {",
            "fn f(x: i32) -> { 1 }",
            "struct Pair {\n    a: u32",
            "struct S { a: Vec<",
            "struct S { a: Option<i32 }",
            "fn f(x: &) -> i32 { 1 }",
            "read_file(\"a.csv\", csv, struct=S).ok()  x",
        ];
        let mut seen = 0;
        for src in programs {
            for d in crate::marigold_check(src)
                .iter()
                .filter(|d| d.code == "syntax-error")
            {
                seen += 1;
                let mut rest = d
                    .message
                    .replace("unexpected ", " ")
                    .replace("expected ", " ");
                for phrase in &phrases {
                    rest = rest.replace(phrase, " ");
                }
                let leftover: Vec<&str> = rest
                    .split(|c: char| c.is_whitespace() || c == ',' || c == ';')
                    .filter(|w| !w.is_empty() && *w != "or")
                    .collect();
                assert!(
                    leftover.is_empty(),
                    "{src:?}: {leftover:?} in {:?}",
                    d.message
                );
            }
        }
        assert_eq!(seen, programs.len());
    }

    #[test]
    fn a_rule_without_a_phrase_is_named_by_its_own_name_and_the_message_roles_are_kept() {
        assert_eq!(super::rule_words("some_new_rule"), "some new rule");
        assert_eq!(super::rule_words("EOI"), "the end of the program");
        use crate::parser::Rule;
        use pest::error::ErrorVariant::ParsingError;
        let message = |positives: Vec<Rule>, negatives: Vec<Rule>| {
            super::syntax_error_message(&ParsingError {
                positives,
                negatives,
            })
        };
        assert_eq!(message(vec![Rule::number], vec![]), "expected a number");
        assert_eq!(message(vec![], vec![Rule::number]), "unexpected a number");
        assert_eq!(
            message(vec![Rule::number], vec![Rule::quoted_string]),
            "unexpected a string in double quotes; expected a number"
        );
        assert_eq!(message(vec![], vec![]), "unknown parsing error");
    }
}
