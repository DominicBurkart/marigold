#![doc = include_str!("../README.md")]

mod format;
mod guard;
mod lex;
#[cfg(target_arch = "wasm32")]
mod wasm;

use marigold_grammar::diagnostics::{ByteRange, MAX_CHECK_INPUT_BYTES};
use marigold_grammar::line_index::{ColumnUnit, LineIndex};
use marigold_grammar::symbols::{SymbolIndex, SymbolKind};
use serde::Serialize;

pub use guard::MAX_SOURCE_BYTES;
pub use lex::{Token, TokenClass};

const MAX_LABEL_CHARS: usize = 80;
const TOO_COMPLEX: &str = "program is nested or chained too deeply for the playground";
const INVALID_RUST: &str =
    "the generated code is not valid Rust; check the function bodies and types";

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Severity {
    Error,
    Warning,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Diagnostic {
    pub severity: Severity,
    pub code: String,
    pub message: String,
    pub start: usize,
    pub end: usize,
    pub line: usize,
    pub column: usize,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Stream {
    pub label: String,
    pub cardinality: String,
    pub time: String,
    pub space: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Program {
    pub time: String,
    pub space: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Inspection {
    pub rust: Option<String>,
    pub diagnostics: Vec<Diagnostic>,
    pub streams: Vec<Stream>,
    pub program: Option<Program>,
    pub tokens: Vec<Token>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct BuildInfo {
    pub version: String,
    pub features: Vec<String>,
}

struct Positions<'a> {
    utf16: Vec<usize>,
    lines: LineIndex<'a>,
}

impl<'a> Positions<'a> {
    fn new(source: &'a str) -> Self {
        let mut utf16 = vec![0; source.len() + 1];
        let mut units = 0;
        for (i, c) in source.char_indices() {
            utf16[i..i + c.len_utf8()].fill(units);
            units += c.len_utf16();
        }
        utf16[source.len()] = units;
        Positions {
            utf16,
            lines: LineIndex::new(source),
        }
    }

    fn offset(&self, byte: usize) -> usize {
        self.utf16[byte.min(self.utf16.len() - 1)]
    }

    fn diagnostic(
        &self,
        severity: Severity,
        code: &str,
        message: String,
        range: ByteRange,
    ) -> Diagnostic {
        let position = self.lines.line_col(range.start, ColumnUnit::Utf16);
        Diagnostic {
            severity,
            code: code.to_string(),
            message,
            start: self.offset(range.start),
            end: self.offset(range.end),
            line: position.line,
            column: position.column,
        }
    }
}

fn whole(source: &str) -> ByteRange {
    ByteRange {
        start: 0,
        end: source.len(),
    }
}

fn rejected(source: &str, code: &str, message: String, tokens: Vec<Token>) -> Inspection {
    let positions = Positions::new(source);
    Inspection {
        rust: None,
        diagnostics: vec![positions.diagnostic(Severity::Error, code, message, whole(source))],
        streams: Vec::new(),
        program: None,
        tokens: utf16_tokens(tokens, &positions),
    }
}

fn oversize(source: &str) -> Inspection {
    let message = format!(
        "input exceeds the playground limit of {} KiB",
        MAX_SOURCE_BYTES / 1024
    );
    if source.len() <= MAX_CHECK_INPUT_BYTES {
        return rejected(source, "input-too-large", message, Vec::new());
    }
    let length = source.encode_utf16().count();
    Inspection {
        rust: None,
        diagnostics: vec![Diagnostic {
            severity: Severity::Error,
            code: "input-too-large".to_string(),
            message,
            start: 0,
            end: length,
            line: 1,
            column: 1,
        }],
        streams: Vec::new(),
        program: None,
        tokens: Vec::new(),
    }
}

fn utf16_tokens(tokens: Vec<Token>, positions: &Positions) -> Vec<Token> {
    tokens
        .into_iter()
        .map(|t| Token {
            start: positions.offset(t.start),
            end: positions.offset(t.end),
            class: t.class,
        })
        .collect()
}

fn apply_symbols(tokens: &mut [Token], symbols: &SymbolIndex) {
    let declarations = symbols.declarations.iter().map(|d| (d.range, d.kind));
    let references = symbols.references.iter().map(|r| (r.range, r.kind));
    for (range, kind) in declarations.chain(references) {
        if let Ok(i) = tokens.binary_search_by_key(&range.start, |t| t.start) {
            if tokens[i].end == range.end && tokens[i].class != TokenClass::Keyword {
                tokens[i].class = match kind {
                    SymbolKind::Function => TokenClass::Function,
                    SymbolKind::Struct | SymbolKind::Enum => TokenClass::Type,
                    _ => TokenClass::Variable,
                };
            }
        }
    }
}

fn check(source: &str, positions: &Positions) -> Vec<Diagnostic> {
    marigold_grammar::marigold_check(source)
        .into_iter()
        .map(|d| {
            let severity = if d.is_error() {
                Severity::Error
            } else {
                Severity::Warning
            };
            let message = match d.help {
                Some(help) => format!("{}; {help}", d.message),
                None => d.message,
            };
            positions.diagnostic(severity, d.code, message, d.range)
        })
        .collect()
}

fn invalid_rust_range(source: &str) -> ByteRange {
    marigold_grammar::marigold_generate(source)
        .ok()
        .and_then(|program| {
            program
                .map
                .top_level()
                .find(|s| {
                    !format::parses_as_statements(&program.rust[s.generated.start..s.generated.end])
                })
                .map(|s| s.source)
        })
        .unwrap_or_else(|| whole(source))
}

fn label(name: Option<String>, text: &str) -> String {
    name.unwrap_or_else(|| {
        let mut code = text.to_string();
        for token in lex::lex(text).iter().rev() {
            if token.class == TokenClass::Comment {
                code.replace_range(token.start..token.end, "");
            }
        }
        let flat = code.split_whitespace().collect::<Vec<_>>().join(" ");
        match flat.char_indices().nth(MAX_LABEL_CHARS) {
            Some((cut, _)) => format!("{}…", &flat[..cut]),
            None => flat,
        }
    })
}

fn complexities(source: &str) -> (Vec<Stream>, Option<Program>) {
    let (Ok(nodes), Ok(analysis)) = (
        marigold_grammar::marigold_stream_complexities(source),
        marigold_grammar::marigold_analyze(source),
    ) else {
        return (Vec::new(), None);
    };
    let streams: Vec<Stream> = nodes
        .into_iter()
        .map(|node| Stream {
            label: label(node.name, &source[node.range.start..node.range.end]),
            cardinality: format::cardinality(&node.complexity.cardinality),
            time: node.complexity.time_class.to_string(),
            space: node.complexity.space_class.to_string(),
        })
        .collect();
    let program = (!streams.is_empty()).then(|| Program {
        time: analysis.program_time.to_string(),
        space: analysis.program_space.to_string(),
    });
    (streams, program)
}

pub fn inspect(source: &str) -> Inspection {
    if source.len() > MAX_SOURCE_BYTES {
        return oversize(source);
    }
    let mut tokens = lex::lex(source);
    if guard::exceeds_source_limits(source) {
        return rejected(source, "too-complex", TOO_COMPLEX.to_string(), tokens);
    }
    let positions = Positions::new(source);
    let mut diagnostics = check(source, &positions);
    let mut rust = None;
    if diagnostics.iter().all(|d| d.severity != Severity::Error) {
        match marigold_grammar::marigold_parse(source) {
            Ok(code) if guard::exceeds_rust_depth(&code) => diagnostics.push(positions.diagnostic(
                Severity::Error,
                "too-complex",
                TOO_COMPLEX.to_string(),
                whole(source),
            )),
            Ok(code) => {
                rust = format::pretty(&code);
                if rust.is_none() {
                    diagnostics.push(positions.diagnostic(
                        Severity::Error,
                        "invalid-rust",
                        INVALID_RUST.to_string(),
                        invalid_rust_range(source),
                    ));
                }
            }
            Err(e) => diagnostics.push(positions.diagnostic(
                Severity::Error,
                "codegen-error",
                e.0,
                whole(source),
            )),
        }
    }
    let mut streams = Vec::new();
    let mut program = None;
    if rust.is_some() {
        if guard::exceeds_analysis_limits(source) {
            diagnostics.push(positions.diagnostic(
                Severity::Warning,
                "analysis-skipped",
                "complexity analysis skipped: the combinatoric sizes are too large to evaluate \
                 in the playground"
                    .to_string(),
                whole(source),
            ));
        } else {
            (streams, program) = complexities(source);
        }
    }
    apply_symbols(&mut tokens, &marigold_grammar::marigold_symbols(source));
    Inspection {
        rust,
        diagnostics,
        streams,
        program,
        tokens: utf16_tokens(tokens, &positions),
    }
}

fn to_json<T: Serialize>(value: &T) -> String {
    serde_json::to_value(value)
        .map(|v| v.to_string())
        .unwrap_or_default()
}

pub fn inspect_json(source: &str) -> String {
    to_json(&inspect(source))
}

fn grammar_features() -> Vec<String> {
    let map = marigold_grammar::marigold_generate("")
        .map(|program| program.map)
        .ok();
    map.and_then(|map| {
        serde_json::to_value(marigold_grammar::emit::EmitDocument::new("", "", &map)).ok()
    })
    .and_then(|document| serde_json::from_value(document["features"].clone()).ok())
    .unwrap_or_default()
}

pub fn build_info() -> BuildInfo {
    BuildInfo {
        version: env!("CARGO_PKG_VERSION").to_string(),
        features: grammar_features(),
    }
}

pub fn build_info_json() -> String {
    to_json(&build_info())
}
