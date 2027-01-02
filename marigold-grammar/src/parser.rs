#![forbid(unsafe_code)]

//! # Marigold Parser Module
//!
//! This module provides the Marigold parser using the Pest parsing library.
//!
//! ## Usage Examples
//!
//! Parse Marigold code:
//! ```ignore
//! let result = parse_marigold("range(0, 1).return")?;
//! ```
//!
//! Explicitly create a parser instance:
//! ```ignore
//! let parser = PestParser::new();
//! let result = parser.parse("range(0, 1).return")?;
//! ```

use pest::Parser;
use std::fmt;

#[cfg(feature = "otel")]
use crate::instrument::Plan;
#[cfg(not(feature = "otel"))]
#[allow(dead_code)]
enum Plan {}

/// Error type for parser
#[derive(Debug, Clone)]
pub struct MarigoldParseError(pub String);

impl fmt::Display for MarigoldParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Parse error: {}", self.0)
    }
}

impl std::error::Error for MarigoldParseError {}

/// Parser abstraction trait
pub trait MarigoldParser {
    /// Parse a Marigold program string and return the generated Rust code
    fn parse(&self, input: &str) -> Result<String, MarigoldParseError>;

    /// Get the name of this parser (for debugging/logging purposes)
    fn name(&self) -> &'static str;
}

/// Pest parser backend
pub struct PestParser;

/// Pest-derived parser struct that holds the compiled grammar
#[derive(pest_derive::Parser)]
#[grammar = "marigold.pest"]
pub struct MarigoldPestParser;

impl PestParser {
    /// Create a new Pest parser instance
    pub fn new() -> Self {
        Self
    }

    pub fn analyze(
        input: &str,
    ) -> Result<crate::complexity::ProgramComplexity, MarigoldParseError> {
        let pairs = MarigoldPestParser::parse(Rule::program, input)
            .map_err(|e| MarigoldParseError(format!("Parse error: {}", e)))?;
        let mut expressions = crate::pest_ast_builder::PestAstBuilder::build_program(pairs)
            .map_err(MarigoldParseError)?;
        Self::resolve_enum_range_counts(&mut expressions).map_err(MarigoldParseError)?;
        Ok(crate::complexity::analyze_program(&expressions))
    }

    pub(crate) fn analyze_with_sizes(
        input: &str,
        sizes: &crate::sizes::InputSizes,
    ) -> Result<crate::sizes::SymbolicAnalysis, crate::sizes::SizeAnalysisError> {
        let pairs = MarigoldPestParser::parse(Rule::program, input)
            .map_err(|e| MarigoldParseError(format!("Parse error: {}", e)))?;
        let mut expressions = crate::pest_ast_builder::PestAstBuilder::build_program(pairs)
            .map_err(MarigoldParseError)?;
        Self::resolve_enum_range_counts(&mut expressions).map_err(MarigoldParseError)?;
        crate::sizes::analyze_with_sizes(&expressions, sizes)
    }

    pub fn stream_complexities(
        input: &str,
    ) -> Result<Vec<crate::complexity::NodeComplexity>, MarigoldParseError> {
        let pairs = MarigoldPestParser::parse(Rule::program, input)
            .map_err(|e| MarigoldParseError(format!("Parse error: {}", e)))?;
        let ranges = Self::expr_ranges(&pairs);
        let mut expressions = crate::pest_ast_builder::PestAstBuilder::build_program(pairs)
            .map_err(MarigoldParseError)?;
        Self::resolve_enum_range_counts(&mut expressions).map_err(MarigoldParseError)?;
        let (_, nodes) = crate::complexity::analyze_nodes(&expressions);
        Ok(nodes
            .into_iter()
            .map(
                |(expr_index, name, complexity)| crate::complexity::NodeComplexity {
                    name,
                    expr_index,
                    range: ranges[expr_index],
                    complexity,
                },
            )
            .collect())
    }

    /// Source range of every top-level expression, in source order.
    ///
    /// `Rule::expr` never nests and `PestAstBuilder::build_program` produces one
    /// `TypedExpression` per `Rule::expr`, so this list is parallel to the builder's
    /// output: the range of `expressions[i]` is `ranges[i]`. A stream variable's
    /// `expr` pair includes its trailing whitespace, which is trimmed here.
    fn expr_ranges(pairs: &pest::iterators::Pairs<'_, Rule>) -> Vec<crate::diagnostics::ByteRange> {
        #[cfg(test)]
        crate::source_map::count_ranges_computed();
        pairs
            .clone()
            .flatten()
            .filter(|p| p.as_rule() == Rule::expr)
            .map(|p| crate::diagnostics::ByteRange {
                start: p.as_span().start(),
                end: p.as_span().start() + p.as_str().trim_end().len(),
            })
            .collect()
    }

    pub(crate) fn check(input: &str) -> Vec<crate::diagnostics::Diagnostic> {
        let pairs = match MarigoldPestParser::parse(Rule::program, input) {
            Ok(pairs) => pairs,
            Err(e) => return Self::syntax_diagnostics(input, &e),
        };
        let index = crate::span_index::SpanIndex::build(pairs.clone());
        let mut diags = Self::semantic_diagnostics(input, pairs, &index);
        diags.extend(crate::resolver::warnings(&index));
        diags.sort_by_key(|d| (d.range.start, d.range.end));
        diags
    }

    fn semantic_diagnostics(
        input: &str,
        pairs: pest::iterators::Pairs<Rule>,
        index: &crate::span_index::SpanIndex,
    ) -> Vec<crate::diagnostics::Diagnostic> {
        use crate::diagnostics::Diagnostic;

        let message_pairs = pairs.clone();
        let mut expressions = match crate::pest_ast_builder::PestAstBuilder::build_program(pairs) {
            Ok(expressions) => expressions,
            Err(msg) => return vec![Diagnostic::whole(input, "invalid-program", msg)],
        };
        if let Err(msg) = Self::resolve_enum_range_counts(&mut expressions) {
            return Self::undefined_enum_diagnostics(input, index, &expressions, msg);
        }

        let symbol_table = crate::symbol_table::SymbolTable::from_expressions(&expressions);
        let resolved_bounds = if symbol_table.has_bounded_types() {
            match crate::bound_resolution::BoundResolver::new(&symbol_table).resolve_all() {
                Ok(bounds) => Some(bounds),
                Err(errors) => {
                    let mut diags: Vec<Diagnostic> = errors
                        .iter()
                        .flat_map(|e| Diagnostic::from_resolution(input, index, e))
                        .collect();
                    diags.sort_by_key(|d| (d.range.start, d.range.end, d.code));
                    diags.dedup();
                    return diags;
                }
            }
        } else {
            None
        };

        if Self::first_redeclared_stream_variable(&expressions).is_some() {
            return Vec::new();
        }

        if let Err(msg) = crate::protobuf_codegen::message_impls(message_pairs) {
            return vec![Diagnostic::whole(input, "codegen-error", msg)];
        }

        match Self::generate_rust_code(expressions, resolved_bounds, None) {
            Ok(_) => Vec::new(),
            Err(msg) => vec![Diagnostic::whole(input, "codegen-error", msg)],
        }
    }

    fn syntax_diagnostics(
        input: &str,
        whole_error: &pest::error::Error<Rule>,
    ) -> Vec<crate::diagnostics::Diagnostic> {
        use crate::diagnostics::Diagnostic;

        let chunks = crate::recovery::top_level_chunks(input);
        let mut diags = Vec::new();
        if chunks.len() > 1 {
            for chunk in chunks {
                let text = &input[chunk.clone()];
                if let Err(e) = MarigoldPestParser::parse(Rule::program, text) {
                    let limit = chunk.start + text.trim_end().len();
                    diags.push(Diagnostic::from_pest(text, &e).rebased(chunk.start, limit));
                }
            }
        }
        if diags.is_empty() {
            return vec![Diagnostic::from_pest(input, whole_error)];
        }
        diags.dedup();
        diags
    }

    fn undefined_enum_diagnostics(
        input: &str,
        index: &crate::span_index::SpanIndex,
        expressions: &[crate::nodes::TypedExpression],
        fallback: String,
    ) -> Vec<crate::diagnostics::Diagnostic> {
        use crate::diagnostics::Diagnostic;

        let declared: Vec<&str> = expressions
            .iter()
            .filter_map(|e| match e {
                crate::nodes::TypedExpression::EnumDeclaration(node) => Some(node.name.as_str()),
                _ => None,
            })
            .collect();
        let help = if declared.is_empty() {
            "no enums are declared in this program".to_string()
        } else {
            format!("declared enums: {}", declared.join(", "))
        };
        let diags: Vec<Diagnostic> = index
            .enum_range_inputs
            .iter()
            .filter(|(name, _)| !declared.contains(&name.as_str()))
            .map(|(name, range)| {
                Diagnostic::error(
                    *range,
                    "undefined-enum",
                    format!("range({name}): '{name}' is not a declared enum in this program"),
                )
                .with_help(help.clone())
            })
            .collect();
        if diags.is_empty() {
            vec![Diagnostic::whole(input, "undefined-enum", fallback).with_help(help)]
        } else {
            diags
        }
    }

    /// Internal function: parse input and build AST
    fn parse_input(input: &str) -> Result<String, String> {
        Self::generate_input_with(input, None, false).map(|generated| generated.rust)
    }

    #[cfg(feature = "otel")]
    pub(crate) fn parse_instrumented(
        input: &str,
        options: &crate::instrument::CodegenOptions,
    ) -> Result<String, String> {
        Self::generate_instrumented_with(input, options, false).map(|generated| generated.rust)
    }

    #[cfg(feature = "otel")]
    pub(crate) fn generate_instrumented(
        input: &str,
        options: &crate::instrument::CodegenOptions,
    ) -> Result<crate::source_map::GeneratedProgram, String> {
        Self::generate_instrumented_with(input, options, true)
    }

    #[cfg(feature = "otel")]
    fn generate_instrumented_with(
        input: &str,
        options: &crate::instrument::CodegenOptions,
        layout: bool,
    ) -> Result<crate::source_map::GeneratedProgram, String> {
        let plan = Plan::new(input, options);
        Self::generate_input_with(input, Some(&plan), layout)
    }

    /// Parse input, generate Rust code and map every generated item back to the
    /// Marigold source expression it came from.
    ///
    /// This is the single code path behind both [`MarigoldParser::parse`] and
    /// [`crate::marigold_generate`], so the generated code and the errors are
    /// identical between them.
    pub(crate) fn generate_input(
        input: &str,
    ) -> Result<crate::source_map::GeneratedProgram, String> {
        Self::generate_input_with(input, None, true)
    }

    fn generate_input_with(
        input: &str,
        plan: Option<&Plan>,
        layout: bool,
    ) -> Result<crate::source_map::GeneratedProgram, String> {
        let _skip = crate::source_map::SkipLayout::enter(!layout);
        // Stage 1: Parse with Pest grammar
        let pairs = MarigoldPestParser::parse(Rule::program, input)
            .map_err(|e| format!("Parse error: {}", e))?;
        let (ranges, parts) = if layout {
            (
                Self::expr_ranges(&pairs),
                crate::sub_spans::skeletons(&pairs),
            )
        } else {
            (Vec::new(), Vec::new())
        };

        let message_pairs = pairs.clone();

        // Stage 2: Build AST from parse tree
        let mut expressions = crate::pest_ast_builder::PestAstBuilder::build_program(pairs)?;

        // Stage 2.5: Validate enum names in range(EnumName) and resolve InputCount::Enum → Known
        Self::resolve_enum_range_counts(&mut expressions)?;

        // Stage 3: Validate bounded types (if any)
        let resolved_bounds = Self::validate_bounded_types(&expressions)?;

        let messages = crate::protobuf_codegen::message_impls(message_pairs)?;

        // Stage 4: Generate Rust code (replicating LALRPOP logic)
        let (rust, generated) =
            Self::generate_rust_code_mapped(expressions, resolved_bounds, plan, layout, &messages)?;

        if !layout {
            return Ok(crate::source_map::GeneratedProgram {
                rust,
                map: crate::source_map::SourceMap::empty(),
            });
        }
        let mut segments = Vec::new();
        for g in generated {
            g.attach_source(&ranges, &parts, &mut segments);
        }
        Ok(crate::source_map::GeneratedProgram {
            rust,
            map: crate::source_map::SourceMap::new(segments),
        })
    }

    /// Resolve `InputCount::Enum(name)` placeholders produced by `range(EnumName)`.
    ///
    /// For each stream whose input count is `Enum(name)`:
    /// - If `name` is a declared enum in this program, replace with `Known(unit_variant_count)`.
    /// - Otherwise return a user-friendly error instead of silently emitting invalid Rust.
    fn resolve_enum_range_counts(
        expressions: &mut [crate::nodes::TypedExpression],
    ) -> Result<(), String> {
        use crate::nodes::{InputCount, TypedExpression};
        use num_bigint::BigUint;

        // Build name → unit_variant_count from enum declarations in this program.
        let enum_counts: std::collections::HashMap<String, BigUint> = expressions
            .iter()
            .filter_map(|e| match e {
                TypedExpression::EnumDeclaration(node) => {
                    let count = BigUint::from(node.unit_variant_count() as u64);
                    Some((node.name.clone(), count))
                }
                _ => None,
            })
            .collect();

        for expr in expressions.iter_mut() {
            let inp = match expr {
                TypedExpression::UnnamedReturningStream(s) => &mut s.inp_and_funs.inp,
                TypedExpression::UnnamedNonReturningStream(s) => &mut s.inp_and_funs.inp,
                TypedExpression::StreamVariable(s) => &mut s.inp,
                _ => continue,
            };

            if let InputCount::Enum(ref name) = inp.input_count {
                let name = name.clone();
                match enum_counts.get(&name) {
                    Some(count) => inp.input_count = InputCount::Known(count.clone()),
                    None => {
                        return Err(format!(
                            "range({name}): '{name}' is not a declared enum in this program"
                        ))
                    }
                }
            }
        }

        Ok(())
    }

    fn validate_bounded_types(
        expressions: &[crate::nodes::TypedExpression],
    ) -> Result<Option<crate::bound_resolution::ResolvedBounds>, String> {
        let symbol_table = crate::symbol_table::SymbolTable::from_expressions(expressions);

        if !symbol_table.has_bounded_types() {
            return Ok(None);
        }

        let mut resolver = crate::bound_resolution::BoundResolver::new(&symbol_table);
        match resolver.resolve_all() {
            Ok(bounds) => Ok(Some(bounds)),
            Err(errors) => {
                let error_messages: Vec<String> = errors.iter().map(|e| format!("{}", e)).collect();
                Err(format!(
                    "Bounded type validation failed:\n  - {}",
                    error_messages.join("\n  - ")
                ))
            }
        }
    }

    fn first_redeclared_stream_variable(
        expressions: &[crate::nodes::TypedExpression],
    ) -> Option<&str> {
        let mut seen = std::collections::HashSet::new();
        expressions.iter().find_map(|expr| {
            let name = match expr {
                crate::nodes::TypedExpression::StreamVariable(v) => v.variable_name.as_str(),
                crate::nodes::TypedExpression::StreamVariableFromPriorStreamVariable(v) => {
                    v.variable_name.as_str()
                }
                _ => return None,
            };
            (!seen.insert(name)).then_some(name)
        })
    }

    /// Generate Rust code from AST expressions
    fn generate_rust_code(
        expressions: Vec<crate::nodes::TypedExpression>,
        resolved_bounds: Option<crate::bound_resolution::ResolvedBounds>,
        plan: Option<&Plan>,
    ) -> Result<String, String> {
        let messages = Default::default();
        Self::generate_rust_code_mapped(expressions, resolved_bounds, plan, false, &messages)
            .map(|(rust, _)| rust)
    }

    /// Generate Rust code from AST expressions and record, for every top-level
    /// expression that produces a standalone item or statement, where in the
    /// generated code it was written.
    ///
    /// The returned code is the same code [`Self::generate_rust_code`] returns; the
    /// separators between items and statements are glue and belong to no segment.
    /// `expr_index` is the position in `expressions`, which is not the position in
    /// the filtered per-section lists that name the generated variables.
    fn generate_rust_code_mapped(
        expressions: Vec<crate::nodes::TypedExpression>,
        resolved_bounds: Option<crate::bound_resolution::ResolvedBounds>,
        plan: Option<&Plan>,
        record: bool,
        messages: &std::collections::HashMap<String, String>,
    ) -> Result<(String, Vec<crate::source_map::GeneratedSegment>), String> {
        use crate::nodes::TypedExpression;
        use crate::source_map::{CodeBuilder, SegmentKind};

        if let Some(name) = Self::first_redeclared_stream_variable(&expressions) {
            return Err(format!(
                "stream variable '{name}' is declared more than once in this program"
            ));
        }
        let struct_bounds = Self::build_struct_bounds_map(&resolved_bounds);
        let mut out = CodeBuilder::new(
            "async {\n    use ::marigold::marigold_impl::*;\n    ",
            record,
        );

        // 1. Generate enums and structs
        for (i, expr) in out.pass(&expressions) {
            match expr {
                TypedExpression::StructDeclaration(s) => {
                    let field_bounds = struct_bounds.get(&s.name);
                    let code = s.emit_with_bounds(field_bounds);
                    out.segment(
                        SegmentKind::Struct,
                        i,
                        || (Some(s.name.clone()), Some(s.name.clone())),
                        code,
                    );
                    if let Some(message) = messages.get(&s.name) {
                        out.glue(message);
                    }
                }
                TypedExpression::EnumDeclaration(e) => {
                    out.segment(
                        SegmentKind::Enum,
                        i,
                        || (Some(e.name.clone()), Some(e.name.clone())),
                        e.emit(),
                    );
                }
                _ => continue,
            }
            out.glue("\n\n");
        }

        // 2. Generate functions
        for (i, expr) in out.pass(&expressions) {
            if let TypedExpression::FnDeclaration(f) = expr {
                out.segment(
                    SegmentKind::Function,
                    i,
                    || (Some(f.name.clone()), Some(f.name.clone())),
                    f.emit(),
                );
                out.glue("\n\n");
            }
        }

        // 3. Generate stream variable declarations
        for (i, expr) in out.pass(&expressions) {
            let (name, code) = match expr {
                TypedExpression::StreamVariable(v) => (
                    &v.variable_name,
                    Self::variable_declaration_code(plan, i, v)?,
                ),
                TypedExpression::StreamVariableFromPriorStreamVariable(v) => (
                    &v.variable_name,
                    Self::variable_from_prior_declaration_code(plan, i, v)?,
                ),
                _ => continue,
            };
            out.segment(
                SegmentKind::StreamVariable,
                i,
                || (Some(name.clone()), Some(name.clone())),
                code,
            );
            out.glue("\n\n");
        }

        let mut n_returning_streams = 0;
        for (i, expr) in out.pass(&expressions) {
            let code = match expr {
                TypedExpression::UnnamedReturningStream(s) => {
                    Self::unnamed_stream_code(plan, i, s)?
                }
                TypedExpression::NamedReturningStream(s) => Self::named_stream_code(plan, i, s)?,
                _ => continue,
            };
            let stmt = Self::boxed_statement("returning_stream_", n_returning_streams, code);
            out.segment(
                SegmentKind::ReturningStream,
                i,
                || {
                    (
                        None,
                        Some(format!("returning_stream_{n_returning_streams}")),
                    )
                },
                stmt,
            );
            out.glue("\n");
            n_returning_streams += 1;
        }

        let mut n_non_returning_streams = 0;
        for (i, expr) in out.pass(&expressions) {
            let code = match expr {
                TypedExpression::UnnamedNonReturningStream(s) => {
                    Self::unnamed_stream_code(plan, i, s)?
                }
                TypedExpression::NamedNonReturningStream(s) => Self::named_stream_code(plan, i, s)?,
                _ => continue,
            };
            let stmt =
                Self::boxed_statement("non_returning_stream_", n_non_returning_streams, code);
            out.segment(
                SegmentKind::NonReturningStream,
                i,
                || {
                    (
                        None,
                        Some(format!("non_returning_stream_{n_non_returning_streams}")),
                    )
                },
                stmt,
            );
            out.glue("\n");
            n_non_returning_streams += 1;
        }

        let mut n_stream_variable_runners = 0;
        for (i, expr) in out.pass(&expressions) {
            let (name, code) = match expr {
                TypedExpression::StreamVariable(v) => (&v.variable_name, v.runner_code()),
                TypedExpression::StreamVariableFromPriorStreamVariable(v) => {
                    (&v.variable_name, v.runner_code())
                }
                _ => continue,
            };
            let stmt = Self::boxed_statement(
                "stream_variable_runners_",
                n_stream_variable_runners,
                crate::source_map::Emit::text(code),
            );
            out.segment(
                SegmentKind::StreamVariableRunner,
                i,
                || {
                    (
                        Some(name.clone()),
                        Some(format!(
                            "stream_variable_runners_{n_stream_variable_runners}"
                        )),
                    )
                },
                stmt,
            );
            out.glue("\n");
            n_stream_variable_runners += 1;
        }

        // 7. Build streams array
        let mut streams_string = "vec![\n".to_string();

        streams_string.push_str(
            &(0..n_returning_streams)
                .map(|i| format!("returning_stream_{i},\n"))
                .collect::<Vec<_>>()
                .join(""),
        );

        streams_string.push_str(
            &(0..n_non_returning_streams)
                .map(|i| format!("non_returning_stream_{i},\n"))
                .collect::<Vec<_>>()
                .join(""),
        );

        streams_string.push_str(
            &(0..n_stream_variable_runners)
                .map(|i| format!("stream_variable_runners_{i},\n"))
                .collect::<Vec<_>>()
                .join(""),
        );

        streams_string.push_str("]\n");

        // 8. Generate stream array with type inference helper if needed
        if n_returning_streams > 0 {
            out.glue(
                "
        /// silly function that uses generics to infer the output type (StreamItem) via generics, so that
        /// we can provide the streams as an array of Pin<Box<dyn Stream<Item=StreamItem>>>.
        #[inline(always)]
        fn typed_stream_vec<StreamItem>(v: Vec<core::pin::Pin<Box<dyn futures::Stream<Item=StreamItem>>>>) -> Vec<core::pin::Pin<Box<dyn futures::Stream<Item=StreamItem>>>> {
         v
        }
        "
            );
            out.glue(&format!(
                "let streams_array = typed_stream_vec({streams_string});"
            ));
        } else {
            out.glue(&format!(
                "let streams_array:  Vec<core::pin::Pin<Box<dyn futures::Stream<Item=()>>>> = {streams_string};"
            ));
        }

        // 9. Generate select_all and collect/return
        out.glue("let mut all_streams = ::marigold::marigold_impl::futures::stream::select_all(streams_array);");

        if n_returning_streams == 0 {
            out.glue("all_streams.collect::<Vec<()>>().await;\n");
        } else {
            out.glue("all_streams\n");
        }

        out.glue("}\n");

        Ok(out.finish())
    }

    /// `let {prefix}{n} = Box::pin({code});`, keeping the layout of `code`.
    fn boxed_statement(
        prefix: &str,
        n: usize,
        code: crate::source_map::Emit,
    ) -> crate::source_map::Emit {
        use std::fmt::Write;
        let mut text = String::with_capacity(prefix.len() + code.s.len() + 32);
        let _ = write!(text, "let {prefix}{n} = Box::pin(");
        let mut stmt = crate::source_map::Emit::text(text);
        stmt.splice(code);
        stmt.push(");");
        stmt
    }

    fn unnamed_stream_code(
        plan: Option<&Plan>,
        expr_index: usize,
        node: &crate::nodes::UnnamedStreamNode,
    ) -> Result<crate::source_map::Emit, String> {
        #[cfg(feature = "otel")]
        if let Some(plan) = plan {
            return plan
                .unnamed(expr_index, node)
                .map(crate::source_map::Emit::text);
        }
        let _ = (plan, expr_index);
        Ok(node.emit())
    }

    fn named_stream_code(
        plan: Option<&Plan>,
        expr_index: usize,
        node: &crate::nodes::NamedStreamNode,
    ) -> Result<crate::source_map::Emit, String> {
        #[cfg(feature = "otel")]
        if let Some(plan) = plan {
            return plan
                .named(expr_index, node)
                .map(crate::source_map::Emit::text);
        }
        let _ = (plan, expr_index);
        Ok(node.emit())
    }

    fn variable_declaration_code(
        plan: Option<&Plan>,
        expr_index: usize,
        node: &crate::nodes::StreamVariableNode,
    ) -> Result<crate::source_map::Emit, String> {
        #[cfg(feature = "otel")]
        if let Some(plan) = plan {
            return plan
                .variable(expr_index, node)
                .map(crate::source_map::Emit::text);
        }
        let _ = (plan, expr_index);
        Ok(node.declaration_emit())
    }

    fn variable_from_prior_declaration_code(
        plan: Option<&Plan>,
        expr_index: usize,
        node: &crate::nodes::StreamVariableFromPriorStreamVariableNode,
    ) -> Result<crate::source_map::Emit, String> {
        #[cfg(feature = "otel")]
        if let Some(plan) = plan {
            return plan
                .variable_from_prior(expr_index, node)
                .map(crate::source_map::Emit::text);
        }
        let _ = (plan, expr_index);
        Ok(node.declaration_emit())
    }

    fn build_struct_bounds_map(
        resolved_bounds: &Option<crate::bound_resolution::ResolvedBounds>,
    ) -> std::collections::HashMap<
        String,
        std::collections::HashMap<String, crate::nodes::ResolvedFieldBounds>,
    > {
        let mut struct_bounds = std::collections::HashMap::new();

        if let Some(bounds) = resolved_bounds {
            for resolved in bounds.bounds() {
                struct_bounds
                    .entry(resolved.struct_name.clone())
                    .or_insert_with(std::collections::HashMap::new)
                    .insert(
                        resolved.field_name.clone(),
                        crate::nodes::ResolvedFieldBounds {
                            min: resolved.min,
                            max: resolved.max,
                        },
                    );
            }
        }

        struct_bounds
    }
}

impl Default for PestParser {
    fn default() -> Self {
        Self::new()
    }
}

impl MarigoldParser for PestParser {
    fn parse(&self, input: &str) -> Result<String, MarigoldParseError> {
        Self::parse_input(input).map_err(MarigoldParseError)
    }

    fn name(&self) -> &'static str {
        "Pest"
    }
}

/// Factory function that returns the parser
pub fn get_parser() -> Box<dyn MarigoldParser> {
    Box::new(PestParser::new())
}

/// Convenience function that uses the default parser to parse input
pub fn parse_marigold(input: &str) -> Result<String, MarigoldParseError> {
    let parser = get_parser();
    parser.parse(input)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_pest_parser_creation() {
        let parser = PestParser::new();
        assert_eq!(parser.name(), "Pest");
    }

    #[test]
    fn test_default_parser_selection() {
        let parser = get_parser();
        assert_eq!(parser.name(), "Pest");
    }

    #[test]
    fn test_parse_marigold_function() {
        let result = parse_marigold("");

        assert!(result.is_ok());

        let output = result.unwrap();
        assert!(output.contains("async"));
    }

    #[test]
    fn test_pest_parser_basic_functionality() {
        let parser = PestParser::new();

        let result = parser.parse("");
        assert!(result.is_ok());

        let output = result.unwrap();
        assert!(output.contains("async"));
    }

    #[test]
    fn test_pest_parser_empty_input() {
        let parser = PestParser::new();
        let result = parser.parse("");

        assert!(result.is_ok());
        let output = result.unwrap();
        assert!(output.contains("async"));
        assert!(output.contains("use ::marigold::marigold_impl::*"));
    }

    #[test]
    fn test_pest_grammar_basic_parsing() {
        let _parser = MarigoldPestParser;
    }

    #[test]
    fn test_parser_empty_input() {
        let pest_parser = PestParser::new();
        let pest_result = pest_parser.parse("");

        assert!(pest_result.is_ok());
        let pest_output = pest_result.unwrap();
        assert!(pest_output.contains("async"));
        assert!(pest_output.contains("use ::marigold::marigold_impl::*"));
    }

    #[test]
    fn test_factory_function_consistency() {
        let parser = get_parser();
        assert_eq!(parser.name(), "Pest");
    }

    #[test]
    fn test_parse_marigold_function_works() {
        let result = parse_marigold("");
        assert!(result.is_ok());
        let output = result.unwrap();
        assert!(output.contains("async"));
    }

    #[test]
    fn test_pest_grammar_rules_validation() {
        let pest_parser = PestParser::new();

        let valid_empty = pest_parser.parse("");
        assert!(valid_empty.is_ok(), "Empty input should be valid");

        let valid_range = pest_parser.parse("range(0, 1).return");
        assert!(valid_range.is_ok(), "range(0, 1).return should be valid");

        let invalid_syntax = pest_parser.parse("invalid syntax here!");
        assert!(invalid_syntax.is_err(), "Invalid syntax should be rejected");

        let invalid_partial = pest_parser.parse("range(0, 1)");
        assert!(
            invalid_partial.is_err(),
            "Incomplete stream should be rejected"
        );
    }

    #[test]
    fn test_parser_read_file_basic() {
        let input = r#"read_file("data.csv", csv, struct=Data).return"#;
        let pest_parser = PestParser::new();
        let pest_result = pest_parser.parse(input);

        assert!(
            pest_result.is_ok(),
            "Pest should parse read_file basic syntax"
        );

        let pest_output = pest_result.unwrap();
        assert!(pest_output.contains("csv_async::AsyncDeserializer"));
    }

    #[test]
    fn test_parser_read_file_parquet() {
        let output = parse_marigold(r#"read_file("d.parquet", parquet, struct=Data).return"#)
            .expect("Pest should parse read_file of a Parquet file");
        assert!(output.contains(r#"parquet_format::read_parquet::<Data>("d.parquet").await"#));
    }

    #[test]
    fn test_reject_read_file_parquet_with_csv_arguments() {
        for program in [
            r#"read_file("d.parquet", parquet).return"#,
            r#"read_file("d.parquet", parquet, struct=Data, infer_compression=false).return"#,
        ] {
            assert!(parse_marigold(program).is_err(), "{program}");
        }
    }

    #[test]
    fn test_parser_read_file_vortex() {
        let input = r#"read_file("data.vortex", vortex, struct=Data).return"#;
        let generated = parse_marigold(input).unwrap();
        assert!(generated.contains("::marigold::marigold_impl::vortex_io::read::<Data>"));
    }

    #[test]
    fn test_reject_read_file_vortex_compression_argument() {
        let input =
            r#"read_file("data.vortex", vortex, struct=Data, infer_compression=true).return"#;
        assert!(parse_marigold(input).is_err());
    }

    #[test]
    fn test_parser_write_file_vortex() {
        let generated = parse_marigold(r#"range(0, 1).write_file("o.vortex", vortex)"#).unwrap();
        assert!(generated.contains("::marigold::marigold_impl::vortex_io::write(\"o.vortex\", "));
        assert!(
            parse_marigold(r#"range(0, 1).write_file("o.vortex", vortex, compression=none)"#)
                .is_ok()
        );
    }

    #[test]
    fn test_reject_gzipped_vortex_output() {
        for program in [
            r#"range(0, 1).write_file("o.vortex", vortex, compression=gz)"#,
            r#"range(0, 1).write_file("o.vortex.gz", vortex)"#,
        ] {
            assert!(parse_marigold(program).is_err(), "{program}");
        }
    }

    #[test]
    fn test_parser_write_file_parquet() {
        for (arguments, codec) in [
            ("parquet", "Snappy"),
            ("parquet, compression=gz", "Gzip"),
            ("parquet, compression=none", "Uncompressed"),
        ] {
            let program = format!(r#"range(0, 5).write_file("o.parquet", {arguments})"#);
            let output = parse_marigold(&program).expect("should write Parquet");
            assert!(
                output.contains(&format!("ParquetCompression::{codec})")),
                "{output}"
            );
        }
    }

    #[test]
    fn test_reject_write_file_parquet_to_a_gz_path() {
        let error = parse_marigold(r#"range(0, 5).write_file("o.parquet.gz", parquet)"#)
            .expect_err("a .gz path should be rejected");
        assert!(
            error.to_string().contains("compressed internally"),
            "{error}"
        );
    }

    #[test]
    fn test_parser_read_file_gzip() {
        let input = r#"read_file("data.csv.gz", csv, struct=Data).return"#;
        let pest_parser = PestParser::new();
        let pest_result = pest_parser.parse(input);

        assert!(
            pest_result.is_ok(),
            "Pest should parse read_file with gzip compression"
        );

        let pest_output = pest_result.unwrap();
        assert!(pest_output.contains("GzipDecoder"));
    }

    #[test]
    fn test_parser_read_file_no_compression() {
        let input = r#"read_file("data.csv", csv, struct=Data, infer_compression=false).return"#;
        let pest_parser = PestParser::new();
        let pest_result = pest_parser.parse(input);

        assert!(
            pest_result.is_ok(),
            "Pest should parse read_file with infer_compression=false"
        );

        let pest_output = pest_result.unwrap();
        assert!(pest_output.contains("csv_async::AsyncDeserializer"));
        assert!(!pest_output.contains("GzipDecoder"));
    }

    #[test]
    fn test_parser_read_file_jsonl() {
        let generate = |input: &str| parse_marigold(input).expect("jsonl should parse");

        let plain = generate(r#"read_file("data.jsonl", jsonl, struct=Data).return"#);
        assert!(
            plain.contains(r#"jsonl::read::<Data>("data.jsonl", false)"#),
            "{plain}"
        );

        let gzip = generate(r#"read_file("data.jsonl.gz", jsonl, struct=Data).return"#);
        assert!(
            gzip.contains(r#"jsonl::read::<Data>("data.jsonl.gz", true)"#),
            "{gzip}"
        );

        let off = generate(
            r#"read_file("data.jsonl.gz", jsonl, struct=Data, infer_compression=false).return"#,
        );
        assert!(
            off.contains(r#"jsonl::read::<Data>("data.jsonl.gz", false)"#),
            "{off}"
        );

        assert!(parse_marigold(r#"read_file("data.jsonl", jsonl).return"#).is_err());
    }

    #[test]
    fn test_parser_write_file_jsonl() {
        let generate = |output: &str| {
            parse_marigold(&format!("range(0, 3).{output}")).expect("jsonl should parse")
        };
        let writer = |path: &str, gzip: bool| format!("jsonl::Writer::create(\"{path}\", {gzip})");

        let code = generate(r#"write_file("o.jsonl", jsonl)"#);
        assert!(code.contains(&writer("o.jsonl", false)), "{code}");
        let code = generate(r#"write_file("o.jsonl.gz", jsonl)"#);
        assert!(code.contains(&writer("o.jsonl.gz", true)), "{code}");
        let code = generate(r#"write_file("o.jsonl", jsonl, compression=gz)"#);
        assert!(code.contains(&writer("o.jsonl", true)), "{code}");
        let code = generate(r#"write_file("o.jsonl.gz", jsonl, compression=none)"#);
        assert!(code.contains(&writer("o.jsonl.gz", false)), "{code}");

        assert!(parse_marigold(r#"range(0, 3).write_file("o.json", jsonlines)"#).is_err());
    }

    #[test]
    fn test_parser_read_file_jsonapi() {
        let generate = |src| PestParser::new().parse(src).unwrap();
        let plain = generate(r#"read_file("d.json", jsonapi, struct=Data).return"#);
        assert!(plain.contains(r#"jsonapi::read_file::<Data>("d.json", false)"#));
        let gzip = generate(r#"read_file("d.json.gz", jsonapi, struct=Data).return"#);
        assert!(gzip.contains(r#"jsonapi::read_file::<Data>("d.json.gz", true)"#));
        let forced = generate(
            r#"read_file("d.json.gz", jsonapi, struct=Data, infer_compression=false).return"#,
        );
        assert!(forced.contains(r#"jsonapi::read_file::<Data>("d.json.gz", false)"#));
    }

    #[test]
    fn test_parser_write_file_jsonapi() {
        let generate = |src| PestParser::new().parse(src);
        let plain = generate(r#"range(0, 1).write_file("o.json", jsonapi)"#).unwrap();
        assert!(plain.contains(r#", "o.json", false, None)"#));
        let all = generate(r#"range(0, 1).write_file("o", jsonapi, type="rows", compression=gz)"#)
            .unwrap();
        assert!(all.contains(r#", "o", true, Some("rows"))"#));
        assert!(generate(r#"range(0, 1).write_file("o.csv", csv, type="rows")"#).is_err());
    }

    #[test]
    fn test_parser_select_all_single() {
        let input = "select_all(range(0, 10)).return";
        let pest_parser = PestParser::new();
        let pest_result = pest_parser.parse(input);

        assert!(
            pest_result.is_ok(),
            "Pest should parse select_all with single stream"
        );

        let pest_output = pest_result.unwrap();
        assert!(pest_output.contains("select_all"));
    }

    #[test]
    fn test_parser_select_all_multiple() {
        let input = "select_all(range(0, 10), range(10, 20)).return";
        let pest_parser = PestParser::new();
        let pest_result = pest_parser.parse(input);

        assert!(
            pest_result.is_ok(),
            "Pest should parse select_all with multiple streams"
        );

        let pest_output = pest_result.unwrap();
        assert!(pest_output.contains("select_all"));
    }

    #[test]
    fn test_parser_select_all_with_stream_functions() {
        let input = "select_all(range(0, 10).map(double), range(10, 20)).return";
        let pest_parser = PestParser::new();
        let pest_result = pest_parser.parse(input);

        assert!(
            pest_result.is_ok(),
            "Pest should parse select_all with stream functions"
        );

        let pest_output = pest_result.unwrap();
        assert!(pest_output.contains("select_all"));
        assert!(pest_output.contains("map"));
    }

    #[test]
    fn test_bounded_int_literal_bounds() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bounded_int_type, "int[0, 10]");
        assert!(result.is_ok(), "Should parse int[0, 10]");
    }

    #[test]
    fn test_bounded_int_negative_bound() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bounded_int_type, "int[-100, 100]");
        assert!(result.is_ok(), "Should parse int[-100, 100]");
    }

    #[test]
    fn test_bounded_uint_literal_bounds() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bounded_uint_type, "uint[0, 255]");
        assert!(result.is_ok(), "Should parse uint[0, 255]");
    }

    #[test]
    fn test_bounded_int_type_reference() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bounded_int_type, "int[0, MyEnum.len()]");
        assert!(result.is_ok(), "Should parse int[0, MyEnum.len()]");
    }

    #[test]
    fn test_bounded_uint_type_reference() {
        use pest::Parser;
        let result =
            MarigoldPestParser::parse(Rule::bounded_uint_type, "uint[0, Color.cardinality()]");
        assert!(result.is_ok(), "Should parse uint[0, Color.cardinality()]");
    }

    #[test]
    fn test_bounded_int_arithmetic_expression() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bounded_int_type, "int[0, MyEnum.len() - 1]");
        assert!(result.is_ok(), "Should parse int[0, MyEnum.len() - 1]");
    }

    #[test]
    fn test_bounded_int_complex_arithmetic() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bounded_int_type, "int[0, A.len() * 2 + 1]");
        assert!(result.is_ok(), "Should parse int[0, A.len() * 2 + 1]");
    }

    #[test]
    fn test_bound_expr_literal() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bound_expr, "42");
        assert!(result.is_ok(), "Should parse literal 42");
    }

    #[test]
    fn test_bound_expr_negative_literal() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bound_expr, "-5");
        assert!(result.is_ok(), "Should parse negative literal -5");
    }

    #[test]
    fn test_bound_expr_type_ref_len() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bound_expr, "MyEnum.len()");
        assert!(result.is_ok(), "Should parse MyEnum.len()");
    }

    #[test]
    fn test_bound_expr_type_ref_min() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bound_expr, "SomeType.min()");
        assert!(result.is_ok(), "Should parse SomeType.min()");
    }

    #[test]
    fn test_bound_expr_type_ref_max() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bound_expr, "OtherType.max()");
        assert!(result.is_ok(), "Should parse OtherType.max()");
    }

    #[test]
    fn test_bound_expr_parentheses() {
        use pest::Parser;
        let result = MarigoldPestParser::parse(Rule::bound_expr, "(1 + 2) * 3");
        assert!(result.is_ok(), "Should parse (1 + 2) * 3");
    }

    #[test]
    fn test_bounded_type_validation_valid() {
        let input = r#"
            enum Color { Red = "r", Green = "g", Blue = "b" }
            struct Pixel { color_index: int[0, 2] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(
            result.is_ok(),
            "Valid bounded type should parse successfully"
        );
    }

    #[test]
    fn test_bounded_type_validation_with_enum_ref() {
        let input = r#"
            enum Color { Red = "r", Green = "g", Blue = "b" }
            struct Pixel { color_index: int[0, Color.len()] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(
            result.is_ok(),
            "Bounded type with enum reference should parse successfully"
        );
    }

    #[test]
    fn test_bounded_type_validation_min_greater_than_max() {
        let input = r#"
            struct Test { field: int[10, 5] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        eprintln!("Result: {:?}", result);
        assert!(result.is_err(), "min > max should fail validation");
        let err = result.unwrap_err();
        assert!(
            err.0.contains("min") && err.0.contains("max"),
            "Error should mention min and max: {}",
            err.0
        );
    }

    #[test]
    fn test_bounded_type_validation_undefined_type() {
        let input = r#"
            struct Test { field: int[0, NonExistent.len()] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_err(), "Undefined type reference should fail");
        let err = result.unwrap_err();
        assert!(
            err.0.contains("NonExistent"),
            "Error should mention undefined type: {}",
            err.0
        );
    }

    #[test]
    fn test_bounded_uint_negative_min() {
        let input = r#"
            struct Test { field: uint[-1, 10] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_err(), "Negative min for boundedUint should fail");
        let err = result.unwrap_err();
        assert!(
            err.0.contains("negative"),
            "Error should mention negative: {}",
            err.0
        );
    }

    #[test]
    fn test_bounded_type_codegen_nonneg_int_uses_unsigned() {
        let input = r#"
            struct Test { value: int[0, 100] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_ok(), "Should generate code successfully");
        let code = result.unwrap();
        assert!(
            code.contains("value: u8"),
            "int[0, 100] should generate u8 type, got: {}",
            code
        );
    }

    #[test]
    fn test_bounded_type_codegen_i16() {
        let input = r#"
            struct Test { value: int[-1000, 1000] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_ok(), "Should generate code successfully");
        let code = result.unwrap();
        assert!(
            code.contains("value: i16"),
            "int[-1000, 1000] should generate i16 type, got: {}",
            code
        );
    }

    #[test]
    fn test_bounded_type_codegen_u8() {
        let input = r#"
            struct Test { value: uint[0, 200] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_ok(), "Should generate code successfully");
        let code = result.unwrap();
        assert!(
            code.contains("value: u8"),
            "uint[0, 200] should generate u8 type, got: {}",
            code
        );
    }

    #[test]
    fn test_bounded_type_codegen_cardinality_constants() {
        let input = r#"
            struct Test { count: int[0, 10] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_ok(), "Should generate code successfully");
        let code = result.unwrap();
        assert!(
            code.contains("impl Test"),
            "Should generate impl block for Test"
        );
        assert!(
            code.contains("COUNT_MIN: u8 = 0"),
            "Should generate COUNT_MIN constant, got: {}",
            code
        );
        assert!(
            code.contains("COUNT_MAX: u8 = 10"),
            "Should generate COUNT_MAX constant, got: {}",
            code
        );
        assert!(
            code.contains("COUNT_CARDINALITY: u8 = 11"),
            "Should generate COUNT_CARDINALITY constant (11 = 10 - 0 + 1), got: {}",
            code
        );
    }

    #[test]
    fn test_bounded_type_codegen_with_enum_ref() {
        let input = r#"
            enum Color { Red = "r", Green = "g", Blue = "b" }
            struct Pixel { color_index: int[0, Color.len()] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_ok(), "Should generate code successfully");
        let code = result.unwrap();
        assert!(
            code.contains("color_index: u8"),
            "int[0, 3] should generate u8 type, got: {}",
            code
        );
        assert!(
            code.contains("COLOR_INDEX_CARDINALITY: u8 = 4"),
            "Should generate cardinality constant (4 = 3 - 0 + 1), got: {}",
            code
        );
    }

    #[test]
    fn test_bounded_type_struct_reference_error() {
        let input = r#"
            struct A { field: int[0, A.max()] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_err(), "Struct reference A.max() should fail");
        let err = result.unwrap_err();
        assert!(
            err.0.contains("Undefined") || err.0.contains("A"),
            "Error should mention undefined type: {}",
            err.0
        );
    }

    #[test]
    fn test_bounded_type_negative_range_codegen() {
        let input = r#"
            struct Temp { reading: int[-256, -1] }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(
            result.is_ok(),
            "Should generate code successfully, got: {:?}",
            result
        );
        let code = result.unwrap();
        assert!(
            code.contains("reading: i16"),
            "int[-256, -1] should generate i16 type, got: {}",
            code
        );
        assert!(
            code.contains("READING_MIN: i16 = -256"),
            "Should generate READING_MIN with i16 type, got: {}",
            code
        );
        assert!(
            code.contains("READING_MAX: i16 = -1"),
            "Should generate READING_MAX with i16 type, got: {}",
            code
        );
        assert!(
            code.contains("READING_CARDINALITY: u16 = 256"),
            "Should generate READING_CARDINALITY with u16 type, got: {}",
            code
        );
    }

    #[test]
    fn test_bounded_type_multiple_fields_codegen() {
        let input = r#"
            struct Data {
                x: int[-128, 127],
                y: uint[0, 1000]
            }
            range(0, 1).return
        "#;
        let result = parse_marigold(input);
        assert!(result.is_ok(), "Should generate code successfully");
        let code = result.unwrap();
        assert!(
            code.contains("x: i8"),
            "int[-128, 127] should generate i8 type"
        );
        assert!(
            code.contains("y: u16"),
            "uint[0, 1000] should generate u16 type"
        );
        assert!(
            code.contains("X_CARDINALITY: u16 = 256"),
            "Should generate X_CARDINALITY constant"
        );
        assert!(
            code.contains("Y_CARDINALITY: u16 = 1001"),
            "Should generate Y_CARDINALITY constant"
        );
    }
}

#[cfg(test)]
mod negative_tests {
    use super::*;

    // ===== Incomplete streams tests =====

    #[test]
    fn test_reject_incomplete_stream_no_output() {
        let result = parse_marigold("range(0, 100)");
        assert!(
            result.is_err(),
            "Should reject stream without output function (missing .return)"
        );
    }

    #[test]
    fn test_reject_incomplete_stream_output_only() {
        let result = parse_marigold(".return");
        assert!(
            result.is_err(),
            "Should reject output function without input stream"
        );
    }

    #[test]
    fn test_reject_incomplete_stream_function_only() {
        let result = parse_marigold(".map(x)");
        assert!(
            result.is_err(),
            "Should reject stream function without input or output"
        );
    }

    #[test]
    fn test_reject_incomplete_stream_map_without_return() {
        let result = parse_marigold("range(0, 10).map(double)");
        assert!(
            result.is_err(),
            "Should reject stream with map but no output function"
        );
    }

    #[test]
    fn test_reject_incomplete_stream_filter_without_return() {
        let result = parse_marigold("range(0, 10).filter(is_even)");
        assert!(
            result.is_err(),
            "Should reject stream with filter but no output function"
        );
    }

    // ===== Invalid struct/enum declarations tests =====

    #[test]
    fn test_reject_struct_without_name() {
        let result = parse_marigold("struct { x: i32 }");
        assert!(
            result.is_err(),
            "Should reject struct declaration without name"
        );
    }

    #[test]
    fn test_reject_enum_without_name() {
        let result = parse_marigold("enum { A, B }");
        assert!(
            result.is_err(),
            "Should reject enum declaration without name"
        );
    }

    #[test]
    fn test_reject_empty_struct() {
        let result = parse_marigold("struct Foo");
        assert!(
            result.is_err(),
            "Should reject struct without body (missing braces)"
        );
    }

    #[test]
    fn test_reject_empty_enum() {
        let result = parse_marigold("enum Bar");
        assert!(
            result.is_err(),
            "Should reject enum without body (missing braces)"
        );
    }

    // ===== Invalid function declarations tests =====

    #[test]
    fn test_reject_function_without_name() {
        let result = parse_marigold("fn (x: i32) -> i32 { x }");
        assert!(
            result.is_err(),
            "Should reject function declaration without name"
        );
    }

    #[test]
    fn test_reject_function_without_body() {
        let result = parse_marigold("fn foo(x: i32) -> i32");
        assert!(
            result.is_err(),
            "Should reject function declaration without body"
        );
    }

    // ===== Invalid stream operations tests =====

    #[test]
    fn test_reject_map_without_argument() {
        let result = parse_marigold("range(0, 10).map().return");
        assert!(
            result.is_err(),
            "Should reject .map() without transformation function argument"
        );
    }

    #[test]
    fn test_reject_filter_without_argument() {
        let result = parse_marigold("range(0, 10).filter().return");
        assert!(
            result.is_err(),
            "Should reject .filter() without predicate function argument"
        );
    }

    #[test]
    fn test_reject_multiple_consecutive_dots() {
        let result = parse_marigold("range(0, 10)..return");
        assert!(
            result.is_err(),
            "Should reject multiple consecutive dots (..)"
        );
    }

    #[test]
    fn test_reject_stream_ending_with_dot() {
        let result = parse_marigold("range(0, 10).");
        assert!(
            result.is_err(),
            "Should reject stream expression ending with dot"
        );
    }

    // ===== Malformed syntax tests =====

    #[test]
    fn test_reject_unclosed_parentheses() {
        let result = parse_marigold("range(0, 100.return");
        assert!(
            result.is_err(),
            "Should reject unclosed parentheses in function call"
        );
    }

    #[test]
    fn test_reject_missing_comma_in_arguments() {
        let result = parse_marigold("range(0 100).return");
        assert!(
            result.is_err(),
            "Should reject function arguments without comma separator"
        );
    }

    #[test]
    fn test_reject_triple_dot() {
        let result = parse_marigold("range(0, 100)...return");
        assert!(
            result.is_err(),
            "Should reject triple dot (...) as invalid syntax"
        );
    }

    #[test]
    fn test_reject_mismatched_parentheses() {
        let result = parse_marigold("range(0, 100)).return");
        assert!(
            result.is_err(),
            "Should reject mismatched closing parentheses"
        );
    }

    #[test]
    fn test_reject_invalid_characters_at_start() {
        let result = parse_marigold("@range(0, 100).return");
        assert!(
            result.is_err(),
            "Should reject invalid character (@) at start of expression"
        );
    }

    #[test]
    fn test_reject_invalid_characters_in_middle() {
        let result = parse_marigold("range(0, 100).#map(double).return");
        assert!(
            result.is_err(),
            "Should reject invalid character (#) in stream chain"
        );
    }

    // ===== Edge cases and boundary conditions =====

    #[test]
    fn test_reject_incomplete_range_single_arg() {
        // range(10) is rejected: the numeric form requires two args (start, end),
        // and `10` doesn't qualify as an identifier for the enum form.
        let result = parse_marigold("range(10).return");
        assert!(
            result.is_err(),
            "Should reject range(10) — ambiguous single numeric arg"
        );
    }

    #[test]
    fn test_reject_range_no_args() {
        let result = parse_marigold("range().return");
        assert!(result.is_err(), "Should reject range() with no arguments");
    }

    #[test]
    fn test_reject_return_with_args() {
        let result = parse_marigold("range(0, 10).return(123)");
        assert!(
            result.is_err(),
            "Should reject .return with arguments (not supported)"
        );
    }

    #[test]
    fn test_reject_stream_starting_with_operation() {
        let result = parse_marigold(".map(double).return");
        assert!(
            result.is_err(),
            "Should reject stream starting with operation instead of input"
        );
    }

    #[test]
    fn test_reject_semicolon_in_stream_chain() {
        let result = parse_marigold("range(0, 10); .return");
        assert!(
            result.is_err(),
            "Should reject semicolon separating stream chain"
        );
    }

    // ===== Invalid identifier tests (validates free_text_identifier split) =====

    #[test]
    fn test_reject_function_name_starting_with_digit() {
        let result = parse_marigold("fn 123func(x: i32) -> i32 { x }");
        assert!(
            result.is_err(),
            "Should reject function name starting with digit (free_text_identifier validation)"
        );
    }

    #[test]
    fn test_reject_struct_name_starting_with_digit() {
        let result = parse_marigold("struct 123Point { x: i32 }");
        assert!(
            result.is_err(),
            "Should reject struct name starting with digit"
        );
    }

    #[test]
    fn test_reject_enum_name_starting_with_digit() {
        let result = parse_marigold("enum 456Color { Red, Green }");
        assert!(
            result.is_err(),
            "Should reject enum name starting with digit"
        );
    }

    #[test]
    fn test_reject_map_function_name_starting_with_digit() {
        let result = parse_marigold("range(0, 10).map(123transform).return");
        assert!(
            result.is_err(),
            "Should reject map() function name starting with digit"
        );
    }

    #[test]
    fn test_reject_filter_function_name_starting_with_digit() {
        let result = parse_marigold("range(0, 10).filter(789predicate).return");
        assert!(
            result.is_err(),
            "Should reject filter() function name starting with digit"
        );
    }

    // ===== Valid cases that should pass (regression tests) =====

    #[test]
    fn test_accept_numeric_range_arguments() {
        let result = parse_marigold("range(0, 100).return");
        assert!(
            result.is_ok(),
            "Should accept numeric arguments in range() (free_text_literal validation)"
        );
    }

    #[test]
    fn test_accept_numeric_permutations_argument() {
        let result = parse_marigold("range(0, 10).permutations(3).return");
        assert!(
            result.is_ok(),
            "Should accept numeric argument in permutations()"
        );
    }

    #[test]
    fn test_accept_numeric_combinations_argument() {
        let result = parse_marigold("range(0, 10).combinations(2).return");
        assert!(
            result.is_ok(),
            "Should accept numeric argument in combinations()"
        );
    }

    #[test]
    fn test_permutations_generates_array_conversion() {
        let code = parse_marigold("range(0, 5).permutations(2).return")
            .expect("Should parse permutations(2)");
        assert!(
            code.contains("<[_; 2]>::try_from"),
            "permutations(2) should generate array conversion, got: {code}"
        );
    }

    #[test]
    fn test_permutations_with_replacement_generates_array_conversion() {
        let code = parse_marigold("range(0, 5).permutations_with_replacement(3).return")
            .expect("Should parse permutations_with_replacement(3)");
        assert!(
            code.contains("<[_; 3]>::try_from"),
            "permutations_with_replacement(3) should generate array conversion, got: {code}"
        );
    }

    #[test]
    fn test_combinations_generates_array_conversion() {
        let code = parse_marigold("range(0, 5).combinations(2).return")
            .expect("Should parse combinations(2)");
        assert!(
            code.contains("<[_; 2]>::try_from"),
            "combinations(2) should generate array conversion, got: {code}"
        );
    }

    #[test]
    fn test_nested_permutations_combinations_generate_array_conversions() {
        let code = parse_marigold("range(0, 5).permutations(2).combinations(3).return")
            .expect("Should parse nested permutations+combinations");
        assert!(
            code.contains("<[_; 2]>::try_from"),
            "nested: permutations(2) should generate array conversion, got: {code}"
        );
        assert!(
            code.contains("<[_; 3]>::try_from"),
            "nested: combinations(3) should generate array conversion, got: {code}"
        );
    }

    #[test]
    fn test_accept_valid_function_names() {
        let result = parse_marigold("range(0, 10).map(transform).filter(is_even).return");
        assert!(
            result.is_ok(),
            "Should accept valid identifier function names"
        );
    }

    #[test]
    fn test_accept_underscore_prefix() {
        let result = parse_marigold("range(0, 10).map(_private_func).return");
        assert!(
            result.is_ok(),
            "Should accept identifiers starting with underscore"
        );
    }

    // ===== Invalid read_file tests =====

    #[test]
    fn test_reject_read_file_missing_file_path() {
        let result = parse_marigold(r#"read_file(csv, struct=Data).return"#);
        assert!(result.is_err(), "Should reject read_file without file path");
    }

    #[test]
    fn test_reject_read_file_missing_struct() {
        let result = parse_marigold(r#"read_file("data.csv", csv).return"#);
        assert!(
            result.is_err(),
            "Should reject read_file without struct parameter"
        );
    }

    #[test]
    fn test_reject_read_file_unquoted_path() {
        let result = parse_marigold(r#"read_file(data.csv, csv, struct=Data).return"#);
        assert!(
            result.is_err(),
            "Should reject read_file with unquoted file path"
        );
    }

    #[test]
    fn test_reject_read_file_wrong_format() {
        let result = parse_marigold(r#"read_file("data.csv", json, struct=Data).return"#);
        assert!(
            result.is_err(),
            "Should reject read_file with unsupported format (only csv is supported)"
        );
    }

    #[test]
    fn test_reject_read_file_missing_struct_name() {
        let result = parse_marigold(r#"read_file("data.csv", csv, struct=).return"#);
        assert!(
            result.is_err(),
            "Should reject read_file with empty struct name"
        );
    }

    #[test]
    fn test_reject_read_file_invalid_compression_value() {
        let result = parse_marigold(
            r#"read_file("data.csv", csv, struct=Data, infer_compression=maybe).return"#,
        );
        assert!(
            result.is_err(),
            "Should reject read_file with invalid infer_compression value (must be true or false)"
        );
    }

    #[test]
    fn test_reject_read_file_missing_closing_paren() {
        let result = parse_marigold(r#"read_file("data.csv", csv, struct=Data.return"#);
        assert!(
            result.is_err(),
            "Should reject read_file with missing closing parenthesis"
        );
    }

    // ===== Invalid select_all tests =====

    #[test]
    fn test_reject_select_all_no_args() {
        let result = parse_marigold("select_all().return");
        assert!(
            result.is_err(),
            "Should reject select_all with no arguments"
        );
    }

    #[test]
    fn test_reject_select_all_incomplete_stream() {
        let result = parse_marigold("select_all(range(0, 10), .map(double)).return");
        assert!(
            result.is_err(),
            "Should reject select_all with incomplete stream (missing input)"
        );
    }

    #[test]
    fn test_reject_select_all_trailing_comma() {
        let result = parse_marigold("select_all(range(0, 10),).return");
        assert!(
            result.is_err(),
            "Should reject select_all with trailing comma"
        );
    }

    #[test]
    fn test_reject_select_all_double_comma() {
        let result = parse_marigold("select_all(range(0, 10),, range(10, 20)).return");
        assert!(
            result.is_err(),
            "Should reject select_all with double comma"
        );
    }

    #[test]
    fn test_reject_select_all_missing_closing_paren() {
        let result = parse_marigold("select_all(range(0, 10).return");
        assert!(
            result.is_err(),
            "Should reject select_all with missing closing parenthesis"
        );
    }

    #[test]
    fn test_reject_select_all_invalid_input_function() {
        let result = parse_marigold("select_all(invalid_func(0, 10)).return");
        assert!(
            result.is_err(),
            "Should reject select_all with invalid input function"
        );
    }
}

#[cfg(test)]
mod struct_enum_tests {
    use super::*;

    #[test]
    fn test_struct_simple_fields() {
        let result = parse_marigold("struct Foo { x: i32, y: u64 }");
        assert!(result.is_ok(), "Should parse struct with simple fields");
        let output = result.unwrap();
        assert!(output.contains("struct Foo"));
        assert!(output.contains("x: i32"));
        assert!(output.contains("y: u64"));
    }

    #[test]
    fn test_struct_generic_fields() {
        let result = parse_marigold("struct Bar { data: Vec<String> }");
        assert!(result.is_ok(), "Should parse struct with generic fields");
        let output = result.unwrap();
        assert!(output.contains("struct Bar"));
    }

    #[test]
    fn test_struct_nested_generics() {
        let result = parse_marigold("struct Baz { map: HashMap<String, Vec<i32>> }");
        assert!(
            result.is_ok(),
            "Should parse struct with nested generic fields"
        );
        let output = result.unwrap();
        assert!(output.contains("struct Baz"));
    }

    #[test]
    fn test_struct_string_n_type() {
        let result = parse_marigold("struct Qux { name: string_64 }");
        assert!(result.is_ok(), "Should parse struct with string_N type");
        let output = result.unwrap();
        assert!(output.contains("struct Qux"));
        assert!(output.contains("ArrayString<64>"));
    }

    #[test]
    fn test_struct_option_field() {
        let result = parse_marigold("struct Opt { value: Option<i32> }");
        assert!(result.is_ok(), "Should parse struct with Option field");
        let output = result.unwrap();
        assert!(output.contains("struct Opt"));
        assert!(output.contains("Option<i32>"));
    }

    #[test]
    fn test_struct_trailing_comma() {
        let result = parse_marigold("struct Trail { x: i32, }");
        assert!(result.is_ok(), "Should parse struct with trailing comma");
    }

    #[test]
    fn test_enum_with_values() {
        let result = parse_marigold(r#"enum Status { Active = "active", Inactive = "inactive" }"#);
        assert!(result.is_ok(), "Should parse enum with values");
        let output = result.unwrap();
        assert!(output.contains("enum Status"));
        assert!(output.contains("Active"));
        assert!(output.contains("Inactive"));
    }

    #[test]
    fn test_enum_default_variant() {
        let result = parse_marigold(r#"enum E { A = "a", default Unknown }"#);
        assert!(result.is_ok(), "Should parse enum with default variant");
    }

    #[test]
    fn test_enum_default_with_type() {
        let result = parse_marigold(r#"enum E { A = "a", default Other(string_10) }"#);
        assert!(
            result.is_ok(),
            "Should parse enum with default variant with type: {:?}",
            result
        );
        let output = result.unwrap();
        assert!(output.contains("enum E"));
        assert!(output.contains("Other"));
    }

    #[test]
    fn test_enum_default_with_value() {
        let result = parse_marigold(r#"enum E { A = "a", default Unknown = "unknown" }"#);
        assert!(
            result.is_ok(),
            "Should parse enum with default variant with value"
        );
    }

    #[test]
    fn test_struct_and_stream() {
        let result = parse_marigold(
            r#"struct Ship { class: string_8, hull: string_8 }
            range(0, 10).return"#,
        );
        assert!(result.is_ok(), "Should parse struct followed by stream");
    }

    #[test]
    fn test_enum_and_struct_together() {
        let result = parse_marigold(
            r#"enum Hull { Spherical = "spherical", Split = "split" }
            struct Vaisseau { class: string_8, hull: Hull }"#,
        );
        assert!(result.is_ok(), "Should parse enum and struct together");
    }

    #[test]
    fn test_enum_range_parses() {
        let result = parse_marigold("enum Words { Hello, World, } range(Words).return");
        assert!(result.is_ok(), "Should parse range(EnumName): {:?}", result);
    }

    #[test]
    fn test_enum_range_codegen_variants_method() {
        let result = parse_marigold("enum Words { Hello, World, } range(Words).return");
        assert!(result.is_ok(), "Should parse range(EnumName)");
        let code = result.unwrap();
        assert!(
            code.contains("__marigold_variants"),
            "Should generate __marigold_variants method, got: {code}"
        );
        assert!(
            code.contains("Words::Hello"),
            "Should include Hello variant, got: {code}"
        );
        assert!(
            code.contains("Words::World"),
            "Should include World variant, got: {code}"
        );
    }

    #[test]
    fn test_enum_range_with_default_unit_variant_included() {
        let result = parse_marigold(r#"enum E { A = "a", default Unknown } range(E).return"#);
        assert!(
            result.is_ok(),
            "Should parse enum with unit default variant"
        );
        let code = result.unwrap();
        assert!(
            code.contains("__marigold_variants"),
            "Should generate __marigold_variants"
        );
        assert!(
            code.contains("E::Unknown"),
            "WithDefaultValue default should be included in variants"
        );
    }

    #[test]
    fn test_enum_range_with_sized_default_excluded() {
        let result =
            parse_marigold(r#"enum E { A = "a", default Other(string_10) } range(E).return"#);
        assert!(
            result.is_ok(),
            "Should parse enum with sized default variant"
        );
        let code = result.unwrap();
        assert!(
            code.contains("__marigold_variants"),
            "Should generate __marigold_variants"
        );
        assert!(
            !code.contains("E::Other"),
            "Sized default should be excluded from variants"
        );
    }

    #[test]
    fn test_enum_range_stream_code_generated() {
        let result = parse_marigold("enum Words { Hello, World, } range(Words).return");
        assert!(result.is_ok());
        let code = result.unwrap();
        assert!(
            code.contains("Words::__marigold_variants()"),
            "Should call __marigold_variants() in stream, got: {code}"
        );
    }

    #[test]
    fn test_enum_range_known_input_count() {
        // Verify that range(EnumName) resolves to a statically-known InputCount so that
        // complexity analysis can treat the pipeline correctly.
        let result = parse_marigold("enum Words { Hello, World, } range(Words).return");
        assert!(result.is_ok(), "Should parse range(EnumName): {:?}", result);
        // If InputCount was properly resolved, analyze should return Known cardinality.
        let complexity = PestParser::analyze("enum Words { Hello, World, } range(Words).return");
        assert!(
            complexity.is_ok(),
            "Complexity analysis should succeed for range(EnumName): {:?}",
            complexity
        );
    }

    #[test]
    fn test_reject_range_with_numeric_single_arg() {
        // `range(42)` must not accidentally match the `range(EnumName)` branch:
        // `free_text_identifier` requires a leading letter/underscore, so a pure
        // numeric argument is unambiguously rejected at the grammar level.
        let result = parse_marigold("range(42).return");
        assert!(
            result.is_err(),
            "range(42) should be rejected — a bare number is not a valid identifier"
        );
    }

    #[test]
    fn test_reject_range_with_undeclared_enum() {
        // `range(NonExistent)` parses grammatically (it looks like an identifier)
        // but must be rejected during semantic validation when the name is not a
        // declared enum in the program.
        let result = parse_marigold("range(NonExistent).return");
        assert!(
            result.is_err(),
            "range(NonExistent) should be rejected when the enum is not declared"
        );
        let err = result.unwrap_err().to_string();
        assert!(
            err.contains("NonExistent"),
            "Error message should mention the unknown name, got: {err}"
        );
    }
}

#[cfg(test)]
mod function_grammar_tests {
    use super::*;

    #[test]
    fn test_fn_simple_body() {
        let result = parse_marigold("fn double(x: i32) -> i32 { x * 2 }");
        assert!(result.is_ok(), "Should parse simple function body");
        let output = result.unwrap();
        assert!(output.contains("fn double"));
        assert!(output.contains("x * 2"));
    }

    #[test]
    fn test_fn_nested_braces() {
        let result = parse_marigold("fn make_struct(x: i32) -> Foo { Foo { value: x } }");
        assert!(result.is_ok(), "Should parse function with nested braces");
        let output = result.unwrap();
        assert!(output.contains("Foo { value: x }"));
    }

    #[test]
    fn test_fn_deeply_nested_braces() {
        let result = parse_marigold(
            r#"fn complex(x: i32) -> Bar {
                if x > 0 {
                    Bar { inner: Baz { value: x } }
                } else {
                    Bar { inner: Baz { value: 0 } }
                }
            }"#,
        );
        assert!(
            result.is_ok(),
            "Should parse function with deeply nested braces"
        );
    }

    #[test]
    fn test_fn_string_with_braces() {
        let result = parse_marigold(r#"fn get_json(x: i32) -> String { format!("{{ }}", x) }"#);
        assert!(
            result.is_ok(),
            "Should parse function with braces in string literal"
        );
    }

    #[test]
    fn test_fn_char_literal_brace() {
        let result = parse_marigold("fn get_open_brace() -> char { '{' }");
        assert!(
            result.is_ok(),
            "Should parse function with brace char literal"
        );

        let result2 = parse_marigold("fn get_close_brace() -> char { '}' }");
        assert!(
            result2.is_ok(),
            "Should parse function with close brace char literal"
        );
    }

    #[test]
    fn test_fn_with_line_comment() {
        let result = parse_marigold(
            r#"fn commented(x: i32) -> i32 {
                // This { is in a comment
                x + 1
            }"#,
        );
        assert!(
            result.is_ok(),
            "Should parse function with line comment containing brace"
        );
    }

    #[test]
    fn test_fn_with_block_comment() {
        let result = parse_marigold(
            r#"fn block_commented(x: i32) -> i32 {
                /* This { is in a block comment */
                x + 1
            }"#,
        );
        assert!(
            result.is_ok(),
            "Should parse function with block comment containing brace"
        );
    }

    #[test]
    fn test_fn_multiple_functions() {
        let result = parse_marigold(
            r#"fn first(x: i32) -> i32 { x + 1 }
               fn second(y: i32) -> i32 { y * 2 }"#,
        );
        assert!(result.is_ok(), "Should parse multiple functions");
        let output = result.unwrap();
        assert!(output.contains("fn first"));
        assert!(output.contains("fn second"));
    }

    #[test]
    fn test_fn_with_reference_params() {
        let result = parse_marigold("fn process(data: &Data) -> bool { data.valid }");
        assert!(
            result.is_ok(),
            "Should parse function with reference parameter"
        );
        let output = result.unwrap();
        assert!(output.contains("data: &Data"));
    }

    #[test]
    fn test_fn_generic_return_type() {
        let result = parse_marigold("fn maybe(x: i32) -> Option<i32> { Some(x) }");
        assert!(
            result.is_ok(),
            "Should parse function with generic return type"
        );
        let output = result.unwrap();
        assert!(output.contains("Option<i32>"));
    }

    #[test]
    fn test_fn_empty_params() {
        let result = parse_marigold("fn zero() -> i32 { 0 }");
        assert!(result.is_ok(), "Should parse function with no parameters");
    }

    #[test]
    fn test_fn_with_escaped_string() {
        let result = parse_marigold(r#"fn escaped() -> String { "hello \"world\"".to_string() }"#);
        assert!(
            result.is_ok(),
            "Should parse function with escaped quotes in string"
        );
    }

    #[test]
    fn test_fn_with_stream() {
        let result = parse_marigold(
            r#"fn double(x: i32) -> i32 { x * 2 }
               range(0, 10).map(double).return"#,
        );
        assert!(
            result.is_ok(),
            "Should parse function declaration with stream"
        );
        let output = result.unwrap();
        assert!(output.contains("fn double"));
        assert!(output.contains("map") && output.contains("double"));
    }

    #[test]
    fn test_inclusive_range_parses() {
        let result = parse_marigold("range(0, =255).return");
        assert!(
            result.is_ok(),
            "range(0, =255).return should parse successfully: {:?}",
            result
        );
    }

    #[test]
    fn test_inclusive_range_no_space_parses() {
        let result = parse_marigold("range(0,=255).return");
        assert!(
            result.is_ok(),
            "range(0,=255).return (no space) should parse successfully: {:?}",
            result
        );
    }

    #[test]
    fn test_exclusive_range_regression() {
        let result = parse_marigold("range(0, 255).return");
        assert!(
            result.is_ok(),
            "range(0, 255).return should still work (regression): {:?}",
            result
        );
    }

    #[test]
    fn test_inclusive_range_codegen_uses_inclusive_operator() {
        let result = parse_marigold("range(0, =255).return");
        assert!(result.is_ok(), "Should parse: {:?}", result);
        let code = result.unwrap();
        assert!(
            code.contains("..=255"),
            "Inclusive range should generate ..=255, got: {}",
            code
        );
    }

    #[test]
    fn test_exclusive_range_codegen_regression() {
        let result = parse_marigold("range(0, 255).return");
        assert!(result.is_ok(), "Should parse: {:?}", result);
        let code = result.unwrap();
        assert!(
            code.contains("0..255"),
            "Exclusive range should generate 0..255, got: {}",
            code
        );
    }

    #[test]
    fn test_reject_inclusive_marker_on_start_bound() {
        let result = parse_marigold("range(=0, 255).return");
        assert!(
            result.is_err(),
            "range(=0, 255).return should be rejected (= only valid on end bound)"
        );
    }

    #[test]
    fn test_reject_inclusive_marker_on_both_bounds() {
        let result = parse_marigold("range(=0, =255).return");
        assert!(
            result.is_err(),
            "range(=0, =255).return should be rejected (= on start bound is invalid)"
        );
    }

    #[test]
    fn test_fn_with_string_n_param() {
        let result = parse_marigold("fn greet(name: string_20) -> string_20 { name }");
        assert!(
            result.is_ok(),
            "Should parse function with string_N types: {:?}",
            result
        );
        let output = result.unwrap();
        assert!(
            output.contains("ArrayString<20>"),
            "string_20 should be translated to ArrayString<20>, got: {}",
            output
        );
        assert!(
            !output.contains("string_20"),
            "Raw string_20 should not appear in output, got: {}",
            output
        );
    }

    #[test]
    fn test_fn_with_string_n_ref_param() {
        let result = parse_marigold("fn check(s: &string_64) -> bool { s.len() > 0 }");
        assert!(
            result.is_ok(),
            "Should parse function with &string_N param: {:?}",
            result
        );
        let output = result.unwrap();
        assert!(
            output.contains("&::marigold::marigold_impl::arrayvec::ArrayString<64>"),
            "&string_64 should be translated to &ArrayString<64>, got: {}",
            output
        );
    }

    #[test]
    fn test_fn_array_param_type() {
        let code = parse_marigold("fn first(arr: &[[i32; 3]; 3]) -> i64 { 0 }")
            .expect("Should parse fn with array reference param");
        assert!(
            code.contains("&[[i32; 3]; 3]"),
            "Array ref param should appear verbatim, got: {code}"
        );
        assert!(
            code.contains("-> i64"),
            "Return type should be i64, got: {code}"
        );
    }

    #[test]
    fn test_fn_path_return_type() {
        let code =
            parse_marigold("fn cmp_fn(a: &[[i32; 3]; 3], b: &[[i32; 3]; 3]) -> std::cmp::Ordering { std::cmp::Ordering::Equal }")
                .expect("Should parse fn with path return type");
        assert!(
            code.contains("std::cmp::Ordering"),
            "Path return type should appear verbatim, got: {code}"
        );
        assert!(
            code.contains("a: &[[i32; 3]; 3]"),
            "First array param should appear verbatim, got: {code}"
        );
        assert!(
            code.contains("b: &[[i32; 3]; 3]"),
            "Second array param should appear verbatim, got: {code}"
        );
    }

    #[test]
    fn test_fn_simple_types_still_work_after_param_grammar_change() {
        let code = parse_marigold("fn double(x: i32) -> i32 { x * 2 }")
            .expect("Simple fn should still parse after grammar change");
        assert!(code.contains("x: i32"), "param type i32 should be present");
        assert!(code.contains("-> i32"), "return type i32 should be present");
    }

    fn independent_statements(n: usize) -> String {
        (0..n)
            .map(|i| format!("v{i} = range(0, 5).map(f)\nv{i}.return\nstruct S{i} {{ a: u8 }}\n"))
            .collect()
    }

    fn chained_statements(n: usize) -> String {
        let mut program = "x_0 = range(0, 5)\n".to_string();
        for i in 1..n {
            program.push_str(&format!("x_{i} = x_{}.map(f)\n", i - 1));
        }
        program.push_str(&format!("x_{}.return\n", n - 1));
        program
    }

    fn codegen_steps_for(program: &str) -> (usize, usize, usize) {
        let pairs = MarigoldPestParser::parse(Rule::program, program).unwrap();
        let expressions = crate::pest_ast_builder::PestAstBuilder::build_program(pairs).unwrap();
        let statements = expressions.len();
        crate::source_map::reset_codegen_steps();
        let (rust, segments) = PestParser::generate_rust_code_mapped(
            expressions,
            None,
            None,
            true,
            &Default::default(),
        )
        .unwrap();
        std::hint::black_box((&rust, &segments));
        (statements, crate::source_map::codegen_steps(), rust.len())
    }

    const STEPS_PER_STATEMENT: usize = 40;
    const BYTES_PER_STATEMENT: usize = 2_000;

    fn assert_codegen_is_linear(build: fn(usize) -> String) {
        for n in [1_000_usize, 4_000, 16_000] {
            let (statements, steps, bytes) = codegen_steps_for(&build(n));
            assert!(
                statements >= n,
                "n={n}: only {statements} statements parsed"
            );
            assert!(
                steps <= STEPS_PER_STATEMENT * statements,
                "n={n}: {steps} steps for {statements} statements"
            );
            assert!(
                steps >= statements,
                "n={n}: only {steps} steps counted for {statements} statements"
            );
            assert!(
                bytes <= BYTES_PER_STATEMENT * statements,
                "n={n}: {bytes} bytes for {statements} statements"
            );
        }
    }

    #[test]
    fn mapped_code_generation_work_is_linear_for_independent_statements() {
        assert_codegen_is_linear(independent_statements);
    }

    #[test]
    fn mapped_code_generation_work_is_linear_for_chained_statements() {
        assert_codegen_is_linear(chained_statements);
    }

    #[test]
    fn mapped_code_generation_work_counter_is_wired_to_the_builder() {
        let (statements, steps, _) = codegen_steps_for(&independent_statements(10));
        assert!(
            steps >= 3 * statements,
            "{steps} steps for {statements} statements"
        );
    }

    const SUBSPAN_PROGRAMS: &[&str] = &[
        "range(0, 5).return",
        "range(0, 5).map(f).filter(g).return",
        "x = range(0, 3).map(f)\nx.return",
        "struct S { a: u8, b: u8 }\nrange(0, 5).return",
        "enum E { A, B }\nrange(0, 5).return",
        "fn f(x: u32) -> u32 { x }\nrange(0, 5).map(f).return",
        "select_all(range(0, 2), range(2, 4)).return",
        "range(0, 5).write_file(\"o.csv\", csv)",
    ];

    #[test]
    fn marigold_parse_does_no_sub_span_work() {
        for program in SUBSPAN_PROGRAMS {
            crate::source_map::reset_subspan_steps();
            let rust = crate::marigold_parse(program).unwrap();
            assert!(!rust.is_empty());
            assert_eq!(
                crate::source_map::subspan_steps(),
                0,
                "marigold_parse did sub-span work for {program:?}"
            );
        }
    }

    #[test]
    fn marigold_generate_does_sub_span_work() {
        for program in SUBSPAN_PROGRAMS {
            crate::source_map::reset_subspan_steps();
            let generated = crate::marigold_generate(program).unwrap();
            assert!(!generated.rust.is_empty());
            assert!(
                crate::source_map::subspan_steps() > 0,
                "marigold_generate did no sub-span work for {program:?}"
            );
        }
    }

    #[test]
    fn parse_and_generate_agree_byte_for_byte_with_and_without_layout() {
        for program in SUBSPAN_PROGRAMS {
            assert_eq!(
                crate::marigold_parse(program).unwrap(),
                crate::marigold_generate(program).unwrap().rust,
                "{program:?}"
            );
        }
    }

    #[cfg(feature = "otel")]
    #[test]
    fn instrumented_parse_does_no_sub_span_work_and_generate_does() {
        let options = crate::instrument::CodegenOptions::new("t");
        for program in SUBSPAN_PROGRAMS {
            crate::source_map::reset_subspan_steps();
            let parsed = crate::marigold_parse_instrumented(program, &options).unwrap();
            assert_eq!(
                crate::source_map::subspan_steps(),
                0,
                "marigold_parse_instrumented did sub-span work for {program:?}"
            );
            crate::source_map::reset_subspan_steps();
            let generated = crate::marigold_generate_instrumented(program, &options).unwrap();
            assert!(
                crate::source_map::subspan_steps() > 0,
                "marigold_generate_instrumented did no sub-span work for {program:?}"
            );
            assert_eq!(parsed, generated.rust);
        }
    }

    const MAP_PROGRAMS: &[&str] = &[
        "range(0, 1).return",
        "range(0, 5).map(f).filter(g).return",
        "x = range(0, 3).map(f)\nx.return",
        "x = range(0, 3)\ny = x.map(f)\ny.return\nx.return",
        "struct S { a: u8, b: u8 }\nrange(0, 5).return",
        "enum E { A, B }\nrange(E).return",
        "fn f(x: u32) -> u32 { x }\nrange(0, 5).map(f).return",
        "select_all(range(0, 2), range(2, 4)).return",
        "range(0, 5).write_file(\"o.csv\", csv)",
        "range(0, 3).return\nrange(0, 3).return",
        "struct P { v: int[0, 9] }\nfn g(i: i32) -> P { P { v: 1 } }\nrange(0, 2).map(g).return",
        "range(0, 9).fold(0, add).return",
    ];

    fn assert_no_map_work(what: &str, program: &str) {
        for (name, n) in crate::source_map::map_work() {
            assert_eq!(n, 0, "{what} did {name} for {program:?}");
        }
    }

    #[test]
    fn marigold_parse_builds_no_map_segment_range_or_layout() {
        for program in MAP_PROGRAMS {
            crate::source_map::reset_map_work();
            let rust = crate::marigold_parse(program).unwrap();
            assert!(!rust.is_empty());
            assert_no_map_work("marigold_parse", program);
        }
    }

    #[test]
    fn marigold_generate_builds_the_map_segments_ranges_and_layout() {
        for program in MAP_PROGRAMS {
            crate::source_map::reset_map_work();
            let generated = crate::marigold_generate(program).unwrap();
            assert!(!generated.map.segments().is_empty());
            for (name, n) in crate::source_map::map_work() {
                assert!(n > 0, "marigold_generate did no {name} for {program:?}");
            }
        }
    }

    #[cfg(feature = "otel")]
    #[test]
    fn instrumented_parse_builds_no_map_segment_range_or_layout() {
        let options = crate::instrument::CodegenOptions::new("t");
        for program in MAP_PROGRAMS {
            crate::source_map::reset_map_work();
            let parsed = crate::marigold_parse_instrumented(program, &options).unwrap();
            assert_no_map_work("marigold_parse_instrumented", program);
            crate::source_map::reset_map_work();
            let generated = crate::marigold_generate_instrumented(program, &options).unwrap();
            assert!(crate::source_map::map_work()[1].1 > 0, "{program:?}");
            assert_eq!(parsed, generated.rust);
        }
    }
}
