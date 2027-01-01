//! `test` blocks: each assertion becomes an ordinary Marigold program and a check on
//! what it returns. Nothing here changes the code generated for a program.
//!
//! ```
//! use marigold_grammar::testing::{tests, TestOptions};
//!
//! let src = r#"test "three" { range(0, 3).expect_count(3) }"#;
//! let cases = tests(src, &TestOptions::default()).unwrap();
//! assert_eq!(cases[0].name, "three");
//! assert_eq!(cases[0].assertions[0].program, "range(0, 3).return");
//! ```

use crate::diagnostics::{ByteRange, Diagnostic, Severity};
use crate::line_index::{ColumnUnit, LineIndex};
use crate::nodes::Type;
use crate::parser::{MarigoldPestParser, Rule};
use pest::iterators::Pair;
use pest::Parser;
use std::collections::{BTreeSet, HashMap};

/// How `any(T)` chooses values.
#[derive(Clone, Copy, Debug)]
pub struct TestOptions {
    /// A type with at most this many values is tested with every one of them.
    /// A larger type is tested with this many.
    pub cases: usize,
    /// Seed of the sampled values of a larger type.
    pub seed: u64,
}

impl Default for TestOptions {
    fn default() -> Self {
        Self {
            cases: 1024,
            seed: 0,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TestCase {
    pub name: String,
    pub assertions: Vec<Assertion>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Assertion {
    /// 1-based position of the sink.
    pub line: usize,
    pub column: usize,
    pub check: Check,
    /// A complete Marigold program ending in `.return`.
    pub program: String,
    /// `None` if the assertion uses no `any`; otherwise whether every value of every
    /// `any` is produced.
    pub exhaustive: Option<bool>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Check {
    /// The program yields `Option<String>`: the item, if it breaks the predicate.
    Predicate,
    Count(u64),
    /// The other program must yield items with the same `Debug` form in the same order.
    Eq(String),
}

/// Why the test blocks of a program cannot be run.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TestError {
    pub range: ByteRange,
    pub message: String,
}

impl std::fmt::Display for TestError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for TestError {}

impl TestError {
    fn at(pair: &Pair<Rule>, message: impl Into<String>) -> Self {
        let span = pair.as_span();
        Self {
            range: ByteRange {
                start: span.start(),
                end: span.start() + pair.as_str().trim_end().len(),
            },
            message: message.into(),
        }
    }

    pub(crate) fn into_diagnostic(self) -> Diagnostic {
        Diagnostic {
            range: self.range,
            severity: Severity::Error,
            code: "invalid-test",
            message: self.message,
            help: None,
        }
    }
}

/// The declarations of a program, which its tests can use.
#[derive(Default)]
struct Declarations<'a> {
    /// `fn`, `struct` and `enum` declarations, in source order.
    items: Vec<&'a str>,
    /// Stream variables in source order: name, source variable, text.
    variables: Vec<(&'a str, Option<&'a str>, &'a str)>,
    /// One-parameter functions: parameter type as declared (with any `&`) and
    /// return type.
    predicates: HashMap<String, (String, String)>,
}

impl<'a> Declarations<'a> {
    fn add(&mut self, expr: Pair<'a, Rule>) {
        let Some(inner) = expr.into_inner().next() else {
            return;
        };
        let text = inner.as_str().trim_end();
        match inner.as_rule() {
            Rule::fn_decl => {
                self.items.push(text);
                self.add_signature(inner);
            }
            Rule::struct_decl | Rule::enum_decl => self.items.push(text),
            Rule::stream_variable_declaration => {
                let mut parts = inner.into_inner();
                let name = parts.next().map(|p| p.as_str());
                let source = parts
                    .next()
                    .filter(|p| p.as_rule() == Rule::identifier)
                    .map(|p| p.as_str());
                if let Some(name) = name {
                    self.variables.push((name, source, text));
                }
            }
            _ => {}
        }
    }

    fn add_signature(&mut self, fn_decl: Pair<'a, Rule>) {
        let mut name = None;
        let mut params = Vec::new();
        let mut returns = None;
        for part in fn_decl.into_inner() {
            match part.as_rule() {
                Rule::free_text_identifier => name = Some(part.as_str().to_string()),
                Rule::fn_param_list => {
                    for param in part.into_inner() {
                        let text = param.as_str();
                        if let Some((_, ty)) = text.split_once(':') {
                            params.push(ty.trim().to_string());
                        }
                    }
                }
                Rule::fn_return_type => returns = Some(part.as_str().trim().to_string()),
                _ => {}
            }
        }
        if let (Some(name), [param], Some(returns)) = (name, params.as_slice(), returns) {
            self.predicates.insert(name, (param.clone(), returns));
        }
    }

    /// The stream variable `name` and those it reads from, in source order.
    fn variables_for(&self, name: &str) -> Option<Vec<&'a str>> {
        let mut wanted = Vec::new();
        let mut next = Some(name);
        while let Some(current) = next {
            let at = self
                .variables
                .iter()
                .position(|(declared, _, _)| *declared == current)?;
            if wanted.contains(&at) {
                break;
            }
            wanted.push(at);
            next = self.variables[at].1;
        }
        wanted.sort_unstable();
        Some(wanted.into_iter().map(|at| self.variables[at].2).collect())
    }
}

/// Reads the test blocks of `src`. Returns an empty list if it has none.
pub fn tests(src: &str, options: &TestOptions) -> Result<Vec<TestCase>, TestError> {
    let whole = |message: String| TestError {
        range: ByteRange {
            start: 0,
            end: src.len(),
        },
        message,
    };
    let mut pairs = MarigoldPestParser::parse(Rule::program, src)
        .map_err(|e| whole(format!("Parse error: {e}")))?;
    let Some(program) = pairs.next() else {
        return Ok(Vec::new());
    };

    let mut declarations = Declarations::default();
    let mut blocks = Vec::new();
    for pair in program.into_inner() {
        match pair.as_rule() {
            Rule::expr => declarations.add(pair),
            Rule::test_decl => blocks.push(pair),
            _ => {}
        }
    }

    let lines = LineIndex::new(src);
    let mut names = BTreeSet::new();
    let mut cases = Vec::new();
    for block in blocks {
        let mut parts = block.clone().into_inner();
        let name = parts
            .next()
            .map(|p| p.as_str().trim_matches('"').to_string())
            .unwrap_or_default();
        if !names.insert(name.clone()) {
            return Err(TestError::at(
                &block,
                format!("two tests are named \"{name}\""),
            ));
        }
        let mut assertions = Vec::new();
        for assertion in parts {
            assertions.push(lower(&declarations, &lines, assertion, options)?);
        }
        if assertions.is_empty() {
            return Err(TestError::at(
                &block,
                format!("test \"{name}\" asserts nothing"),
            ));
        }
        cases.push(TestCase { name, assertions });
    }
    Ok(cases)
}

/// The text of one program being assembled.
#[derive(Default)]
struct Program<'a> {
    variables: Vec<&'a str>,
    functions: Vec<String>,
    exhaustive: Option<bool>,
}

impl<'a> Program<'a> {
    fn render(&self, declarations: &Declarations<'a>, stream: &str) -> String {
        let mut out = String::new();
        for item in &declarations.items {
            out.push_str(item);
            out.push('\n');
        }
        for function in &self.functions {
            out.push_str(function);
            out.push('\n');
        }
        for variable in &self.variables {
            out.push_str(variable);
            out.push('\n');
        }
        out.push_str(stream);
        out.push_str(".return");
        out
    }

    /// The stream of a `test_chain`, adding what it needs to the program.
    fn chain(
        &mut self,
        declarations: &Declarations<'a>,
        chain: Pair<'a, Rule>,
        options: &TestOptions,
    ) -> Result<String, TestError> {
        let mut parts = chain.into_inner();
        let source = parts
            .next()
            .and_then(|p| p.into_inner().next())
            .ok_or_else(|| TestError {
                range: ByteRange { start: 0, end: 0 },
                message: "a test pipeline has no source".to_string(),
            })?;
        let mut stream = match source.as_rule() {
            Rule::any_input => self.any(source, options)?,
            Rule::identifier => {
                let name = source.as_str();
                let needed = declarations.variables_for(name).ok_or_else(|| {
                    TestError::at(&source, format!("no stream variable is named `{name}`"))
                })?;
                for text in needed {
                    if !self.variables.contains(&text) {
                        self.variables.push(text);
                    }
                }
                name.to_string()
            }
            _ => source.as_str().trim_end().to_string(),
        };
        for stage in parts {
            stream.push('.');
            stream.push_str(stage.as_str().trim_end());
        }
        Ok(stream)
    }

    /// `any(T)` is a range over the indexes of a table of values of `T`.
    fn any(&mut self, source: Pair<'a, Rule>, options: &TestOptions) -> Result<String, TestError> {
        let any_type = source
            .clone()
            .into_inner()
            .next()
            .and_then(|p| p.into_inner().next())
            .ok_or_else(|| TestError::at(&source, "`any` needs a type"))?;
        let (rust_type, values, exhaustive) = match any_type.as_rule() {
            Rule::bool_type => (
                "bool".to_string(),
                vec!["false".to_string(), "true".to_string()],
                true,
            ),
            _ => integers(&any_type, options)?,
        };
        self.exhaustive = Some(self.exhaustive.unwrap_or(true) && exhaustive);
        let name = format!("marigold_any_{}", self.functions.len());
        self.functions.push(format!(
            "fn {name}(i: usize) -> {rust_type} {{ const VALUES: [{rust_type}; {len}] = [{list}]; VALUES[i] }}",
            len = values.len(),
            list = values.join(", "),
        ));
        Ok(format!("range(0, {}).map({name})", values.len()))
    }
}

/// The Rust type, the values to try and whether they are all of them.
fn integers(
    any_type: &Pair<Rule>,
    options: &TestOptions,
) -> Result<(String, Vec<String>, bool), TestError> {
    let text = any_type.as_str();
    let bounds = text
        .split_once('[')
        .and_then(|(_, rest)| rest.trim_end().strip_suffix(']'))
        .and_then(|inner| inner.split_once(','))
        .and_then(|(min, max)| {
            let literal = |s: &str| s.trim().replace('_', "").parse::<i128>().ok();
            Some((literal(min)?, literal(max)?))
        });
    let Some((min, max)) = bounds else {
        return Err(TestError::at(
            any_type,
            "`any` needs literal bounds, such as int[0, 100]",
        ));
    };
    if min > max {
        return Err(TestError::at(
            any_type,
            "the lower bound is above the upper bound",
        ));
    }
    if text.starts_with("uint") && min < 0 {
        return Err(TestError::at(any_type, "a uint cannot be negative"));
    }
    // The same Rust type a struct field with this bound has.
    let bounded = Type::BoundedInt {
        min: crate::nodes::BoundExpr::Literal(min),
        max: crate::nodes::BoundExpr::Literal(max),
    };
    let rust_type = bounded.primitive_to_type_string_with_resolved_bounds(Some(min), Some(max));
    let (values, exhaustive) = choose(min, max, options);
    Ok((
        rust_type,
        values.iter().map(i128::to_string).collect(),
        exhaustive,
    ))
}

/// Every value of `min..=max` if there are at most `options.cases` of them; otherwise
/// the edges and seeded samples. Ascending, so that the first failure is the smallest
/// one tried.
fn choose(min: i128, max: i128, options: &TestOptions) -> (Vec<i128>, bool) {
    let cases = options.cases.max(1);
    // One less than the number of values, which itself may not fit.
    let span = max.wrapping_sub(min) as u128;
    if span < cases as u128 {
        return ((min..=max).collect(), true);
    }
    let mut values = BTreeSet::new();
    for edge in [min, max, 0, min + 1, max - 1, -1, 1] {
        if values.len() < cases && (min..=max).contains(&edge) {
            values.insert(edge);
        }
    }
    let mut state = options.seed;
    while values.len() < cases {
        let wide = (u128::from(split_mix(&mut state)) << 64) | u128::from(split_mix(&mut state));
        let offset = match span.checked_add(1) {
            Some(count) => wide % count,
            None => wide,
        };
        values.insert(min.wrapping_add(offset as i128));
    }
    (values.into_iter().collect(), false)
}

fn split_mix(state: &mut u64) -> u64 {
    *state = state.wrapping_add(0x9E37_79B9_7F4A_7C15);
    let mut z = *state;
    z = (z ^ (z >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    z = (z ^ (z >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
    z ^ (z >> 31)
}

fn lower<'a>(
    declarations: &Declarations<'a>,
    lines: &LineIndex,
    assertion: Pair<'a, Rule>,
    options: &TestOptions,
) -> Result<Assertion, TestError> {
    let mut parts = assertion.clone().into_inner();
    let (chain, sink) = match (
        parts.next(),
        parts.next().and_then(|p| p.into_inner().next()),
    ) {
        (Some(chain), Some(sink)) => (chain, sink),
        _ => return Err(TestError::at(&assertion, "incomplete assertion")),
    };
    let position = lines.line_col(sink.as_span().start(), ColumnUnit::Chars);
    let argument = sink.clone().into_inner().next();

    let mut program = Program::default();
    let mut stream = program.chain(declarations, chain, options)?;
    let (check, other) = match (sink.as_rule(), argument) {
        (Rule::expect_count, Some(n)) => {
            let n = n
                .as_str()
                .parse()
                .map_err(|_| TestError::at(&n, "the count is too large"))?;
            (Check::Count(n), None)
        }
        (Rule::expect_eq, Some(chain)) => {
            let mut other = Program::default();
            let other_stream = other.chain(declarations, chain, options)?;
            let rendered = other.render(declarations, &other_stream);
            (Check::Eq(rendered), other.exhaustive)
        }
        (rule @ (Rule::expect_all | Rule::expect_none), Some(predicate)) => {
            let name = predicate.as_str();
            let signature = declarations
                .predicates
                .get(name)
                .filter(|(_, returns)| returns == "bool");
            let Some((param, _)) = signature else {
                return Err(TestError::at(
                    &predicate,
                    format!("`{name}` must be a function in this file with one parameter that returns bool"),
                ));
            };
            let (item_type, argument) = match param.strip_prefix('&') {
                Some(item_type) => (item_type.trim(), "&item"),
                None => (param.as_str(), "item"),
            };
            // The item breaks the assertion when this holds.
            let breaks = if rule == Rule::expect_all { "!" } else { "" };
            program.functions.push(format!(
                "fn marigold_check(item: {item_type}) -> Option<String> {{ let shown = format!(\"{{:?}}\", item); if {breaks}{name}({argument}) {{ Some(shown) }} else {{ None }} }}"
            ));
            stream.push_str(".map(marigold_check)");
            (Check::Predicate, None)
        }
        _ => return Err(TestError::at(&sink, "unknown assertion")),
    };

    let exhaustive = match (program.exhaustive, other) {
        (Some(a), Some(b)) => Some(a && b),
        (a, b) => a.or(b),
    };
    let rendered = program.render(declarations, &stream);
    for generated in std::iter::once(&rendered).chain(match &check {
        Check::Eq(other) => Some(other),
        _ => None,
    }) {
        crate::marigold_parse(generated).map_err(|e| TestError::at(&assertion, e.0))?;
    }

    Ok(Assertion {
        line: position.line,
        column: position.column,
        check,
        program: rendered,
        exhaustive,
    })
}

/// A Rust `main.rs` that runs the tests and exits with status 1 if any fails.
///
/// It needs the `marigold` crate with `tokio` and `io`, and `tokio`.
pub fn harness(cases: &[TestCase], seed: u64) -> String {
    let mut out = String::from(HARNESS_PRELUDE);
    let mut runs = String::new();
    for (t, case) in cases.iter().enumerate() {
        let mut body = String::new();
        for (a, assertion) in case.assertions.iter().enumerate() {
            let function = format!("assertion_{t}_{a}");
            let program = &assertion.program;
            let check = match &assertion.check {
                Check::Predicate => format!(
                    "let items = marigold::m!({program}).await.collect::<Vec<Option<String>>>().await;\n\
                     match items.into_iter().enumerate().find_map(|(at, item)| item.map(|item| (at, item))) {{\n\
                     Some((at, item)) => Err(format!(\"item {{at}} is {{item}}\")),\n\
                     None => Ok(()),\n}}\n"
                ),
                Check::Count(expected) => format!(
                    "let found = marigold::m!({program}).await.collect::<Vec<_>>().await.len() as u64;\n\
                     if found == {expected} {{ Ok(()) }} else {{ Err(format!(\"expected {expected} items, found {{found}}\")) }}\n"
                ),
                Check::Eq(other) => format!(
                    "let left = marigold::m!({program}).await.map(|i| format!(\"{{i:?}}\")).collect::<Vec<_>>().await;\n\
                     let right = marigold::m!({other}).await.map(|i| format!(\"{{i:?}}\")).collect::<Vec<_>>().await;\n\
                     compare(&left, &right)\n"
                ),
            };
            out.push_str(&format!(
                "async fn {function}() -> Result<(), String> {{\n{check}}}\n"
            ));
            let sampled = match assertion.exhaustive {
                Some(false) => format!(" (sampled, --seed {seed})"),
                _ => String::new(),
            };
            let label = format!("line {}:{}{sampled}", assertion.line, assertion.column);
            body.push_str(&format!(
                "failures.extend(run({function}()).await.err().map(|e| format!(\"{{}}: {{e}}\", {label:?})));\n"
            ));
        }
        let name = &case.name;
        runs.push_str(&format!(
            "{{ let mut failures: Vec<String> = Vec::new();\n{body}failed += report({name:?}, &failures); }}\n"
        ));
    }
    let total = cases.len();
    out.push_str(&format!(
        "#[tokio::main]\nasync fn main() {{\ncount_panics();\nlet mut failed = 0usize;\n{runs}\
         println!(\"{{}} passed, {{failed}} failed\", {total} - failed);\n\
         if failed > 0 {{ std::process::exit(1); }}\n}}\n"
    ));
    out
}

// A panic on a spawned task only ends its stream, which would let an assertion
// pass on the items that are left, so every panic fails the assertion.
const HARNESS_PRELUDE: &str = r#"#![allow(unused)]
use ::marigold::marigold_impl::futures::{FutureExt, StreamExt};
use std::sync::atomic::{AtomicUsize, Ordering};

static PANICS: AtomicUsize = AtomicUsize::new(0);

fn count_panics() {
    let report = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |info| {
        PANICS.fetch_add(1, Ordering::SeqCst);
        report(info);
    }));
}

async fn run(
    assertion: impl std::future::Future<Output = Result<(), String>>,
) -> Result<(), String> {
    let before = PANICS.load(Ordering::SeqCst);
    let result = std::panic::AssertUnwindSafe(assertion).catch_unwind().await;
    if PANICS.load(Ordering::SeqCst) != before {
        return Err("panicked".to_string());
    }
    result.unwrap_or_else(|_| Err("panicked".to_string()))
}

fn compare(left: &[String], right: &[String]) -> Result<(), String> {
    match left.iter().zip(right).position(|(l, r)| l != r) {
        Some(at) => Err(format!("item {at} is {}, expected {}", left[at], right[at])),
        None if left.len() == right.len() => Ok(()),
        None => Err(format!("found {} items, expected {}", left.len(), right.len())),
    }
}

fn report(name: &str, failures: &[String]) -> usize {
    if failures.is_empty() {
        println!("ok   {name}");
        0
    } else {
        println!("FAIL {name}");
        for failure in failures {
            println!("     {failure}");
        }
        1
    }
}
"#;

#[cfg(test)]
mod unit {
    use super::*;

    fn one(src: &str) -> Assertion {
        tests(src, &TestOptions::default())
            .unwrap()
            .remove(0)
            .assertions
            .remove(0)
    }

    fn error(src: &str) -> String {
        tests(src, &TestOptions::default()).unwrap_err().message
    }

    #[test]
    fn test_blocks_generate_no_program_code() {
        let program = "fn f(x: i32) -> i32 { x }\nrange(0, 3).map(f).return";
        let with_test = format!("{program}\ntest \"t\" {{ range(0, 3).expect_count(3) }}");
        assert_eq!(
            crate::marigold_parse(&with_test).unwrap(),
            crate::marigold_parse(program).unwrap()
        );
    }

    #[test]
    fn an_assertion_keeps_only_the_variables_it_reads() {
        let src = "a = range(0, 3)\nb = a\nc = range(0, 9)\ntest \"t\" { b.expect_count(3) }";
        assert_eq!(one(src).program, "a = range(0, 3)\nb = a\nb.return");
    }

    #[test]
    fn small_types_are_exhaustive() {
        let src = "test \"t\" { any(int[-2, 2]).expect_count(5) }";
        let assertion = one(src);
        assert_eq!(assertion.exhaustive, Some(true));
        assert!(assertion.program.contains("[-2, -1, 0, 1, 2]"));
        assert!(assertion.program.contains("-> i8"));
    }

    #[test]
    fn large_types_are_sampled_with_their_edges() {
        let options = TestOptions { cases: 16, seed: 7 };
        let (values, exhaustive) = choose(-1000, 1000, &options);
        assert!(!exhaustive);
        assert_eq!(values.len(), 16);
        for edge in [-1000, -999, -1, 0, 1, 999, 1000] {
            assert!(values.contains(&edge), "{edge} is missing from {values:?}");
        }
        assert!(values.windows(2).all(|w| w[0] < w[1]));
        assert_eq!(choose(-1000, 1000, &options).0, values);
    }

    #[test]
    fn the_widest_type_does_not_overflow() {
        let (values, exhaustive) = choose(i128::MIN, i128::MAX, &TestOptions::default());
        assert!(!exhaustive);
        assert_eq!(values.len(), 1024);
    }

    #[test]
    fn mistakes_are_reported() {
        assert!(error("test \"t\" { nothing.expect_count(0) }").contains("no stream variable"));
        assert!(error("test \"t\" { range(0, 1).expect_all(p) }").contains("must be a function"));
        assert!(error("test \"t\" { }").contains("asserts nothing"));
        assert!(error(
            "test \"t\" { range(0, 1).expect_count(1) }\ntest \"t\" { range(0, 1).expect_count(1) }"
        )
        .contains("two tests"));
        assert!(error("test \"t\" { any(int[3, 1]).expect_count(0) }").contains("above"));
    }

    #[test]
    fn check_reports_an_invalid_test() {
        let diagnostics = crate::marigold_check("test \"t\" { range(0, 1).expect_all(p) }");
        let errors: Vec<_> = diagnostics.iter().filter(|d| d.is_error()).collect();
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].code, "invalid-test");
    }

    #[test]
    fn assertion_sinks_are_only_allowed_in_tests() {
        assert!(crate::marigold_parse("range(0, 1).expect_count(1)").is_err());
    }
}
