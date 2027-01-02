#[cfg(feature = "cli")]
use anyhow::Result;
#[cfg(feature = "cli")]
use clap::{Args as ClapArgs, Parser, Subcommand, ValueEnum};

#[cfg(all(feature = "cli", not(target_family = "wasm")))]
mod build_job;

#[cfg(feature = "cli")]
#[derive(ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
enum CheckFormat {
    #[default]
    Human,
    Json,
}

#[cfg(feature = "cli")]
#[derive(ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
enum EmitFormat {
    #[default]
    Rust,
    Json,
    Html,
}

#[cfg(feature = "cli")]
#[derive(ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
enum BuildFormat {
    #[default]
    Human,
    Json,
}

#[cfg(feature = "cli")]
#[derive(ValueEnum, Clone, Copy, Debug, Default, PartialEq, Eq)]
enum ColorChoice {
    #[default]
    Auto,
    Always,
    Never,
}

/// Parses one diagnostic id of `--only`: `d` and a number, nothing else.
#[cfg(feature = "cli")]
fn parse_diagnostic_id(text: &str) -> Result<String, String> {
    match text.strip_prefix('d') {
        Some(digits) if !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit()) => {
            Ok(text.to_string())
        }
        _ => Err(format!(
            "`{text}` is not a diagnostic id (an id is `d` and a number, like `d1`; \
             separate several with commas, without blanks)"
        )),
    }
}

/// Parses `--detail`: a level name or the number 0 to 3.
#[cfg(feature = "cli")]
fn parse_detail(text: &str) -> Result<marigold_grammar::report::Detail, String> {
    marigold_grammar::report::Detail::parse(text).ok_or_else(|| {
        format!("`{text}` is not a detail level (use summary, snippet, context, raw, or 0 to 3)")
    })
}

/// Parses `--limit`: a non-negative integer written with digits only.
#[cfg(feature = "cli")]
fn parse_limit(text: &str) -> Result<usize, String> {
    if text.is_empty() || !text.bytes().all(|b| b.is_ascii_digit()) {
        return Err(format!("`{text}` is not a non-negative integer"));
    }
    text.parse()
        .map_err(|_| format!("`{text}` is too large for a limit"))
}

/// How `build` and `run` report the diagnostics of the compiler. The flags are the ones the hints
/// of the report print (`marigold_grammar::report::flags`), so a printed hint runs as printed.
#[cfg(feature = "cli")]
#[derive(ClapArgs, Debug, Clone, Default, PartialEq, Eq)]
struct ReportArgs {
    /// Show only these diagnostics, by id (`d1,d3`); ids are numbered in the report.
    #[arg(long, value_name = "IDS", value_delimiter = ',', value_parser = parse_diagnostic_id)]
    only: Vec<String>,

    /// How much of each diagnostic to show: summary, snippet (the source line and marks), context
    /// (adds notes, suggestions and the generated Rust), raw (adds rustc's own text), or 0 to 3.
    /// The default is snippet (summary for `build --format json`).
    #[arg(long, value_name = "LEVEL", value_parser = parse_detail)]
    detail: Option<marigold_grammar::report::Detail>,

    /// How many diagnostics to show in full (default 3).
    #[arg(long, value_name = "N", value_parser = parse_limit)]
    limit: Option<usize>,

    /// Also show the diagnostics that only describe generated glue code.
    #[arg(long, default_value_t = false)]
    show_noise: bool,

    /// Colour the report: `auto` colours when stderr is a terminal, `NO_COLOR` is unset and
    /// `TERM` is not `dumb`.
    #[arg(long, value_enum, default_value_t = ColorChoice::Auto)]
    color: ColorChoice,
}

#[cfg(feature = "cli")]
#[derive(Subcommand, Debug)]
enum MarigoldCommand {
    /// Compile the program and run it.
    ///
    /// The program's own output is the only thing on stdout, so the command can be used in
    /// pipes. Compile errors are reported on stderr in terms of the Marigold program, and the
    /// exit status is 1 for a program that does not compile, 2 when marigold or cargo fails,
    /// and otherwise the exit status of the program (so a program that itself exits with 1 or
    /// 2 looks like one of those; a panic exits with 101 and is not mapped to the Marigold
    /// source).
    Run {
        /// Disables optimizations to speed up compilation.
        #[arg(short, long, default_value_t = false)]
        unoptimized: bool,

        #[command(flatten)]
        report: ReportArgs,

        /// Path of the Marigold file to read
        file: Option<String>,
    },
    /// Compile the program without running it and report what the compiler says about it.
    ///
    /// Writes the generated Rust to `~/.marigold/<program>/src/gen.rs` (byte for byte what
    /// `marigold emit` prints), compiles it with cargo and maps every diagnostic back to the
    /// Marigold program. The report is on stderr; with `--format json` stdout holds exactly
    /// one JSON document, or nothing when the build failed without a diagnostic about the
    /// program or the program has a syntax error (which is reported on stderr as `marigold
    /// check` reports it, and the build does not start). Exits 0 when the program compiles, 1
    /// when it does not, 2 when the input cannot be read or cargo fails for another reason.
    Build {
        /// Disables optimizations to speed up compilation.
        #[arg(short, long, default_value_t = false)]
        unoptimized: bool,

        /// Output format of the report
        #[arg(long, value_enum, default_value_t = BuildFormat::Human)]
        format: BuildFormat,

        #[command(flatten)]
        report: ReportArgs,

        /// Path of the Marigold file to read
        file: Option<String>,
    },
    /// Install a Marigold program as an executable using Cargo.
    Install {
        /// Path of the Marigold file to read
        file: Option<String>,
    },
    /// Uninstall a Marigold program as an executable using Cargo.
    Uninstall {
        /// Path of the Marigold file to read
        file: Option<String>,
    },
    /// Clean the cache for the passed file.
    Clean {
        /// Path of the Marigold file to read
        file: Option<String>,
    },
    /// Clean all Marigold caches for this user.
    CleanAll,
    /// Statically analyze program complexity.
    Analyze {
        /// Path of the Marigold file to read
        file: Option<String>,
    },
    /// Check a program for diagnostics without running it. Exits 1 if any
    /// error is found and 2 if the input cannot be read. JSON ranges are byte
    /// offsets into the unmodified input.
    Check {
        /// Output format
        #[arg(long, value_enum, default_value_t = CheckFormat::Human)]
        format: CheckFormat,

        /// Path of the Marigold file to read
        file: Option<String>,
    },
    /// Print the Rust code generated from a program, with a source map, or as a web page.
    ///
    /// With `--format rust` (the default) prints the Rust code the `m!` macro generates
    /// for the program (without the braces `m!` wraps around it). With `--format json`
    /// prints one JSON document with the program, the Rust code and a list of segments,
    /// each mapping an expression of the program to the code generated for it. With
    /// `--format html` prints one self-contained web page (no network, no other file) that
    /// shows the program next to the generated code with syntax highlighting; selecting or
    /// pointing at code on one side marks the matching code on the other, and
    /// `#seg=N`, `#src=A-B` and `#gen=A-B` in the address link to a segment or a byte range.
    /// The page title is the name of FILE without its extension.
    ///
    /// `marigold build` and `marigold run` compile exactly this output (they write it to
    /// `gen.rs` and include it), so a compiler error is reported in terms of your program.
    /// The generated code depends on the build features of this tool. `cargo install
    /// marigold -F cli` builds the grammar with the `io` feature, which is what the `m!`
    /// macro has, so the output is what `m!()` generates for the same program. A tool built
    /// with `-F cli,tokio` or `-F cli,async-std` prints different, parallel code that
    /// `m!()` never generates; `build` and `run` compile the printed code either way. The
    /// JSON document lists the features in effect under `features`.
    ///
    /// To compile the output yourself, write it to a file next to the `main.rs` of a
    /// project that depends on marigold with the features `tokio` and `io`, and run it
    /// with `let _ = include!("gen.rs").await;` inside `#[tokio::main] async fn main()`.
    ///
    /// Offsets are byte offsets into the text of FILE as it is on disk (nothing is
    /// trimmed and line endings are kept). They do not refer to the re-spaced
    /// TokenStream that `m!()` sees. Lines and columns are 1-based and columns count
    /// Unicode scalar values, like rustc.
    ///
    /// Stdout is either a complete document or empty. If the program does not compile,
    /// the errors are printed to stderr as `marigold check` prints them (as its JSON
    /// array with `--format json`) and the exit code is 1. Exits 2 if the input cannot
    /// be read. Without FILE, the program is read from stdin; a file named `-` is not
    /// stdin.
    Emit {
        /// Output format
        #[arg(long, value_enum, default_value_t = EmitFormat::Rust)]
        format: EmitFormat,

        /// Path of the Marigold file to read
        file: Option<String>,
    },
}

#[cfg(feature = "cli")]
#[derive(Parser, Debug)]
#[command(author, version, about, long_about = None)]
struct Args {
    /// Command to run
    #[command(subcommand)]
    command: Option<MarigoldCommand>,
}

#[cfg(not(feature = "cli"))]
fn main() {
    eprintln!("Marigold needs to be installed with the cli feature (`cargo install --force marigold -F cli`)");
}

#[cfg(feature = "cli")]
fn get_file_name_argument(args: &Args) -> Option<String> {
    use MarigoldCommand::*;

    match &args.command {
        Some(Run { file, .. }) => file.clone(),
        Some(Build { file, .. }) => file.clone(),
        Some(Install { file }) => file.clone(),
        Some(Uninstall { file }) => file.clone(),
        Some(Clean { file }) => file.clone(),
        Some(Analyze { file }) => file.clone(),
        Some(Check { format: _, file }) => file.clone(),
        Some(Emit { format: _, file }) => file.clone(),
        Some(CleanAll) => None,
        None => None,
    }
}

/// Read the program from `file`, or from stdin if there is none, exactly as it is
/// (no trimming, so byte offsets index the file on disk). On failure, prints the error
/// and returns `None`; the caller exits with status 2.
#[cfg(feature = "cli")]
fn read_source(file: Option<&str>) -> Option<String> {
    use std::io::Read;

    let source = match file {
        Some(path) => std::fs::read_to_string(path),
        None => {
            let mut buf = String::new();
            std::io::stdin()
                .lock()
                .read_to_string(&mut buf)
                .map(|_| buf)
        }
    };
    match source {
        Ok(source) => Some(source),
        Err(e) => {
            eprintln!("error: could not read {}: {e}", file.unwrap_or("<stdin>"));
            None
        }
    }
}

/// One line per diagnostic, `path:line:column: severity[code]: message`, followed by
/// an indented `help:` line if it has one. Columns count Unicode scalar values.
#[cfg(feature = "cli")]
fn render_human(
    path: &str,
    source: &str,
    diagnostics: &[marigold_grammar::diagnostics::Diagnostic],
) -> String {
    use marigold_grammar::line_index::{ColumnUnit, LineIndex};
    use std::fmt::Write;

    let index = LineIndex::new(source);
    let mut out = String::new();
    for d in diagnostics {
        let position = index.line_col(d.range.start, ColumnUnit::Chars);
        let _ = writeln!(
            out,
            "{path}:{}:{}: {}[{}]: {}",
            position.line,
            position.column,
            d.severity.as_str(),
            d.code,
            d.message
        );
        if d.code == "syntax-error" {
            out.push_str(&source_excerpt(source, &index, d.range.start, d.range.end));
        }
        if let Some(help) = &d.help {
            let _ = writeln!(out, "  help: {help}");
        }
    }
    out
}

/// Widest part of a source line shown in an excerpt, in characters.
#[cfg(feature = "cli")]
const EXCERPT_WIDTH: usize = 100;

/// The source line that holds byte offset `start`, numbered, and under it carets for the part
/// of `start..end` on that line (one caret for an empty range). Tabs and control characters
/// become one space so the carets line up; a line longer than [`EXCERPT_WIDTH`] is cut around
/// the range and the cut ends are marked with `...`.
#[cfg(feature = "cli")]
fn source_excerpt(
    source: &str,
    index: &marigold_grammar::line_index::LineIndex<'_>,
    start: usize,
    end: usize,
) -> String {
    use marigold_grammar::line_index::ColumnUnit;

    let position = index.line_col(start, ColumnUnit::Chars);
    let Some(line_range) = index.line_range(position.line) else {
        return String::new();
    };
    let line = source[line_range.start..line_range.end].trim_end_matches(['\n', '\r']);
    let chars: Vec<char> = line
        .chars()
        .map(|c| if c.is_control() { ' ' } else { c })
        .collect();
    let column = (position.column - 1).min(chars.len());
    let on_line = end.min(line_range.start + line.len()).saturating_sub(start);
    let length = source
        .get(start..start + on_line)
        .map_or(1, |text| text.chars().count())
        .max(1);
    let from = column.saturating_sub(EXCERPT_WIDTH / 2);
    let to = (from + EXCERPT_WIDTH).min(chars.len());
    let shown: String = chars[from..to].iter().collect();
    let (before, after) = (
        if from > 0 { "..." } else { "" },
        if to < chars.len() { "..." } else { "" },
    );
    let number = position.line.to_string();
    let gutter = " ".repeat(number.len());
    let carets = "^".repeat(length.min(to.saturating_sub(column)).max(1));
    format!(
        "{gutter} |\n{number} | {before}{shown}{after}\n{gutter} | {}{carets}\n",
        " ".repeat(before.len() + column - from)
    )
}

#[cfg(feature = "cli")]
fn run_check(format: CheckFormat, file: Option<&str>) -> i32 {
    let Some(source) = read_source(file) else {
        return 2;
    };

    let diagnostics = marigold_grammar::marigold_check(&source);

    match format {
        CheckFormat::Json => match serde_json::to_string_pretty(&diagnostics) {
            Ok(json) => println!("{json}"),
            Err(e) => {
                eprintln!("error: could not serialize diagnostics: {e}");
                return 2;
            }
        },
        CheckFormat::Human => {
            let path = file.unwrap_or("<stdin>");
            print!("{}", render_human(path, &source, &diagnostics));
        }
    }

    i32::from(diagnostics.iter().any(|d| d.is_error()))
}

/// Longest message printed for a program that `marigold check` would not look at.
#[cfg(feature = "cli")]
const MAX_SUMMARY_BYTES: usize = 2048;

/// `(line, column, byte offset, message)` for the parse error pest reported as `message`:
/// the position it names (` --> line:column`, columns in characters; `1:1` / 0 if there is
/// none), its last line (`= expected ...`) and no excerpt of the program. At most
/// [`MAX_SUMMARY_BYTES`] long, control characters other than newlines escaped.
#[cfg(feature = "cli")]
fn summarize_parse_error(source: &str, message: &str) -> (usize, usize, usize, String) {
    use marigold_grammar::line_index::{ColumnUnit, LineIndex};

    let position = message.split_once(" --> ").and_then(|(_, rest)| {
        let (line, rest) = rest.split_once(':')?;
        let column = rest.split(|c: char| !c.is_ascii_digit()).next()?;
        Some((line.parse::<usize>().ok()?, column.parse::<usize>().ok()?))
    });
    let (line, column, offset) = position
        .and_then(|(line, column)| {
            let offset = LineIndex::new(source).offset(line, column, ColumnUnit::Chars)?;
            Some((line, column, offset))
        })
        .unwrap_or((1, 1, 0));

    let summary = match message.rsplit_once("\n  = ") {
        Some((_, expected)) => format!("Parse error: {expected}"),
        None => message.to_string(),
    };
    let mut safe = String::new();
    for c in summary.chars() {
        let escaped = if c.is_control() && c != '\n' {
            c.escape_debug().to_string()
        } else {
            c.to_string()
        };
        if safe.len() + escaped.len() > MAX_SUMMARY_BYTES {
            safe.push_str(" [message truncated]");
            break;
        }
        safe.push_str(&escaped);
    }
    (line, column, offset, safe)
}

/// Print why `source` did not compile to stderr, as `marigold check` would (errors
/// only), and return the exit status.
#[cfg(feature = "cli")]
fn report_emit_failure(
    format: EmitFormat,
    path: &str,
    source: &str,
    parse_error: &marigold_grammar::parser::MarigoldParseError,
) -> i32 {
    use marigold_grammar::diagnostics::MAX_CHECK_INPUT_BYTES;

    let errors: Vec<_> = if source.len() <= MAX_CHECK_INPUT_BYTES {
        marigold_grammar::marigold_check(source)
            .into_iter()
            .filter(|d| d.is_error())
            .collect()
    } else {
        Vec::new()
    };

    let (line, column, offset, message) = summarize_parse_error(source, &parse_error.0);
    let rendered = match format {
        EmitFormat::Rust | EmitFormat::Html if errors.is_empty() => {
            format!("{path}:{line}:{column}: error[syntax-error]: {message}\n")
        }
        EmitFormat::Rust | EmitFormat::Html => render_human(path, source, &errors),
        EmitFormat::Json => {
            if errors.is_empty() {
                let message = serde_json::Value::String(message).to_string();
                format!(
                    "[\n  {{\n    \"range\": {{\n      \"start\": {offset},\n      \"end\": {offset}\n    }},\n    \
                     \"severity\": \"error\",\n    \"code\": \"syntax-error\",\n    \
                     \"message\": {message}\n  }}\n]\n"
                )
            } else {
                match serde_json::to_string_pretty(&errors) {
                    Ok(json) => format!("{json}\n"),
                    Err(e) => {
                        eprintln!("error: could not serialize diagnostics: {e}");
                        return 2;
                    }
                }
            }
        }
    };
    eprint!("{rendered}");
    1
}

/// Write `bytes` to stdout. A reader that goes away early (`marigold emit f | head`)
/// is not an error.
#[cfg(feature = "cli")]
fn write_stdout(bytes: &[u8]) -> i32 {
    use std::io::Write;

    let mut stdout = std::io::stdout().lock();
    match stdout.write_all(bytes).and_then(|()| stdout.flush()) {
        Ok(()) => 0,
        Err(e) if e.kind() == std::io::ErrorKind::BrokenPipe => 0,
        Err(e) => {
            eprintln!("error: could not write to stdout: {e}");
            2
        }
    }
}

/// The page title for a program read from `file`: its name without the extension.
#[cfg(feature = "cli")]
fn file_title(file: Option<&str>) -> Option<String> {
    let stem = std::path::Path::new(file?).file_stem()?;
    Some(stem.to_string_lossy().into_owned())
}

#[cfg(feature = "cli")]
fn run_emit(format: EmitFormat, file: Option<&str>) -> i32 {
    let Some(source) = read_source(file) else {
        return 2;
    };

    let program = match marigold_grammar::marigold_generate(&source) {
        Ok(program) => program,
        Err(e) => {
            return report_emit_failure(format, file.unwrap_or("<stdin>"), &source, &e);
        }
    };

    match format {
        EmitFormat::Rust => write_stdout(program.rust.as_bytes()),
        EmitFormat::Json => {
            let document =
                marigold_grammar::emit::EmitDocument::new(&source, &program.rust, &program.map);
            match serde_json::to_string_pretty(&document) {
                Ok(json) => write_stdout(format!("{json}\n").as_bytes()),
                Err(e) => {
                    eprintln!("error: could not serialize the document: {e}");
                    2
                }
            }
        }
        EmitFormat::Html => {
            let document =
                marigold_grammar::emit::EmitDocument::new(&source, &program.rust, &program.map);
            let options = file_title(file)
                .map(|title| marigold_grammar::viewer::ViewerOptions::new().with_title(title))
                .unwrap_or_default();
            write_stdout(marigold_grammar::viewer::render_html_with(&document, &options).as_bytes())
        }
    }
}

#[cfg(feature = "cli")]
const MAIN_PRELUDE: &str = r#"#![allow(dead_code)]
trait MarigoldFinish {
    type Item;
    fn items(self) -> ::std::pin::Pin<Box<dyn ::marigold::marigold_impl::futures::Stream<Item = Self::Item>>>;
}

impl MarigoldFinish for () {
    type Item = ();
    fn items(self) -> ::std::pin::Pin<Box<dyn ::marigold::marigold_impl::futures::Stream<Item = ()>>> {
        Box::pin(::marigold::marigold_impl::futures::stream::empty())
    }
}

impl<T: 'static> MarigoldFinish
    for ::marigold::marigold_impl::futures::stream::SelectAll<
        ::std::pin::Pin<Box<dyn ::marigold::marigold_impl::futures::Stream<Item = T>>>,
    >
{
    type Item = T;
    fn items(self) -> ::std::pin::Pin<Box<dyn ::marigold::marigold_impl::futures::Stream<Item = T>>> {
        Box::pin(self)
    }
}

struct MarigoldJson<'a, T>(&'a T);

trait MarigoldJsonArray {
    fn json_line(&self) -> String;
}
impl<'a, T: ::marigold::marigold_impl::serde::Serialize, const N: usize> MarigoldJsonArray for &&MarigoldJson<'a, [T; N]> {
    fn json_line(&self) -> String {
        ::serde_json::to_string(&self.0[..]).expect("could not serialize a returned item as JSON")
    }
}

trait MarigoldJsonNestedArray {
    fn json_line(&self) -> String;
}
impl<'a, T: ::marigold::marigold_impl::serde::Serialize, const M: usize, const N: usize> MarigoldJsonNestedArray for &MarigoldJson<'a, [[T; M]; N]> {
    fn json_line(&self) -> String {
        let rows: Vec<&[T]> = self.0.iter().map(|row| &row[..]).collect();
        ::serde_json::to_string(&rows).expect("could not serialize a returned item as JSON")
    }
}

trait MarigoldJsonSerialize {
    fn json_line(&self) -> String;
}
impl<'a, T: ::marigold::marigold_impl::serde::Serialize> MarigoldJsonSerialize for MarigoldJson<'a, T> {
    fn json_line(&self) -> String {
        ::serde_json::to_string(self.0).expect("could not serialize a returned item as JSON")
    }
}

macro_rules! marigold_print_json {
    ($item:expr) => {{
        use ::std::io::Write;
        let line = (&&&MarigoldJson(&$item)).json_line();
        if let Err(error) = writeln!(::std::io::stdout().lock(), "{}", line) {
            if error.kind() == ::std::io::ErrorKind::BrokenPipe {
                ::std::process::exit(0);
            }
            panic!("failed printing to stdout: {}", error);
        }
    }};
}
"#;

#[cfg(feature = "cli")]
fn program_main_source(program_contents: &str) -> String {
    format!(
        "{MAIN_PRELUDE}\n#[tokio::main] async fn main() {{ use ::marigold::marigold_impl::futures::StreamExt; let mut items = MarigoldFinish::items(marigold::m!({program_contents}\n).await); while let Some(item) = items.next().await {{ marigold_print_json!(item); }} }}"
    )
}

#[cfg(feature = "cli")]
fn main() -> Result<()> {
    use MarigoldCommand::*;

    let args = Args::parse();

    if let Some(Check { format, file }) = &args.command {
        std::process::exit(run_check(*format, file.as_deref()));
    }
    if let Some(Emit { format, file }) = &args.command {
        std::process::exit(run_emit(*format, file.as_deref()));
    }

    if let Some(Analyze { file }) = &args.command {
        return run_analyze(file.as_deref());
    }

    run_cargo_command(args)
}

#[cfg(all(feature = "cli", not(target_family = "wasm")))]
fn marigold_dependency(workspace_path: Option<&str>, version: &str) -> String {
    match workspace_path {
        Some(path) => format!(
            r#"marigold = {{ path = {}, features = ["tokio", "io"]}}"#,
            serde_json::Value::from(path)
        ),
        None => format!(r#"marigold = {{ version = "={version}", features = ["tokio", "io"]}}"#),
    }
}

#[cfg(feature = "cli")]
fn run_analyze(file: Option<&str>) -> Result<()> {
    let program_contents = match file {
        Some(path) => std::fs::read_to_string(path)?,
        None => std::io::read_to_string(std::io::stdin())?,
    };
    let result = marigold_grammar::marigold_analyze(program_contents.trim())
        .map_err(|e| anyhow::anyhow!("{}", e))?;
    println!("{}", serde_json::to_string_pretty(&result)?);
    Ok(())
}

#[cfg(all(feature = "cli", target_family = "wasm"))]
fn run_cargo_command(_args: Args) -> Result<()> {
    anyhow::bail!(
        "this command needs cargo, which cannot be started from WebAssembly; use `analyze`, `check` or `emit`"
    )
}

/// The directory that holds the generated projects (`~/.marigold`), as an absolute path, or the
/// message for a machine where the home directory is not known.
#[cfg(all(feature = "cli", not(target_family = "wasm")))]
fn marigold_cache_directory() -> std::result::Result<std::path::PathBuf, String> {
    cache_directory_in(home::home_dir())
}

#[cfg(all(feature = "cli", not(target_family = "wasm")))]
fn cache_directory_in(
    home: Option<std::path::PathBuf>,
) -> std::result::Result<std::path::PathBuf, String> {
    let home = home.filter(|h| !h.as_os_str().is_empty()).ok_or_else(|| {
        "error: could not locate your home directory (set HOME); marigold keeps the projects it \
         builds in ~/.marigold\n"
            .to_string()
    })?;
    let home = std::path::absolute(&home).map_err(|e| {
        format!(
            "error: could not make the home directory {} absolute: {e}\n",
            home.display()
        )
    })?;
    Ok(home.join(".marigold"))
}

/// The name of the cargo package (and of its directory in the cache) that a program is built as:
/// the snake-cased file stem, or `marigold_program` without a file. Always a name cargo accepts.
#[cfg(all(feature = "cli", not(target_family = "wasm")))]
fn program_name(file: Option<&str>) -> String {
    use convert_case::{Case, Casing};

    let mut file_name = match file {
        Some(path) => {
            let stem = std::path::Path::new(path)
                .file_stem()
                .and_then(|s| s.to_str())
                .unwrap_or("marigold_program");
            if stem.len() > 1 {
                stem.to_string()
            } else {
                "marigold_program".to_string()
            }
        }
        None => "marigold_program".to_string(),
    };

    file_name = file_name.to_case(Case::Snake);
    file_name = file_name
        .strip_prefix("_")
        .map(|s| s.to_string())
        .unwrap_or(file_name);
    file_name = file_name
        .strip_suffix("_")
        .map(|s| s.to_string())
        .unwrap_or(file_name);
    build_job::package_name(&file_name)
}

/// The manifest of the project a program is built in.
///
/// The empty `[workspace]` table detaches the project from any workspace that contains
/// `~/.marigold`: cargo would refuse to build it and rustc's file names would be relative to
/// the wrong directory.
#[cfg(all(feature = "cli", not(target_family = "wasm")))]
fn manifest_source(program_name: &str, marigold_dep: &str) -> String {
    const RUST_EDITION: &str = "2021";

    format!(
        r#"[package]
name = "{program_name}"
edition = "{RUST_EDITION}"
version = "0.0.1"

[dependencies]
serde = "1"
serde_json = "1"
tokio = {{ version = "1", features = ["full"]}}
{marigold_dep}

[workspace]
        "#
    )
}

/// The `marigold` dependency line of a generated manifest.
#[cfg(all(feature = "cli", not(target_family = "wasm")))]
fn marigold_dependency_line() -> String {
    const MARIGOLD_VERSION: &str = env!("CARGO_PKG_VERSION");

    marigold_dependency(
        std::env::var("MARIGOLD_WORKSPACE_PATH").ok().as_deref(),
        MARIGOLD_VERSION,
    )
}

#[cfg(all(feature = "cli", not(target_family = "wasm")))]
fn run_cargo_command(args: Args) -> Result<()> {
    use MarigoldCommand::*;

    use std::io;
    use std::io::Read;

    let marigold_cache_directory =
        match build_job::cache_directory_or_exit_code(marigold_cache_directory()) {
            Ok(directory) => directory,
            Err(code) => std::process::exit(code),
        };

    let file_name_argument = get_file_name_argument(&args);
    let program_name = program_name(file_name_argument.as_deref());
    let program_project_dir = marigold_cache_directory.join(&program_name);

    let command = match args.command {
        Some(Run {
            unoptimized,
            report,
            file,
        }) => {
            std::process::exit(build_job::execute(&build_job::Job {
                file: file.as_deref(),
                unoptimized,
                format: BuildFormat::Human,
                run: true,
                flags: report,
            }));
        }
        None => {
            std::process::exit(build_job::execute(&build_job::Job {
                file: None,
                unoptimized: false,
                format: BuildFormat::Human,
                run: true,
                flags: ReportArgs::default(),
            }));
        }
        Some(Build {
            unoptimized,
            format,
            report,
            file,
        }) => {
            std::process::exit(build_job::execute(&build_job::Job {
                file: file.as_deref(),
                unoptimized,
                format,
                run: false,
                flags: report,
            }));
        }
        Some(ref command) => match command {
            Run { .. } | Build { .. } => unreachable!("handled above"),
            Install { file: _ } => "install",
            Uninstall { file: _ } => std::process::exit(
                match build_job::run_cargo_to_completion(&["uninstall", &program_name]) {
                    Ok(status) => build_job::exit_code_of(&status),
                    Err(message) => {
                        eprint!("{message}");
                        2
                    }
                },
            ),
            Clean { file: _ } => {
                std::fs::remove_dir_all(&program_project_dir)?;
                std::process::exit(0);
            }
            CleanAll => {
                if marigold_cache_directory.exists() {
                    std::fs::remove_dir_all(&marigold_cache_directory)?;
                }
                std::process::exit(0);
            }
            Check { .. } => unreachable!("check is handled before cache setup"),
            Emit { .. } => unreachable!("emit is handled before cache setup"),
            Analyze { .. } => unreachable!("analyze is handled before cache setup"),
        },
    };

    let program_src_dir = program_project_dir.join("src");

    std::fs::create_dir_all(&program_src_dir)?;

    let program_contents = match file_name_argument {
        Some(path) => std::fs::read_to_string(&path)?.trim().to_string(),
        None => {
            let mut stdin = String::new();
            io::stdin().lock().read_to_string(&mut stdin)?;
            stdin.trim().to_string()
        }
    };

    std::fs::write(
        program_src_dir.join("main.rs"),
        program_main_source(&program_contents),
    )?;

    let manifest_path = program_project_dir.join("Cargo.toml");

    std::fs::write(
        &manifest_path,
        manifest_source(&program_name, &marigold_dependency_line()),
    )?;

    let exit_status = match build_job::run_cargo_to_completion(&[
        command,
        "--path",
        program_project_dir
            .to_str()
            .expect("Marigold could not parse cache manifest path as utf-8"),
    ]) {
        Ok(status) => status,
        Err(message) => {
            eprint!("{message}");
            std::process::exit(2);
        }
    };

    std::process::exit(build_job::exit_code_of(&exit_status));
}

#[cfg(all(test, feature = "cli"))]
mod wrapper_tests {
    use super::{program_main_source, MAIN_PRELUDE};

    #[test]
    fn wraps_the_program_verbatim_and_finishes_what_it_yields() {
        let program = "fn f(x: i32) -> i32 { { x } }\nrange(0, 2).map(f).return";
        let source = program_main_source(program);
        assert!(source.starts_with(MAIN_PRELUDE));
        assert_eq!(source.matches(program).count(), 1);
        let (before, after) = source.split_once(program).unwrap();
        let wrapper = &before[MAIN_PRELUDE.len()..];
        let main_at = wrapper.find("async fn main()").unwrap();
        assert!(wrapper[..main_at].contains("#[tokio::main]"));
        let finish_at = wrapper.find("MarigoldFinish::items(").unwrap();
        assert!(main_at < finish_at);
        assert!(wrapper.ends_with("marigold::m!("));
        assert!(after.starts_with("\n).await"));
        assert!(after.trim_end().ends_with('}'));
        let outside = format!("{wrapper}{after}");
        assert_eq!(outside.matches('{').count(), outside.matches('}').count());
        assert_eq!(outside.matches('(').count(), outside.matches(')').count());
    }

    #[test]
    fn a_line_comment_on_the_last_line_cannot_swallow_the_closing_parenthesis() {
        for program in [
            "range(0, 2).return // trailing",
            "range(0, 2).return\n// tail",
            "range(0, 2).return // trailing\n",
        ] {
            let source = program_main_source(program);
            let (_, after) = source.split_once(program).unwrap();
            assert!(after.starts_with("\n).await"), "{program:?}: {after:?}");
        }
    }

    #[test]
    fn braces_in_the_program_are_not_interpreted() {
        let program = "fn id(x: i32) -> i32 { let y = {x}; y }\nrange(0, 2).map(id).return";
        let source = program_main_source(program);
        assert!(source.contains(&format!("marigold::m!({program}\n).await")));
    }

    #[test]
    fn the_prelude_finishes_both_shapes_of_program_value() {
        assert!(MAIN_PRELUDE.contains("impl MarigoldFinish for () {"));
        assert!(MAIN_PRELUDE.contains("stream::SelectAll<"));
        assert!(MAIN_PRELUDE.contains("macro_rules! marigold_print_json"));
    }
}

#[cfg(all(test, feature = "cli"))]
mod summary_tests {
    use super::{source_excerpt, summarize_parse_error, EXCERPT_WIDTH, MAX_SUMMARY_BYTES};

    #[test]
    fn keeps_the_position_and_the_expectation_of_a_pest_message() {
        let message =
            "Parse error:  --> 3:9\n  |\n3 | range(0,\n  |         ^---\n  |\n  = expected free_text_literal or inclusive_marker";
        let source = "   \n\nrange(0,";
        assert_eq!(
            summarize_parse_error(source, message),
            (
                3,
                9,
                source.len(),
                "Parse error: expected free_text_literal or inclusive_marker".to_string()
            )
        );
    }

    #[test]
    fn counts_the_column_in_characters_not_bytes() {
        let message = "Parse error:  --> 1:5\n  |\n  = expected x";
        assert_eq!(summarize_parse_error("ééab!", message).2, 6);
    }

    #[test]
    fn a_message_without_a_position_is_reported_at_the_start() {
        let (line, column, offset, text) = summarize_parse_error("abc", "Parse error: odd");
        assert_eq!((line, column, offset), (1, 1, 0));
        assert_eq!(text, "Parse error: odd");
        assert_eq!(
            summarize_parse_error("abc", "Parse error:  --> 9:9\n  = expected x").2,
            0
        );
    }

    #[test]
    fn escapes_control_characters_and_truncates_a_long_message() {
        let message = format!(
            "Parse error: \u{1b}]0;pwned\u{7}\nline two\t{}",
            "x".repeat(10_000)
        );
        let (_, _, _, text) = summarize_parse_error("", &message);
        assert!(
            !text.contains('\u{1b}') && !text.contains('\u{7}'),
            "{text:?}"
        );
        assert!(text.contains("\\u{1b}]0;pwned\\u{7}\nline two"), "{text:?}");
        assert!(text.ends_with(" [message truncated]"), "{text:?}");
        assert!(text.len() <= MAX_SUMMARY_BYTES + " [message truncated]".len());
    }

    fn excerpt(source: &str, start: usize, end: usize) -> String {
        let index = marigold_grammar::line_index::LineIndex::new(source);
        source_excerpt(source, &index, start, end)
    }

    #[test]
    fn an_excerpt_shows_the_numbered_line_and_carets_under_the_range() {
        let source = "x = range(0, 3)\nrange(0, 3).retur\n";
        let start = source.find("retur").unwrap();
        assert_eq!(
            excerpt(source, start, start + 5),
            "  |\n2 | range(0, 3).retur\n  |             ^^^^^\n"
        );
        assert_eq!(
            excerpt(source, start, start),
            "  |\n2 | range(0, 3).retur\n  |             ^\n",
            "an empty range gets one caret"
        );
        assert_eq!(
            excerpt(source, source.len(), source.len()),
            "  |\n3 | \n  | ^\n",
            "the end of the program is an empty last line"
        );
    }

    #[test]
    fn an_excerpt_aligns_carets_after_tabs_wide_text_and_two_digit_line_numbers() {
        let source = format!("{}\tx = \"é\" range(0 3)\n", "\n".repeat(9));
        let at = source.find("3)").unwrap();
        assert_eq!(
            excerpt(&source, at, at + 1),
            "   |\n10 |  x = \"é\" range(0 3)\n   |                  ^\n"
        );
    }

    #[test]
    fn an_excerpt_cuts_a_long_line_around_the_range_and_clips_the_carets_to_the_line() {
        let source = format!("{}BAD{}\nnext", "a".repeat(300), "b".repeat(300));
        let at = source.find("BAD").unwrap();
        let shown = excerpt(&source, at, at + 400);
        let lines: Vec<&str> = shown.lines().collect();
        assert_eq!(lines.len(), 3, "{shown}");
        assert!(
            lines[1].starts_with("1 | ...a") && lines[1].ends_with("b..."),
            "{shown}"
        );
        assert_eq!(
            lines[1].chars().count(),
            "1 | ".len() + 3 + EXCERPT_WIDTH + 3
        );
        let caret = lines[2].find('^').unwrap();
        assert_eq!(&lines[1][caret..caret + 3], "BAD", "{shown}");
        assert!(
            lines[2].chars().filter(|&c| c == '^').count() <= EXCERPT_WIDTH,
            "{shown}"
        );
    }

    #[test]
    fn an_excerpt_never_holds_a_control_character() {
        let source = "range(0,\u{1b}[31m 3\u{7})\r\n";
        let shown = excerpt(source, 0, 1);
        assert!(!shown.contains('\u{1b}') && !shown.contains('\u{7}') && !shown.contains('\r'));
    }

    #[test]
    fn truncation_never_splits_a_multibyte_character_and_counts_bytes() {
        let message = format!("Parse error: {}", "é".repeat(2000));
        let (_, _, _, text) = summarize_parse_error("", &message);
        assert!(text.ends_with(" [message truncated]"), "{}", text.len());
        assert!(text.len() <= MAX_SUMMARY_BYTES + " [message truncated]".len());
        assert!(text.len() > MAX_SUMMARY_BYTES - 4, "{}", text.len());
        let message = format!("Parse error: {}", "😀".repeat(1000));
        let (_, _, _, text) = summarize_parse_error("", &message);
        assert!(text.ends_with(" [message truncated]"));
        assert!(text.len() <= MAX_SUMMARY_BYTES + " [message truncated]".len());
        assert!(text.len() > MAX_SUMMARY_BYTES - 4, "{}", text.len());
    }

    #[test]
    fn c1_control_characters_are_escaped_too() {
        let (_, _, _, text) = summarize_parse_error("", "Parse error: a\u{9b}31mb\u{85}");
        assert!(
            !text.contains('\u{9b}') && !text.contains('\u{85}'),
            "{text:?}"
        );
    }

    #[test]
    fn the_column_after_astral_characters_is_counted_in_characters() {
        let message = "Parse error:  --> 1:5\n  |\n  = expected x";
        assert_eq!(summarize_parse_error("😀😀ab!", message).2, 10);
    }

    #[test]
    fn escapes_what_the_expectation_line_holds() {
        let message = "Parse error:  --> 1:1\n  |\n  = expected \u{1b}[31m";
        let (_, _, _, text) = summarize_parse_error("", message);
        assert_eq!(text, "Parse error: expected \\u{1b}[31m");
    }
}

#[cfg(all(test, not(target_family = "wasm")))]
mod tests {
    use std::fs;
    use std::path::PathBuf;
    use std::process::Command;
    use std::sync::LazyLock;

    /// Build the marigold binary exactly once via `cargo build` and return its path.
    /// Unlike `cargo install`, this does not write to `~/.cargo/bin/`
    /// and works in sandboxed environments.
    /// Note: assumes the default debug build profile (target/debug/).
    ///
    /// The binary is built with the features these tests were built with. It is the
    /// same file as `CARGO_BIN_EXE_marigold` in the integration tests (`emit_cli`
    /// compares its output with `marigold_parse`, which depends on the features), so a
    /// build with fewer features would replace the binary they test.
    static BINARY: LazyLock<PathBuf> = LazyLock::new(|| {
        let workspace_root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .unwrap();
        let mut features = vec!["cli"];
        if cfg!(feature = "tokio") {
            features.push("tokio");
        }
        if cfg!(feature = "async-std") {
            features.push("async-std");
        }
        if cfg!(feature = "io") {
            features.push("io");
        }
        let status = Command::new("cargo")
            .args(["build", "--features", &features.join(","), "-p", "marigold"])
            .current_dir(workspace_root)
            .status()
            .expect("could not build marigold");
        assert!(status.success(), "failed to build marigold binary");
        workspace_root.join("target/debug/marigold")
    });

    fn literal(path: &std::path::Path) -> String {
        path.display().to_string().replace('\\', "/")
    }

    /// Create an isolated temp directory for a test, avoiding any writes
    /// to the working directory or user home.
    fn create_temp_dir(name: &str) -> PathBuf {
        let dir = std::env::temp_dir().join(format!("marigold_test_{name}_{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).expect("could not create temp dir");
        dir
    }

    fn marigold_workspace_path() -> PathBuf {
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).to_path_buf()
    }

    #[test]
    fn test_run() {
        let binary = &*BINARY;
        let tmp = create_temp_dir("run");
        let csv_file = tmp.join("test_run.csv");

        let marigold_file = tmp.join("test_run.marigold");
        fs::write(
            &marigold_file,
            format!(r#"range(0, 3).write_file("{}", csv)"#, literal(&csv_file)),
        )
        .expect("could not write test file");

        let status = Command::new(binary)
            .args(["run", marigold_file.to_str().unwrap()])
            .env("HOME", &tmp)
            .env("USERPROFILE", &tmp)
            .env("MARIGOLD_WORKSPACE_PATH", marigold_workspace_path())
            .status()
            .expect("could not run marigold command");
        assert!(status.success(), "marigold run failed");

        assert_eq!(
            fs::read_to_string(&csv_file).expect("could not read CSV"),
            "0\n1\n2\n"
        );

        let _ = fs::remove_dir_all(&tmp);
    }

    #[test]
    fn test_install_and_uninstall() {
        let binary = &*BINARY;
        let tmp = create_temp_dir("install");
        let install_root = tmp.join("cargo_root");
        fs::create_dir_all(&install_root).expect("could not create install root");

        let csv_file = tmp.join("test_install.csv");
        let marigold_file = tmp.join("test_install.marigold");
        fs::write(
            &marigold_file,
            format!(
                "range(0, 3).write_file(\"{}\", csv) // a last line that is a comment",
                literal(&csv_file)
            ),
        )
        .expect("could not write test file");

        // Install the marigold program as a binary
        let status = Command::new(binary)
            .args(["install", marigold_file.to_str().unwrap()])
            .env("HOME", &tmp)
            .env("USERPROFILE", &tmp)
            .env("CARGO_INSTALL_ROOT", &install_root)
            .env("MARIGOLD_WORKSPACE_PATH", marigold_workspace_path())
            .status()
            .expect("could not run marigold install");
        assert!(status.success(), "marigold install failed");

        assert!(
            !csv_file.exists(),
            "csv should not exist before running installed program"
        );

        // Run the installed binary directly from the install root
        let installed_binary = install_root.join("bin/test_install");
        let status = Command::new(&installed_binary)
            .status()
            .expect("could not run installed program");
        assert!(status.success(), "installed program failed");
        assert!(
            csv_file.exists(),
            "csv should exist after running installed program"
        );

        // Uninstall
        let status = Command::new(binary)
            .args(["uninstall", marigold_file.to_str().unwrap()])
            .env("HOME", &tmp)
            .env("USERPROFILE", &tmp)
            .env("CARGO_INSTALL_ROOT", &install_root)
            .env("MARIGOLD_WORKSPACE_PATH", marigold_workspace_path())
            .status()
            .expect("could not run marigold uninstall");
        assert!(status.success(), "marigold uninstall failed");
        assert!(
            !installed_binary.exists(),
            "installed binary should be removed after uninstall"
        );

        let _ = fs::remove_dir_all(&tmp);
    }

    #[test]
    fn test_clean() {
        let binary = &*BINARY;
        let tmp = create_temp_dir("clean");
        let csv_file = tmp.join("test_clean.csv");

        let marigold_file = tmp.join("test_clean.marigold");
        fs::write(
            &marigold_file,
            format!(r#"range(0, 3).write_file("{}", csv)"#, literal(&csv_file)),
        )
        .expect("could not write test file");

        // Run first to create cache
        let status = Command::new(binary)
            .args(["run", marigold_file.to_str().unwrap()])
            .env("HOME", &tmp)
            .env("USERPROFILE", &tmp)
            .env("MARIGOLD_WORKSPACE_PATH", marigold_workspace_path())
            .status()
            .expect("could not run marigold");
        assert!(status.success(), "marigold run failed");

        let cache_dir = tmp.join(".marigold/test_clean");
        assert!(cache_dir.exists(), "cache should exist after run");

        // Clean
        let status = Command::new(binary)
            .args(["clean", marigold_file.to_str().unwrap()])
            .env("HOME", &tmp)
            .env("USERPROFILE", &tmp)
            .env("MARIGOLD_WORKSPACE_PATH", marigold_workspace_path())
            .status()
            .expect("could not run marigold clean");
        assert!(status.success(), "marigold clean failed");

        assert!(
            !cache_dir.exists(),
            "cache dir should be removed after clean"
        );

        let _ = fs::remove_dir_all(&tmp);
    }

    #[test]
    fn test_clean_all() {
        let binary = &*BINARY;
        let tmp = create_temp_dir("clean_all");
        let csv_file = tmp.join("test_clean_all.csv");

        let marigold_file = tmp.join("test_clean_all.marigold");
        fs::write(
            &marigold_file,
            format!(r#"range(0, 3).write_file("{}", csv)"#, literal(&csv_file)),
        )
        .expect("could not write test file");

        // Run first to create cache
        let status = Command::new(binary)
            .args(["run", marigold_file.to_str().unwrap()])
            .env("HOME", &tmp)
            .env("USERPROFILE", &tmp)
            .env("MARIGOLD_WORKSPACE_PATH", marigold_workspace_path())
            .status()
            .expect("could not run marigold");
        assert!(status.success(), "marigold run failed");

        let cache_root = tmp.join(".marigold");
        assert!(cache_root.exists(), "cache should exist after run");

        // Clean all
        let status = Command::new(binary)
            .args(["clean-all"])
            .env("HOME", &tmp)
            .env("USERPROFILE", &tmp)
            .env("MARIGOLD_WORKSPACE_PATH", marigold_workspace_path())
            .status()
            .expect("could not run marigold clean-all");
        assert!(status.success(), "marigold clean-all failed");

        assert!(
            !cache_root.exists(),
            "entire cache should be removed after clean-all"
        );

        let _ = fs::remove_dir_all(&tmp);
    }
}

#[cfg(all(test, feature = "cli", not(target_family = "wasm")))]
mod manifest_dependency {
    use super::marigold_dependency;

    #[test]
    fn a_windows_workspace_path_is_escaped_for_toml() {
        assert_eq!(
            marigold_dependency(Some(r"D:\a\marigold"), "1.2.3"),
            r#"marigold = { path = "D:\\a\\marigold", features = ["tokio", "io"]}"#
        );
    }

    #[test]
    fn combining_characters_are_not_written_as_rust_escapes() {
        assert_eq!(
            marigold_dependency(Some("/tmp/e\u{301}"), "1.2.3"),
            "marigold = { path = \"/tmp/e\u{301}\", features = [\"tokio\", \"io\"]}"
        );
    }

    #[test]
    fn without_a_workspace_the_exact_version_is_required() {
        assert_eq!(
            marigold_dependency(None, "1.2.3"),
            r#"marigold = { version = "=1.2.3", features = ["tokio", "io"]}"#
        );
    }
}

#[cfg(all(test, feature = "cli", not(target_family = "wasm")))]
mod cache_directory_tests {
    use super::cache_directory_in;
    use std::path::PathBuf;

    #[test]
    fn the_cache_is_dot_marigold_in_the_home_directory() {
        let home = std::env::temp_dir();
        assert_eq!(
            cache_directory_in(Some(home.clone())),
            Ok(home.join(".marigold"))
        );
    }

    #[test]
    fn a_relative_home_becomes_absolute() {
        let cache = cache_directory_in(Some(PathBuf::from("relative/home"))).unwrap();
        assert!(cache.is_absolute(), "{}", cache.display());
        assert!(cache.ends_with("relative/home/.marigold"));
    }

    #[test]
    fn an_unknown_home_is_an_error_message_not_a_panic() {
        for home in [None, Some(PathBuf::new())] {
            let message = cache_directory_in(home).unwrap_err();
            assert!(
                message.starts_with("error: could not locate your home directory"),
                "{message}"
            );
            assert!(message.ends_with('\n'));
        }
    }
}

#[cfg(all(test, feature = "cli"))]
mod excerpt_window_tests {
    use super::{source_excerpt, EXCERPT_WIDTH};

    fn excerpt(source: &str, start: usize, end: usize) -> String {
        let index = marigold_grammar::line_index::LineIndex::new(source);
        source_excerpt(source, &index, start, end)
    }

    #[test]
    fn ellipses_mark_only_the_cut_side() {
        assert_eq!(EXCERPT_WIDTH, 100);
        let source = format!("BAD{}\nx", "b".repeat(300));
        let lines: Vec<String> = excerpt(&source, 0, 3).lines().map(str::to_string).collect();
        assert_eq!(lines[1], format!("1 | BAD{}...", "b".repeat(97)));
        assert_eq!(lines[2], "  | ^^^");
        let source = format!("{}BAD\nx", "a".repeat(300));
        let at = 300;
        let lines: Vec<String> = excerpt(&source, at, at + 3)
            .lines()
            .map(str::to_string)
            .collect();
        assert_eq!(lines[1], format!("1 | ...{}BAD", "a".repeat(50)));
    }

    #[test]
    fn the_window_keeps_half_its_width_before_the_range() {
        let source = format!("{}BAD{}\nx", "a".repeat(199), "b".repeat(98));
        let lines: Vec<String> = excerpt(&source, 199, 202)
            .lines()
            .map(str::to_string)
            .collect();
        assert_eq!(
            lines[1],
            format!("1 | ...{}BAD{}...", "a".repeat(50), "b".repeat(47))
        );
        assert_eq!(lines[2], format!("  | {}^^^", " ".repeat(3 + 50)));
    }

    #[test]
    fn a_carriage_return_is_not_part_of_the_shown_line() {
        let source = "range(0, 3).retur\r\nnext\r\n";
        let start = source.find("retur").unwrap();
        let lines: Vec<String> = excerpt(source, start, start + 5)
            .lines()
            .map(str::to_string)
            .collect();
        assert_eq!(lines[1], "1 | range(0, 3).retur");
        assert_eq!(lines[2], "  |             ^^^^^");
        let lines: Vec<String> = excerpt(source, start, start + 7)
            .lines()
            .map(str::to_string)
            .collect();
        assert_eq!(lines[2], "  |             ^^^^^");
    }
}
