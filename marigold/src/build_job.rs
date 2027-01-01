//! `marigold build` and `marigold run`: compile a Marigold program through a real generated file
//! and report what the compiler says in terms of the program.
//!
//! The generated Rust is written to `<project>/src/gen.rs`, byte for byte what `marigold emit`
//! prints, and `src/main.rs` includes it with `include!("gen.rs")`. One `cargo build
//! --message-format=json` compiles the project; its diagnostics are mapped back to the Marigold
//! source with [`marigold_grammar::remap::Remapper`] and rendered by
//! [`marigold_grammar::report::Report`]. The program that `m!()` would have expanded inside a
//! user's own crate cannot be mapped: rustc gives every diagnostic in macro output one span, the
//! whole invocation.
//!
//! # Streams
//!
//! Stdout belongs to the program. `run` never writes to it, and `build --format json` writes
//! exactly one JSON document or nothing, so both work in a pipe. Everything marigold has to say
//! (the report, its own errors) goes to stderr, next to cargo's progress lines.
//!
//! # Exit status
//!
//! * 0: the program compiled (and, for `run`, ran and exited with 0);
//! * 1: the program does not compile: a Marigold syntax error, or at least one rustc error in
//!   the generated code, shown or hidden;
//! * 2: the tool or its environment failed: a usage error, an unreadable input, cargo missing,
//!   cargo failing without a diagnostic about the program (a dependency that does not compile, a
//!   failed download), or cargo output that could not be read;
//! * `run` returns the exit status of the program, `128 + N` when it died from signal `N`.
//!
//! A failed compile used to exit with cargo's 101 under `run`, which is also what a panicking
//! program exits with; 1 tells the two apart.

use crate::{BuildFormat, ColorChoice, EmitFormat, ReportArgs};
use marigold_grammar::remap::{lexical_path_matches, Remapper};
use marigold_grammar::report::{Detail, RenderOptions, Report, ReportContext};
use marigold_grammar::rustc_json::{parse_messages, Level, RustcDiagnostic, RustcSpan};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

/// Exit status of a program that does not compile.
pub const EXIT_PROGRAM_ERRORS: i32 = 1;
/// Exit status of a failure of the tool or its environment.
pub const EXIT_TOOL_FAILURE: i32 = 2;
/// The generated file, relative to the project directory.
const GENERATED_FILE: &str = "src/gen.rs";
/// Lines of unreadable cargo output that are quoted before the rest is only counted.
const MAX_UNREADABLE_LINES_SHOWN: usize = 5;
/// Characters of an unreadable cargo output line that are quoted.
const MAX_UNREADABLE_LINE_CHARS: usize = 200;

/// What `build` or `run` was asked to do.
pub struct Job<'a> {
    /// The Marigold file; `None` reads the program from stdin.
    pub file: Option<&'a str>,
    /// Skip `--release`.
    pub unoptimized: bool,
    /// `Json` puts the report on stdout as one document; `run` is always `Human`.
    pub format: BuildFormat,
    /// Run the program after a successful build.
    pub run: bool,
    /// How to render the report.
    pub flags: ReportArgs,
}

/// Names the generated package must not have, so that one file stem cannot make a project that
/// fails to build: the directories cargo keeps under `target/` (`build`, `deps`, `examples`,
/// `incremental`, which cargo refuses as a package name), and, as a precaution that cargo 1.100 on
/// Linux does not ask for, the Rust keywords, the sysroot crates (`core`, `std`, `alloc`,
/// `proc_macro`, `test`) and the Windows device names (`nul`, `con`, `aux`, `prn`), which cannot be
/// file names there. A name in this list gets the suffix `_program`.
const RESERVED_NAMES: &[&str] = &[
    "as",
    "break",
    "const",
    "continue",
    "crate",
    "else",
    "enum",
    "extern",
    "false",
    "fn",
    "for",
    "if",
    "impl",
    "in",
    "let",
    "loop",
    "match",
    "mod",
    "move",
    "mut",
    "pub",
    "ref",
    "return",
    "self",
    "static",
    "struct",
    "super",
    "trait",
    "true",
    "type",
    "unsafe",
    "use",
    "where",
    "while",
    "async",
    "await",
    "dyn",
    "abstract",
    "become",
    "box",
    "do",
    "final",
    "macro",
    "override",
    "priv",
    "typeof",
    "unsized",
    "virtual",
    "yield",
    "try",
    "gen",
    "test",
    "core",
    "std",
    "alloc",
    "proc_macro",
    "build",
    "deps",
    "examples",
    "incremental",
    "nul",
    "con",
    "aux",
    "prn",
];

/// A name cargo accepts as a package name, made from a snake-cased file stem: other characters
/// become `_`, a name that is empty or starts with a digit gets the prefix `p_`, and a name cargo
/// or the file system reserves gets the suffix `_program`.
pub fn package_name(stem: &str) -> String {
    let mut name: String = stem
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '_' {
                c.to_ascii_lowercase()
            } else {
                '_'
            }
        })
        .collect();
    if name.is_empty() || name.starts_with(|c: char| c.is_ascii_digit()) {
        name.insert_str(0, "p_");
    }
    if RESERVED_NAMES.contains(&name.as_str()) {
        name.push_str("_program");
    }
    name
}

/// The `main.rs` of a generated project: the prelude that prints what the program returns, and a
/// `main` that includes the generated Rust from `gen.rs`.
///
/// The glue that `marigold emit` prints has two lints that `m!()` hid (lints do not fire for code
/// from an external macro): `unused_imports` for its `use` and `unused_mut` for `all_streams`.
/// `gen.rs` must stay byte for byte what `emit` prints, so the allow sits on the statement that
/// includes it. That statement also covers the program's own functions, so a user's `unused_mut`
/// and `unused_imports` stay silent, as they were under `m!()`; every other lint, and every
/// deny-by-default lint, is reported, and `RUSTFLAGS=-D warnings` does not fail a clean program.
fn main_source() -> String {
    format!(
        "{}\n#[tokio::main] async fn main() {{ use ::marigold::marigold_impl::futures::StreamExt; #[allow(unused_imports, unused_mut)] let mut items = MarigoldFinish::items({{ include!(\"gen.rs\") }}.await); while let Some(item) = items.next().await {{ marigold_print_json!(item); }} }}",
        crate::MAIN_PRELUDE
    )
}

/// Writes `bytes` unless the file already has exactly these bytes, so cargo's fingerprints stay
/// valid and a repeated build of an unchanged program does nothing.
fn write_if_changed(path: &Path, bytes: &[u8]) -> std::io::Result<()> {
    if std::fs::read(path).ok().as_deref() == Some(bytes) {
        return Ok(());
    }
    std::fs::write(path, bytes)
}

/// A generated project on disk.
struct Project {
    dir: PathBuf,
    manifest: PathBuf,
    generated: PathBuf,
}

/// Writes the project of the program `rust` was generated from.
fn write_project(dir: &Path, program_name: &str, rust: &str) -> std::io::Result<Project> {
    let src = dir.join("src");
    std::fs::create_dir_all(&src)?;
    let generated = dir.join(GENERATED_FILE);
    write_if_changed(&generated, rust.as_bytes())?;
    write_if_changed(&src.join("main.rs"), main_source().as_bytes())?;
    let manifest = dir.join("Cargo.toml");
    write_if_changed(
        &manifest,
        crate::manifest_source(program_name, &crate::marigold_dependency_line()).as_bytes(),
    )?;
    Ok(Project {
        dir: dir.to_path_buf(),
        manifest,
        generated,
    })
}

/// The cargo to run: `$CARGO` (which cargo itself sets for the programs it starts, so
/// `cargo run -- build x.marigold` uses the same cargo) or `cargo`.
pub fn cargo_program() -> std::ffi::OsString {
    std::env::var_os("CARGO")
        .filter(|c| !c.is_empty())
        .unwrap_or_else(|| "cargo".into())
}

/// The message for a cargo that could not be started, which names the program that was tried and
/// where the choice came from.
pub fn could_not_run_cargo(error: &std::io::Error) -> String {
    let program = cargo_program();
    let origin = match std::env::var_os("CARGO") {
        Some(set) if !set.is_empty() => " (from $CARGO)",
        _ => "",
    };
    format!(
        "error: could not run `{}`{origin}: {error}\n",
        program.to_string_lossy()
    )
}

/// Starts `cargo` (see [`cargo_program`]) with `args` and waits; the error says why it could not
/// be run.
pub fn run_cargo_to_completion(args: &[&str]) -> Result<std::process::ExitStatus, String> {
    Command::new(cargo_program())
        .args(args)
        .status()
        .map_err(|e| could_not_run_cargo(&e))
}

/// `word` as one shell word: unchanged when it only has characters that need no quoting, else in
/// single quotes (double quotes on Windows) so that the hints of the report run as printed.
pub fn shell_quote(word: &str) -> String {
    quote_for(word, cfg!(windows))
}

/// [`shell_quote`] for the shell of `windows` or of Unix; a function of its arguments so that both
/// shells are tested on every platform.
fn quote_for(word: &str, windows: bool) -> String {
    let plain = !word.is_empty()
        && word
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || "_-./:=+@%,".contains(c));
    if plain {
        word.to_string()
    } else if windows {
        format!("\"{}\"", word.replace('"', "\\\""))
    } else {
        format!("'{}'", word.replace('\'', "'\\''"))
    }
}

/// Whether the report is coloured. `Always` and `Never` are decisions; `Auto` colours when stderr
/// is a terminal, `NO_COLOR` is unset or empty, and `TERM` is not `dumb`.
pub fn decide_color(
    choice: ColorChoice,
    stderr_is_terminal: bool,
    no_color: Option<&std::ffi::OsStr>,
    term: Option<&str>,
) -> bool {
    match choice {
        ColorChoice::Always => true,
        ColorChoice::Never => false,
        ColorChoice::Auto => {
            stderr_is_terminal
                && no_color.is_none_or(|v| v.is_empty())
                && term.is_none_or(|t| t != "dumb")
        }
    }
}

/// The terminal width from `COLUMNS`, or the default.
pub fn decide_width(columns: Option<&str>) -> usize {
    columns
        .and_then(|c| c.trim().parse().ok())
        .unwrap_or(marigold_grammar::report::DEFAULT_WIDTH)
}

/// The cache directory, or the exit status of a run that cannot have one (the message for the
/// machine with no home directory is printed): a failure of the tool, not of the program.
pub fn cache_directory_or_exit_code(cache: Result<PathBuf, String>) -> Result<PathBuf, i32> {
    cache_directory_or_exit_code_to(cache, &mut std::io::stderr().lock())
}

fn cache_directory_or_exit_code_to(
    cache: Result<PathBuf, String>,
    stderr: &mut impl Write,
) -> Result<PathBuf, i32> {
    cache.map_err(|message| {
        write_to(stderr, &message);
        EXIT_TOOL_FAILURE
    })
}

/// Writes `text` to stderr; a closed stderr is not an error worth dying for.
fn write_stderr(text: &str) {
    write_to(&mut std::io::stderr().lock(), text);
}

fn write_to(out: &mut impl Write, text: &str) {
    let _ = out.write_all(text.as_bytes());
    let _ = out.flush();
}

/// Whether the manifest path cargo printed names `manifest`, whichever way it spells the
/// directories (cargo prints canonical paths; a symlinked home directory makes them differ).
fn same_path(printed: &str, manifest: &Path) -> bool {
    let printed = Path::new(printed);
    match (printed.canonicalize(), manifest.canonicalize()) {
        (Ok(a), Ok(b)) => a == b,
        _ => printed == manifest,
    }
}

/// Replaces absolute paths of the build in rustc's text with stable ones: the project directory
/// disappears (`src/gen.rs`) and the cargo registry becomes `registry/`. The same program then
/// reports the same text on every machine.
struct PathRules {
    prefixes: Vec<String>,
    registries: Vec<String>,
    targets: Vec<String>,
}

impl PathRules {
    fn new(project_dir: &Path) -> PathRules {
        let mut roots: Vec<PathBuf> = vec![project_dir.to_path_buf()];
        if let Ok(canonical) = project_dir.canonicalize() {
            roots.push(canonical);
        }
        let mut prefixes = Vec::new();
        for root in roots {
            let root = root.display().to_string();
            for form in [root.as_str(), root.strip_prefix(r"\\?\").unwrap_or(&root)] {
                for separator in ['/', '\\'] {
                    let prefix = format!("{}{separator}", form.trim_end_matches(['/', '\\']));
                    if !prefixes.contains(&prefix) {
                        prefixes.push(prefix);
                    }
                }
            }
        }
        prefixes.sort_by_key(|p| std::cmp::Reverse(p.len()));

        let cargo_home = std::env::var_os("CARGO_HOME")
            .map(PathBuf::from)
            .or_else(|| home::home_dir().map(|h| h.join(".cargo")));
        let mut registries = Vec::new();
        if let Some(home) = cargo_home {
            let base = home.join("registry").join("src").display().to_string();
            for separator in ['/', '\\'] {
                registries.push(format!("{}{separator}", base.trim_end_matches(['/', '\\'])));
            }
        }
        let mut targets = Vec::new();
        if let Some(target) = std::env::var_os("CARGO_TARGET_DIR").filter(|t| !t.is_empty()) {
            if let Ok(target) = std::path::absolute(target) {
                let mut forms = vec![target.clone()];
                forms.extend(target.canonicalize().ok());
                for form in forms {
                    let form = form.display().to_string();
                    for separator in ['/', '\\'] {
                        let prefix = format!("{}{separator}", form.trim_end_matches(['/', '\\']));
                        if !targets.contains(&prefix) {
                            targets.push(prefix);
                        }
                    }
                }
            }
        }
        targets.sort_by_key(|p| std::cmp::Reverse(p.len()));
        PathRules {
            prefixes,
            registries,
            targets,
        }
    }

    fn apply(&self, text: &str) -> String {
        let mut out = text.to_string();
        for registry in &self.registries {
            while let Some(at) = out.find(registry.as_str()) {
                let after = at + registry.len();
                let index_end = out[after..]
                    .find(|c: char| c == '/' || c == '\\' || c.is_whitespace())
                    .map_or(out.len(), |i| {
                        let separator = out[after + i..].starts_with(['/', '\\']);
                        after + i + usize::from(separator)
                    });
                out.replace_range(at..index_end, "registry/");
            }
        }
        for prefix in &self.prefixes {
            if out.contains(prefix.as_str()) {
                out = out.replace(prefix.as_str(), "");
            }
        }
        for target in &self.targets {
            if out.contains(target.as_str()) {
                out = out.replace(target.as_str(), "target/");
            }
        }
        out
    }

    fn span(&self, span: &mut RustcSpan) {
        span.file_name = self.apply(&span.file_name);
        if let Some(label) = &span.label {
            span.label = Some(self.apply(label));
        }
        if let Some(expansion) = &mut span.expansion {
            self.span(&mut expansion.span);
        }
    }

    fn diagnostic(&self, diagnostic: &mut RustcDiagnostic) {
        diagnostic.message = self.apply(&diagnostic.message);
        if let Some(rendered) = &diagnostic.rendered {
            diagnostic.rendered = Some(self.apply(rendered));
        }
        for span in &mut diagnostic.spans {
            self.span(span);
        }
        for child in &mut diagnostic.children {
            self.diagnostic(child);
        }
    }
}

/// What cargo printed on stdout, sorted into what the build needs.
struct CargoOutput {
    own: Vec<RustcDiagnostic>,
    dependency_errors: Vec<String>,
    executable: Option<PathBuf>,
    unreadable: Vec<String>,
}

/// One line of cargo's JSON stream as a `compiler-artifact` of the project's executable.
fn executable_of(line: &str, manifest: &Path) -> Option<PathBuf> {
    let record: serde_json::Value = serde_json::from_str(line).ok()?;
    if record["reason"] != "compiler-artifact" {
        return None;
    }
    if !record["manifest_path"]
        .as_str()
        .is_some_and(|m| same_path(m, manifest))
    {
        return None;
    }
    let is_bin = record["target"]["kind"]
        .as_array()
        .is_some_and(|kinds| kinds.iter().any(|k| k == "bin"));
    if !is_bin {
        return None;
    }
    record["executable"].as_str().map(PathBuf::from)
}

/// Quotes a line cargo printed that is not a diagnostic, without control characters and cut at
/// [`MAX_UNREADABLE_LINE_CHARS`].
fn quoted(line: &str) -> String {
    let mut out = String::new();
    for (count, c) in line.chars().enumerate() {
        if count >= MAX_UNREADABLE_LINE_CHARS {
            out.push_str("...");
            break;
        }
        if c.is_control() {
            out.extend(c.escape_debug());
        } else {
            out.push(c);
        }
    }
    out
}

/// Sorts the JSON lines of `cargo build --message-format=json` into diagnostics about the
/// project (`manifest`), errors of other packages, the executable, and the lines that could not
/// be read (each described, for the message to the user).
fn read_cargo_output(stdout: &str, manifest: &Path) -> CargoOutput {
    let parsed = parse_messages(stdout);
    let mut output = CargoOutput {
        own: Vec::new(),
        dependency_errors: Vec::new(),
        executable: None,
        unreadable: Vec::new(),
    };
    for message in parsed.messages {
        let ours = message
            .manifest_path
            .as_deref()
            .is_some_and(|m| same_path(m, manifest));
        if ours {
            output.own.push(message.diagnostic);
        } else if message.diagnostic.level == Level::Error {
            let text = message
                .diagnostic
                .rendered
                .unwrap_or_else(|| format!("error: {}\n", message.diagnostic.message));
            output.dependency_errors.push(text);
        }
    }
    let lines: Vec<&str> = stdout.lines().collect();
    for error in &parsed.errors {
        let line = lines.get(error.line - 1).copied().unwrap_or("");
        output.unreadable.push(format!(
            "error: could not read line {} of cargo's output ({}): {}\n",
            error.line,
            error.message,
            quoted(line)
        ));
    }
    output.executable = lines
        .iter()
        .filter_map(|line| executable_of(line, manifest))
        .next_back();
    output
}

/// Copies cargo's stderr (its progress lines) to ours as it arrives, except cargo's closing
/// `error: could not compile ...` line, which is returned: it names the generated package, not the
/// program, and counts errors the report already lists, so it is only shown when the report does not
/// explain the failure.
fn forward_cargo_stderr(stderr: std::process::ChildStderr) -> Vec<String> {
    use std::io::BufRead;

    let mut reader = std::io::BufReader::new(stderr);
    let mut held_back = Vec::new();
    let mut line = Vec::new();
    while matches!(reader.read_until(b'\n', &mut line), Ok(n) if n > 0) {
        let text = String::from_utf8_lossy(&line).into_owned();
        line.clear();
        if is_cargo_compile_failure(&text) {
            held_back.push(text);
        } else {
            write_stderr(&text);
        }
    }
    held_back
}

/// Whether `line` is cargo's `error: could not compile `package` ...` line, with or without colour.
fn is_cargo_compile_failure(line: &str) -> bool {
    let mut plain = String::new();
    let mut chars = line.chars();
    while let Some(c) = chars.next() {
        if c == '\u{1b}' {
            for d in chars.by_ref() {
                if d.is_ascii_alphabetic() {
                    break;
                }
            }
        } else {
            plain.push(c);
        }
    }
    plain.starts_with("error: could not compile `")
}

/// The exit status of a finished program: its code, or `128 + N` for death by signal `N`.
pub fn exit_code_of(status: &std::process::ExitStatus) -> i32 {
    if let Some(code) = status.code() {
        return code;
    }
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        if let Some(signal) = status.signal() {
            return 128 + signal;
        }
    }
    EXIT_TOOL_FAILURE
}

/// The hint command of the report: the command that shows the report again, without the flags
/// that choose what to show (the report appends those). A file name that starts with `-` gets a
/// `./` in front, because the report appends flags after the file, where a `--` would make them
/// file names.
fn hint_command(job: &Job) -> String {
    let mut command = String::from("marigold build");
    if job.format == BuildFormat::Json {
        command.push_str(" --format json");
    }
    if job.unoptimized {
        command.push_str(" --unoptimized");
    }
    command.push(' ');
    match job.file {
        Some(file) if file.starts_with('-') => command.push_str(&shell_quote(&format!("./{file}"))),
        Some(file) => command.push_str(&shell_quote(file)),
        None => command.push_str(STDIN_PLACEHOLDER),
    }
    command
}

/// What the hints of a report about a program read from stdin name as the file: a hint needs a
/// file to read the program from, and there is none.
const STDIN_PLACEHOLDER: &str = "FILE";

/// The line that follows the report of a program read from stdin, which explains [`STDIN_PLACEHOLDER`].
const STDIN_NOTE: &str = "note: the program was read from stdin; to run a `more:` command, save the program to a file and use its name for FILE\n";

/// Runs `build` or `run` and returns the exit status of the process.
pub fn execute(job: &Job) -> i32 {
    let Some(source) = crate::read_source(job.file) else {
        return EXIT_TOOL_FAILURE;
    };
    let display = job.file.unwrap_or("<stdin>");
    let program = match marigold_grammar::marigold_generate(&source) {
        Ok(program) => program,
        Err(e) => {
            let format = match job.format {
                BuildFormat::Json => EmitFormat::Json,
                BuildFormat::Human => EmitFormat::Rust,
            };
            return crate::report_emit_failure(format, display, &source, &e);
        }
    };

    let program_name = crate::program_name(job.file);
    let dir = match cache_directory_or_exit_code(crate::marigold_cache_directory()) {
        Ok(cache) => cache.join(&program_name),
        Err(code) => return code,
    };
    let project = match write_project(&dir, &program_name, &program.rust) {
        Ok(project) => project,
        Err(e) => {
            write_stderr(&format!(
                "error: could not write the generated project to {}: {e}\n",
                dir.display()
            ));
            return EXIT_TOOL_FAILURE;
        }
    };

    let mut cargo = Command::new(cargo_program());
    cargo.arg("build").arg("--message-format=json");
    if !job.unoptimized {
        cargo.arg("--release");
    }
    cargo.arg("--manifest-path").arg(&project.manifest);
    let stderr_color = decide_color(
        job.flags.color,
        {
            use std::io::IsTerminal;
            std::io::stderr().is_terminal()
        },
        std::env::var_os("NO_COLOR").as_deref(),
        std::env::var("TERM").ok().as_deref(),
    );
    if job.flags.color != ColorChoice::Auto || std::env::var_os("CARGO_TERM_COLOR").is_none() {
        cargo.env(
            "CARGO_TERM_COLOR",
            if stderr_color { "always" } else { "never" },
        );
    }
    cargo
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let mut child = match cargo.spawn() {
        Ok(child) => child,
        Err(e) => {
            write_stderr(&could_not_run_cargo(&e));
            return EXIT_TOOL_FAILURE;
        }
    };
    let forwarder = child
        .stderr
        .take()
        .map(|stderr| std::thread::spawn(move || forward_cargo_stderr(stderr)));
    let output = match child.wait_with_output() {
        Ok(output) => output,
        Err(e) => {
            write_stderr(&could_not_run_cargo(&e));
            return EXIT_TOOL_FAILURE;
        }
    };
    let held_back = forwarder
        .and_then(|thread| thread.join().ok())
        .unwrap_or_default();
    let cargo_succeeded = output.status.success();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let mut cargo_output = read_cargo_output(&stdout, &project.manifest);

    let rules = PathRules::new(&project.dir);
    for diagnostic in &mut cargo_output.own {
        rules.diagnostic(diagnostic);
    }

    let is_generated = |file: &str| lexical_path_matches(&project.dir, file, &project.generated);
    let remapper = Remapper::new(&program, &source, &is_generated);
    let mapped: Vec<_> = cargo_output.own.iter().map(|d| remapper.remap(d)).collect();
    let context = ReportContext::new(&source, display, &program, "");
    let report = Report::new(&context, &mapped);
    let counts = report.counts();

    let json = job.format == BuildFormat::Json;
    let detail = job.flags.detail.unwrap_or(if json {
        Detail::Summary
    } else {
        Detail::Snippet
    });
    let color = !json && stderr_color;
    let mut options = RenderOptions::default()
        .with_detail(detail)
        .with_color(color)
        .with_width(decide_width(std::env::var("COLUMNS").ok().as_deref()))
        .with_only(job.flags.only.clone())
        .with_show_noise(job.flags.show_noise)
        .with_command(hint_command(job));
    if let Some(limit) = job.flags.limit {
        options = options.with_limit(limit);
    }

    let stream_damaged = !cargo_output.unreadable.is_empty();
    let own_errors = counts.errors > 0;
    let document_is_true = own_errors || (cargo_succeeded && !stream_damaged);
    if json {
        if document_is_true {
            let code = crate::write_stdout(report.json_string(&options).as_bytes());
            if code != 0 {
                return code;
            }
        }
    } else {
        let total = counts.errors + counts.warnings + counts.other;
        let hidden = counts.hidden_noise + counts.hidden_echo;
        let visible = if job.flags.show_noise {
            total
        } else {
            total.saturating_sub(hidden)
        };
        if !cargo_succeeded || visible > 0 {
            let shown = report.render_human(&options);
            write_stderr(&shown);
            if job.file.is_none() && shown.contains("more: ") {
                write_stderr(STDIN_NOTE);
            }
            if !mapped.is_empty() && detail >= Detail::Context {
                write_stderr(&format!(
                    "generated Rust: {}\n",
                    project.generated.display()
                ));
            }
        }
    }

    for line in cargo_output
        .unreadable
        .iter()
        .take(MAX_UNREADABLE_LINES_SHOWN)
    {
        write_stderr(line);
    }
    if cargo_output.unreadable.len() > MAX_UNREADABLE_LINES_SHOWN {
        write_stderr(&format!(
            "error: and {} more lines of cargo's output could not be read\n",
            cargo_output.unreadable.len() - MAX_UNREADABLE_LINES_SHOWN
        ));
    }

    if !cargo_succeeded {
        if !own_errors {
            for line in &held_back {
                write_stderr(line);
            }
        }
        for rendered in &cargo_output.dependency_errors {
            write_stderr(rendered);
        }
        if own_errors {
            return EXIT_PROGRAM_ERRORS;
        }
        write_stderr(&format!(
            "error: cargo failed ({}) without a diagnostic for your program; its own output is above\n",
            output
                .status
                .code()
                .map_or("killed by a signal".to_string(), |c| format!(
                    "exit status {c}"
                ))
        ));
        return EXIT_TOOL_FAILURE;
    }
    if own_errors {
        return EXIT_PROGRAM_ERRORS;
    }
    if stream_damaged {
        write_stderr(&format!(
            "error: {} line(s) of cargo's output could not be read, so the report may be incomplete\n",
            cargo_output.unreadable.len()
        ));
        return EXIT_TOOL_FAILURE;
    }
    if !job.run {
        return 0;
    }
    let Some(executable) = cargo_output.executable else {
        write_stderr("error: cargo did not report an executable for the program\n");
        return EXIT_TOOL_FAILURE;
    };
    match Command::new(&executable).status() {
        Ok(status) => exit_code_of(&status),
        Err(e) => {
            write_stderr(&format!(
                "error: could not run {}: {e}\n",
                executable.display()
            ));
            EXIT_TOOL_FAILURE
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::ffi::OsStr;

    #[test]
    fn color_follows_the_flag_and_only_auto_looks_at_the_environment() {
        let terminal = true;
        assert!(decide_color(ColorChoice::Always, false, None, None));
        assert!(decide_color(
            ColorChoice::Always,
            false,
            Some(OsStr::new("1")),
            Some("dumb")
        ));
        assert!(!decide_color(ColorChoice::Never, terminal, None, None));
        assert!(decide_color(
            ColorChoice::Auto,
            terminal,
            None,
            Some("xterm")
        ));
        assert!(decide_color(ColorChoice::Auto, terminal, None, None));
        assert!(!decide_color(ColorChoice::Auto, false, None, Some("xterm")));
        assert!(!decide_color(
            ColorChoice::Auto,
            terminal,
            Some(OsStr::new("1")),
            Some("xterm")
        ));
        assert!(
            decide_color(ColorChoice::Auto, terminal, Some(OsStr::new("")), None),
            "an empty NO_COLOR is not set"
        );
        assert!(!decide_color(
            ColorChoice::Auto,
            terminal,
            None,
            Some("dumb")
        ));
    }

    #[test]
    fn the_width_is_columns_or_eighty() {
        assert_eq!(decide_width(Some("120")), 120);
        assert_eq!(decide_width(Some(" 100 ")), 100);
        assert_eq!(decide_width(Some("wide")), 80);
        assert_eq!(decide_width(Some("-5")), 80);
        assert_eq!(decide_width(None), 80);
    }

    #[test]
    fn cargos_could_not_compile_line_is_recognised_with_and_without_colour() {
        assert!(is_cargo_compile_failure(
            "error: could not compile `p` (bin \"p\") due to 1 previous error\n"
        ));
        assert!(is_cargo_compile_failure(
            "\u{1b}[1m\u{1b}[31merror\u{1b}[0m\u{1b}[1m: could not compile `p`\u{1b}[0m\n"
        ));
        assert!(!is_cargo_compile_failure("error: could not compile\n"));
        assert!(!is_cargo_compile_failure(
            "   Compiling p v0.0.1 (error: could not compile `p`)\n"
        ));
        assert!(!is_cargo_compile_failure(
            "warning: could not compile `p`\n"
        ));
    }

    #[test]
    fn words_are_quoted_for_the_unix_shell_only_when_they_need_it() {
        let quote = |word: &str| quote_for(word, false);
        assert_eq!(quote("prog.marigold"), "prog.marigold");
        assert_eq!(
            quote("dir/a-b_c+d=e@f%g,h:i.mg"),
            "dir/a-b_c+d=e@f%g,h:i.mg"
        );
        assert_eq!(quote("my prog.mg"), "'my prog.mg'");
        assert_eq!(quote("it's.mg"), "'it'\\''s.mg'");
        assert_eq!(quote(""), "''");
        assert_eq!(quote("-dash"), "-dash");
        for special in "$~*?#;&|()<>[]{}!\\\"`^ \t\n".chars() {
            let word = format!("a{special}b");
            assert_eq!(quote(&word), format!("'{word}'"), "{special:?}");
        }
    }

    #[test]
    fn words_are_quoted_for_the_windows_shell_in_double_quotes() {
        let quote = |word: &str| quote_for(word, true);
        assert_eq!(quote("prog.marigold"), "prog.marigold");
        assert_eq!(quote("my prog.mg"), "\"my prog.mg\"");
        assert_eq!(quote(""), "\"\"");
        assert_eq!(quote("a$b"), "\"a$b\"");
        assert_eq!(quote("it's.mg"), "\"it's.mg\"");
        assert_eq!(quote("say \"hi\".mg"), "\"say \\\"hi\\\".mg\"");
    }

    #[test]
    fn text_after_a_registry_index_directory_is_kept() {
        let rules = PathRules {
            prefixes: Vec::new(),
            registries: vec!["/cargo/registry/src/".to_string()],
            targets: Vec::new(),
        };
        assert_eq!(
            rules.apply("cannot read /cargo/registry/src/index.crates.io-abc (denied) more"),
            "cannot read registry/ (denied) more"
        );
        assert_eq!(
            rules.apply("cannot read /cargo/registry/src/index.crates.io-abc"),
            "cannot read registry/"
        );
        assert_eq!(
            rules.apply("a /cargo/registry/src/i-1/x.rs b /cargo/registry/src/i-1\\y.rs"),
            "a registry/x.rs b registry/y.rs"
        );
    }

    #[test]
    fn the_rules_know_the_canonical_project_directory_and_the_default_cargo_home() {
        let scratch =
            std::env::temp_dir().join(format!("marigold-pathrules-{}", std::process::id()));
        let real = scratch.join("real");
        let project = real.join("project");
        std::fs::create_dir_all(&project).unwrap();
        #[cfg(unix)]
        {
            let link = scratch.join("link");
            std::os::unix::fs::symlink(&real, &link).unwrap();
            let through_link = link.join("project");
            let rules = PathRules::new(&through_link);
            let canonical = project.canonicalize().unwrap();
            assert_eq!(
                rules.apply(&format!("{}/src/gen.rs", canonical.display())),
                "src/gen.rs",
                "the canonical spelling of a symlinked directory is removed too"
            );
            assert_eq!(
                rules.apply(&format!("{}/src/gen.rs", through_link.display())),
                "src/gen.rs"
            );
        }
        let rules = PathRules::new(&project);
        assert_eq!(rules.apply(&format!("{}/a.rs", project.display())), "a.rs");
        std::fs::remove_dir_all(&scratch).unwrap();
    }

    #[test]
    fn package_names_are_valid_for_any_stem() {
        assert_eq!(package_name("prog"), "prog");
        assert_eq!(package_name("my_prog's"), "my_prog_s");
        assert_eq!(package_name("123abc"), "p_123abc");
        assert_eq!(package_name(""), "p_");
        assert_eq!(package_name("UPPER"), "upper");
        assert_eq!(package_name("h\u{e9}llo"), "h_llo");
        for reserved in [
            "fn",
            "test",
            "build",
            "deps",
            "examples",
            "incremental",
            "nul",
        ] {
            assert_eq!(package_name(reserved), format!("{reserved}_program"));
        }
    }

    #[test]
    fn the_project_directory_and_the_registry_disappear_from_rustc_text() {
        let dir = Path::new("/work/home/.marigold/prog");
        let rules = PathRules {
            prefixes: vec![format!("{}/", dir.display())],
            registries: vec!["/cargo/registry/src/".to_string()],
            targets: vec!["/shared/target/".to_string()],
        };
        assert_eq!(
            rules.apply("--> /work/home/.marigold/prog/src/gen.rs:3:4"),
            "--> src/gen.rs:3:4"
        );
        assert_eq!(
            rules.apply("at /cargo/registry/src/index.crates.io-abc/tokio-1.0.0/src/lib.rs:1"),
            "at registry/tokio-1.0.0/src/lib.rs:1"
        );
        assert_eq!(
            rules.apply("/elsewhere/src/gen.rs"),
            "/elsewhere/src/gen.rs"
        );
        assert_eq!(
            rules.apply("written to '/shared/target/debug/deps/p.long-type-1.txt'"),
            "written to 'target/debug/deps/p.long-type-1.txt'"
        );
    }

    #[test]
    fn text_after_a_registry_index_directory_is_kept_across_lines_and_tabs() {
        let rules = PathRules {
            prefixes: Vec::new(),
            registries: vec!["/cargo/registry/src/".to_string()],
            targets: Vec::new(),
        };
        assert_eq!(
            rules.apply("cannot read /cargo/registry/src/index-abc\nnote: see /x/y.rs"),
            "cannot read registry/\nnote: see /x/y.rs"
        );
        assert_eq!(
            rules.apply("a /cargo/registry/src/index-abc\tmore /x"),
            "a registry/\tmore /x"
        );
    }

    #[test]
    fn the_extended_length_prefix_of_a_windows_project_directory_is_removed_too() {
        let rules = PathRules::new(Path::new(r"\\?\C:\x\proj"));
        assert_eq!(rules.apply(r"C:\x\proj\src\gen.rs"), r"src\gen.rs");
        assert_eq!(rules.apply(r"\\?\C:\x\proj\src\gen.rs"), r"src\gen.rs");
    }

    #[test]
    fn a_machine_without_a_home_directory_is_a_tool_failure_with_status_2() {
        let mut stderr = Vec::new();
        assert_eq!(
            cache_directory_or_exit_code_to(Err("error: no home\n".to_string()), &mut stderr),
            Err(2)
        );
        assert_eq!(stderr, b"error: no home\n");
        assert_eq!(EXIT_TOOL_FAILURE, 2);
        assert_ne!(EXIT_PROGRAM_ERRORS, EXIT_TOOL_FAILURE);
        let mut quiet = Vec::new();
        assert_eq!(
            cache_directory_or_exit_code_to(Ok(PathBuf::from("/h/.marigold")), &mut quiet),
            Ok(PathBuf::from("/h/.marigold"))
        );
        assert!(quiet.is_empty());
    }

    #[test]
    fn the_reserved_names_are_the_four_cargo_directories_and_the_precautions() {
        let cargo_directories = ["build", "deps", "examples", "incremental"];
        let sysroot_crates = ["core", "std", "alloc", "proc_macro", "test"];
        let windows_devices = ["nul", "con", "aux", "prn"];
        let keywords = [
            "as", "break", "const", "continue", "crate", "else", "enum", "extern", "false", "fn",
            "for", "if", "impl", "in", "let", "loop", "match", "mod", "move", "mut", "pub", "ref",
            "return", "self", "static", "struct", "super", "trait", "true", "type", "unsafe",
            "use", "where", "while", "async", "await", "dyn", "abstract", "become", "box", "do",
            "final", "macro", "override", "priv", "typeof", "unsized", "virtual", "yield", "try",
            "gen",
        ];
        let mut all: Vec<&str> = cargo_directories
            .iter()
            .chain(&sysroot_crates)
            .chain(&windows_devices)
            .chain(&keywords)
            .copied()
            .collect();
        let mut table: Vec<&str> = RESERVED_NAMES.to_vec();
        all.sort_unstable();
        table.sort_unstable();
        assert_eq!(table, all);
        for name in &all {
            assert_eq!(package_name(name), format!("{name}_program"), "{name}");
        }
    }

    #[test]
    fn a_target_directory_above_the_project_leaves_the_projects_own_paths_alone() {
        let rules = PathRules {
            prefixes: vec!["/h/.marigold/prog/".to_string()],
            registries: Vec::new(),
            targets: vec!["/h/".to_string()],
        };
        assert_eq!(
            rules.apply("see /h/.marigold/prog/src/gen.rs and /h/other/file"),
            "see src/gen.rs and target/other/file"
        );
    }
}
