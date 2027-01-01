//! `marigold build` / `marigold run` plumbing (issue #400, task T6), tested against a stand-in for
//! `cargo` (no compiler, no network, no wall clock; a plain 60 s hang guard only).
//!
//! The stand-in (`build_support::shim`) prints the JSON a real `cargo build --message-format=json`
//! would print for generated Rust whose bytes the test obtains from `marigold_generate`; every
//! expected position is counted by the test from the Marigold source. Real compiler runs are in
//! `build_e2e.rs` and `claims_cli.rs`.
#![cfg(all(feature = "cli", unix))]

mod build_support;

use build_support::shim::{write_executable, Shim};
use build_support::*;
use marigold_grammar::marigold_generate;
use serde_json::Value;
use std::path::PathBuf;

const SRC: &str = "fn f(x: i32) -> i32 { x + undefined_var }\nrange(0, 3).map(f).return\n";
const GOOD: &str = "fn f(x: i32) -> i32 { x + 1 }\nrange(0, 3).map(f).return\n";
const NAME: &str = "prog.marigold";

struct Case {
    sb: Sandbox,
    shim: Shim,
    program: PathBuf,
    rust: String,
}

impl Case {
    fn new(test: &str, source: &str) -> Case {
        let rust = marigold_generate(source).unwrap().rust;
        Case::with_rust(test, source, rust)
    }

    fn with_rust(test: &str, source: &str, rust: String) -> Case {
        let sb = Sandbox::new(test);
        let shim = Shim::new(&sb);
        let program = sb.write(NAME, source);
        Case {
            sb,
            shim,
            program,
            rust,
        }
    }

    fn manifest(&self) -> String {
        "@MANIFEST@".to_string()
    }

    fn undefined_var_error(&self) -> Value {
        diagnostic(
            "error",
            Some("E0425"),
            "cannot find value `undefined_var` in this scope",
            vec![span_of(
                "src/gen.rs",
                &self.rust,
                "undefined_var",
                true,
                Some("not found in this scope"),
            )],
        )
    }

    fn failing_stream(&self, diagnostics: &[Value]) {
        let m = self.manifest();
        let mut lines: Vec<String> = diagnostics.iter().map(|d| message_line(&m, d)).collect();
        lines.push(finished_line(false));
        self.shim.stdout_template(&lines);
        self.shim.exit_with(101);
    }

    fn succeeding_stream(&self, diagnostics: &[Value], exe: Option<&std::path::Path>) {
        let m = self.manifest();
        let mut lines: Vec<String> = diagnostics.iter().map(|d| message_line(&m, d)).collect();
        lines.push(artifact_line(&m, exe));
        lines.push(finished_line(true));
        self.shim.stdout_template(&lines);
    }

    fn command(&self, subcommand: &str, args: &[&str]) -> std::process::Command {
        let mut c = self.shim.command(&self.sb);
        c.arg(subcommand).args(args).arg(NAME);
        c
    }

    fn run(&self, subcommand: &str, args: &[&str]) -> std::process::Output {
        guarded(self.command(subcommand, args), None)
    }
}

fn exe_script(case: &Case, body: &str) -> PathBuf {
    let path = case.sb.path("fake-program");
    write_executable(&path, &format!("#!/bin/sh\n{body}\n"));
    path
}

fn column_of(source: &str, needle: &str) -> String {
    let (line, col) = line_col(source, needle);
    format!("{NAME}:{line}:{col}")
}

fn strip_sgr(s: &str) -> String {
    let mut out = String::new();
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        if c == '\u{1b}' && chars.peek() == Some(&'[') {
            for d in chars.by_ref() {
                if d == 'm' {
                    break;
                }
            }
        } else {
            out.push(c);
        }
    }
    out
}

const PRELUDE_FILE: &str = "src/main.rs";

fn main_prelude() -> String {
    let src = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("src");
    for entry in std::fs::read_dir(src).unwrap().flatten() {
        let Ok(text) = std::fs::read_to_string(entry.path()) else {
            continue;
        };
        if let Some(at) = text.find("const MAIN_PRELUDE: &str = r#\"") {
            let body = &text[at + "const MAIN_PRELUDE: &str = r#\"".len()..];
            return body[..body.find("\"#;").unwrap()].replace("\r\n", "\n");
        }
    }
    panic!("MAIN_PRELUDE not found in marigold/src (the prelude `run` has always used)");
}

#[test]
fn build_writes_the_generated_project_and_gen_rs_is_what_emit_prints() {
    let case = Case::new("layout", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    case.run("build", &[]);

    let gen = case.sb.read_project_file("prog", "src/gen.rs");
    assert_eq!(
        gen,
        case.rust.as_bytes(),
        "gen.rs is marigold_generate's text"
    );
    let mut emit = marigold(&case.sb);
    let emitted = guarded(
        {
            emit.arg("emit").arg(NAME);
            emit
        },
        None,
    );
    assert_eq!(code(&emitted), 0);
    assert_eq!(
        emitted.stdout, gen,
        "gen.rs is byte for byte `marigold emit`"
    );

    let main = String::from_utf8(case.sb.read_project_file("prog", PRELUDE_FILE)).unwrap();
    let prelude = main_prelude();
    assert!(
        main.starts_with(&prelude),
        "the prelude `run` always used comes first"
    );
    assert!(main.contains("include!(\"gen.rs\")"), "{main}");
    assert!(main.contains("#[tokio::main]"));
    assert!(main.contains("marigold_print_json!(item)"));
    assert!(
        !main.contains("marigold::m!("),
        "no m!() call is left: {main}"
    );
    assert!(
        !main.contains("undefined_var"),
        "the program text is only in gen.rs"
    );

    let manifest = String::from_utf8(case.sb.read_project_file("prog", "Cargo.toml")).unwrap();
    assert!(manifest.contains("name = \"prog\""), "{manifest}");
    assert!(manifest.contains("edition = \"2021\""));
    assert!(manifest.contains("features = [\"tokio\", \"io\"]"));
    assert!(manifest.contains("tokio = { version = \"1\", features = [\"full\"]}"));
    assert!(manifest.contains(&env!("CARGO_MANIFEST_DIR").replace('\\', "\\\\")));
    assert!(
        manifest.lines().any(|l| l.trim() == "[workspace]"),
        "an empty [workspace] keeps rustc's file names relative to the project even when an \
         ancestor directory is a workspace: {manifest}"
    );
}

#[test]
fn the_generated_file_has_the_stage_variant_of_the_features_this_binary_was_built_with() {
    let case = Case::new("variant", GOOD);
    case.succeeding_stream(&[], None);
    case.run("build", &[]);
    let gen = String::from_utf8(case.sb.read_project_file("prog", "src/gen.rs")).unwrap();
    let parallel = cfg!(any(feature = "tokio", feature = "async-std"));
    assert_eq!(gen.contains(".buffered("), parallel, "{gen}");
    assert_eq!(
        gen.contains("::map(f)") || gen.contains(".map(f)"),
        !parallel,
        "{gen}"
    );
}

#[test]
fn cargo_is_called_once_with_exactly_the_documented_arguments() {
    let case = Case::new("argv", GOOD);
    case.succeeding_stream(&[], None);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    let manifest = case.sb.project("prog").join("Cargo.toml");
    let calls = case.shim.invocations();
    assert_eq!(calls.len(), 1);
    let args: Vec<&str> = calls[0]
        .iter()
        .filter_map(|l| l.strip_prefix("arg="))
        .collect();
    assert_eq!(args[0], "build");
    let mut rest: Vec<&str> = args[1..].to_vec();
    rest.sort_unstable();
    let manifest = manifest.to_str().unwrap().to_string();
    let mut want = vec![
        "--message-format=json",
        "--release",
        "--manifest-path",
        &manifest,
    ];
    want.sort_unstable();
    assert_eq!(
        rest, want,
        "build, optimized by default, JSON diagnostics, this manifest"
    );
    let at = args.iter().position(|a| *a == "--manifest-path").unwrap();
    assert_eq!(args[at + 1], manifest);

    case.run("build", &["--unoptimized"]);
    case.run("build", &["-u"]);
    let calls = case.shim.invocations();
    assert_eq!(calls.len(), 3);
    for c in &calls[1..] {
        assert!(!c.iter().any(|l| l == "arg=--release"), "{c:?}");
        assert!(c.iter().any(|l| l == "arg=--message-format=json"));
    }
    assert!(
        calls.iter().all(|c| !c
            .iter()
            .any(|l| l.contains("offline") && l.starts_with("arg="))),
        "marigold leaves --offline/--locked to the user's cargo configuration"
    );
}

#[test]
fn run_builds_once_and_never_calls_cargo_run() {
    let case = Case::new("runonce", GOOD);
    let exe = exe_script(&case, "printf 'hello\\n'");
    case.succeeding_stream(&[], Some(&exe));
    let out = case.run("run", &["-u"]);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "hello\n");
    let calls = case.shim.invocations();
    assert_eq!(
        calls.len(),
        1,
        "one cargo invocation, then the program itself"
    );
    assert_eq!(calls[0][0], "arg=build");
    assert!(!calls[0].iter().any(|l| l == "arg=run"));
    assert!(
        !calls[0].iter().any(|l| l == "arg=--release"),
        "-u keeps the debug profile"
    );
}

#[test]
fn the_cargo_variable_selects_the_cargo_program_and_a_missing_one_is_exit_two() {
    let case = Case::new("nocargo", GOOD);
    let mut c = case.command("build", &[]);
    c.env("CARGO", case.sb.path("does-not-exist/cargo"));
    let out = guarded(c, None);
    assert_eq!(code(&out), 2, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "");
    assert!(
        text(&out.stderr).contains("could not run `"),
        "{}",
        text(&out.stderr)
    );
    let mut c = case.command("build", &["--format", "json"]);
    c.env("CARGO", case.sb.path("does-not-exist/cargo"));
    let out = guarded(c, None);
    assert_eq!(code(&out), 2);
    assert_eq!(
        text(&out.stdout),
        "",
        "stdout is a complete document or empty"
    );
    assert!(case.shim.invocations().is_empty());
}

#[test]
fn a_syntax_error_exits_one_before_cargo_and_reads_exactly_like_emit() {
    let case = Case::with_rust("syntax", "range(0,", String::new());
    for (subcommand, args, emit_args) in [
        ("build", vec![], vec![]),
        ("run", vec![], vec![]),
        ("build", vec!["--format", "json"], vec!["--format", "json"]),
    ] {
        let out = case.run(subcommand, &args);
        assert_eq!(code(&out), 1, "{subcommand}");
        assert_eq!(text(&out.stdout), "", "{subcommand}: stdout stays empty");
        let mut e = case.shim.command(&case.sb);
        e.arg("emit").args(&emit_args).arg(NAME);
        let emitted = guarded(e, None);
        assert_eq!(code(&emitted), 1);
        assert_eq!(
            text(&out.stderr),
            text(&emitted.stderr),
            "{subcommand} {args:?}: the same diagnostics, in the same format, as emit"
        );
        assert!(text(&out.stderr).contains(&format!("{NAME}:1:")) || args.contains(&"--format"));
    }
    assert!(
        case.shim.invocations().is_empty(),
        "cargo was never started"
    );
    assert!(
        !case.sb.project("prog").join("src/main.rs").exists(),
        "nothing is written for a program that does not compile"
    );
}

#[test]
fn a_syntax_error_shows_the_source_line_with_carets_and_says_what_was_expected() {
    let case = Case::with_rust(
        "syntax-excerpt",
        "fn double(x: i32) -> i32 { x * 2 }\n\nrange(0, 3).map(double).retur\n",
        String::new(),
    );
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 1);
    assert_eq!(text(&out.stdout), "");
    let err = text(&out.stderr);
    assert!(
        err.starts_with(&format!(
            "{NAME}:3:25: error[syntax-error]: expected a stream function"
        )),
        "{err}"
    );
    assert!(
        err.ends_with("\n  |\n3 | range(0, 3).map(double).retur\n  |                         ^\n"),
        "{err}"
    );
    assert!(
        !err.contains("free_text") && !err.contains("output_function"),
        "{err}"
    );
}

#[test]
fn unreadable_input_is_exit_two_with_empty_stdout_and_no_cargo() {
    let case = Case::new("unreadable", GOOD);
    case.sb.write("bad.marigold", b"range(0, 3).return\xff");
    case.sb.write("dir.marigold", "");
    std::fs::remove_file(case.sb.path("dir.marigold")).unwrap();
    std::fs::create_dir(case.sb.path("dir.marigold")).unwrap();
    for (file, subcommand) in [
        ("missing.marigold", "build"),
        ("bad.marigold", "build"),
        ("dir.marigold", "build"),
        ("bad.marigold", "run"),
    ] {
        let mut c = case.shim.command(&case.sb);
        c.arg(subcommand).arg(file);
        let out = guarded(c, None);
        assert_eq!(code(&out), 2, "{subcommand} {file}");
        assert_eq!(text(&out.stdout), "");
        assert!(
            text(&out.stderr).starts_with("error: could not read "),
            "{}",
            text(&out.stderr)
        );
        assert!(text(&out.stderr).contains(file));
    }
    assert!(case.shim.invocations().is_empty());
}

#[test]
fn a_program_on_stdin_is_displayed_as_stdin_and_built_as_marigold_program() {
    let case = Case::new("stdin", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.shim.command(&case.sb);
    c.arg("build");
    let out = guarded(c, Some(SRC.as_bytes()));
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let (line, col) = line_col(SRC, "undefined_var");
    assert!(
        text(&out.stderr).contains(&format!("--> <stdin>:{line}:{col} [d1]")),
        "{}",
        text(&out.stderr)
    );
    assert_eq!(
        case.sb.read_project_file("marigold_program", "src/gen.rs"),
        marigold_generate(SRC).unwrap().rust.as_bytes()
    );
}

#[test]
fn a_compile_error_is_reported_on_stderr_in_marigold_terms_with_exit_one() {
    let case = Case::new("golden1", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 1);
    assert_eq!(text(&out.stdout), "", "stdout is reserved for the program");
    let at = column_of(SRC, "undefined_var");
    let expected = format!(
        "error[E0425]: cannot find value `undefined_var` in this scope\n \
         --> {at} [d1]\n  |\n1 | fn f(x: i32) -> i32 {{ x + undefined_var }}\n  \
         |                           ^^^^^^^^^^^^^ not found in this scope\n  \
         = in the body of fn `f`\n  \
         = more: marigold build {NAME} --only d1 --detail context\n\n1 error shown\n"
    );
    assert_eq!(text(&out.stderr), expected);
}

#[test]
fn every_detail_level_has_its_own_depth_and_names_the_next_command() {
    let case = Case::new("levels", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let at = column_of(SRC, "undefined_var");
    let mut wide = case.command("build", &["--detail", "summary"]);
    wide.env("COLUMNS", "200");
    let level0 = guarded(wide, None);
    assert_eq!(
        text(&level0.stderr),
        format!(
            "error[E0425]: cannot find value `undefined_var` in this scope --> {at} [d1]\n\n\
             1 error shown\nmore: marigold build {NAME} --only d1 --detail snippet   (expand one diagnostic)\n"
        )
    );
    for (flag, name) in [
        ("0", "summary"),
        ("1", "snippet"),
        ("2", "context"),
        ("3", "raw"),
    ] {
        let by_number = case.run("build", &["--detail", flag]);
        let by_name = case.run("build", &["--detail", name]);
        assert_eq!(
            text(&by_number.stderr),
            text(&by_name.stderr),
            "{flag} == {name}"
        );
    }
    let rendered: Vec<String> = ["summary", "snippet", "context", "raw"]
        .iter()
        .map(|d| text(&case.run("build", &["--detail", d]).stderr).to_string())
        .collect();
    for pair in rendered.windows(2) {
        assert!(pair[1].len() > pair[0].len(), "each level adds information");
    }
    assert!(rendered[3].contains("rustc said (about the generated Rust, verbatim):"));
    assert!(!rendered[2].contains("rustc said"));
    assert!(rendered[2].contains("generated Rust:"));
    assert!(
        rendered[2].trim_end().ends_with(&format!(
            "generated Rust: {}/src/gen.rs",
            case.sb.project("prog").display()
        )) || rendered[2].contains(&format!("{}/src/gen.rs", case.sb.project("prog").display())),
        "a context-level report says where the generated file is:\n{}",
        rendered[2]
    );
    assert!(
        !rendered[1].contains("/src/gen.rs\n"),
        "not at the snippet level"
    );
    assert_eq!(code(&case.run("build", &["--detail", "raw"])), 1);

    let (gen_line, gen_col) = line_col(&case.rust, "undefined_var");
    assert!(
        rendered[3].contains(&format!("src/gen.rs:{gen_line}:{gen_col}")),
        "the raw level quotes rustc's own position inside gen.rs ({gen_line}:{gen_col}):\n{}",
        rendered[3]
    );
    let json = case.run("build", &["--format", "json", "--detail", "raw"]);
    let doc: Value = serde_json::from_slice(&json.stdout).unwrap();
    let generated = &doc["diagnostics"][0]["generated"];
    assert_eq!(generated["line"], gen_line, "{doc}");
    assert_eq!(generated["column"], gen_col, "{doc}");
}

#[test]
fn an_invalid_flag_value_is_a_usage_error_before_anything_happens() {
    let case = Case::new("usage", GOOD);
    for args in [
        vec!["--detail", "9"],
        vec!["--detail", "loud"],
        vec!["--color", "sometimes"],
        vec!["--limit", "many"],
        vec!["--format", "xml"],
        vec!["--frobnicate"],
    ] {
        let out = case.run("build", &args);
        assert_eq!(code(&out), 2, "{args:?}: {}", text(&out.stderr));
        assert_eq!(text(&out.stdout), "");
        assert!(
            text(&out.stderr).contains(args[0]),
            "{args:?}: {}",
            text(&out.stderr)
        );
    }
    let out = case.run("run", &["--format", "json"]);
    assert_eq!(
        code(&out),
        2,
        "run has no JSON mode: stdout belongs to the program"
    );
    assert!(case.shim.invocations().is_empty());
    assert!(
        !case.sb.project("prog").exists(),
        "usage errors write nothing"
    );
}

#[test]
fn json_mode_puts_exactly_one_document_on_stdout_and_nothing_on_stderr() {
    let case = Case::new("json", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let out = case.run("build", &["--format", "json"]);
    assert_eq!(code(&out), 1);
    assert_eq!(text(&out.stderr), "", "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).expect("stdout is one JSON document");
    assert!(out.stdout.ends_with(b"}\n"));
    assert_eq!(doc["version"], 1);
    assert_eq!(doc["file"], NAME);
    assert_eq!(
        doc["detail"]["name"], "summary",
        "agents start at the summary"
    );
    assert_eq!(doc["counts"]["errors"], 1);
    let d = &doc["diagnostics"][0];
    assert_eq!(d["id"], "d1");
    assert_eq!(d["code"], "E0425");
    let (line, col) = line_col(SRC, "undefined_var");
    let start = SRC.find("undefined_var").unwrap();
    assert_eq!(d["location"]["range"]["start_line"], line);
    assert_eq!(d["location"]["range"]["start_column"], col);
    assert_eq!(d["location"]["range"]["start"], start);
    assert_eq!(d["location"]["range"]["end"], start + "undefined_var".len());
    assert_eq!(d["location"]["precision"], "exact");
    let hints = d["disclosure"]["next"].as_array().unwrap();
    assert_eq!(hints.len(), 3);
    for (hint, level) in hints.iter().zip(["snippet", "context", "raw"]) {
        let command = format!("marigold build --format json {NAME} --only d1 --detail {level}");
        assert_eq!(hint["command"], command);
        assert_eq!(
            hint["args"],
            serde_json::json!(["--only", "d1", "--detail", level])
        );
    }
}

#[test]
fn json_mode_on_success_is_still_one_complete_document() {
    let case = Case::new("jsonok", GOOD);
    case.succeeding_stream(&[], None);
    let out = case.run("build", &["--format", "json", "--detail", "context"]);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(doc["counts"]["errors"], 0);
    assert_eq!(doc["diagnostics"], serde_json::json!([]));
    assert_eq!(doc["detail"]["name"], "context");
    assert_eq!(text(&out.stderr), "");
}

#[test]
fn json_mode_without_a_document_leaves_stdout_empty() {
    let case = Case::new("jsonfail", GOOD);
    case.shim.stdout_template(&[]);
    case.shim.exit_with(101);
    case.shim
        .stderr_text("error: failed to select a version for `serde`\n");
    let out = case.run("build", &["--format", "json"]);
    assert_eq!(code(&out), 2);
    assert_eq!(text(&out.stdout), "");
    assert!(text(&out.stderr).contains("error: failed to select a version for `serde`"));
}

#[test]
fn only_selects_diagnostics_by_id_in_every_spelling_and_reports_unknown_ids() {
    let case = Case::new("only", SRC);
    let second = diagnostic(
        "error",
        Some("E0308"),
        "mismatched types",
        vec![span_of(
            "src/gen.rs",
            &case.rust,
            "x + undefined_var",
            true,
            Some("expected `i32`"),
        )],
    );
    case.failing_stream(&[case.undefined_var_error(), second]);
    let all = case.run("build", &["--detail", "summary"]);
    assert_eq!(text(&all.stderr).matches("[d").count(), 2);
    let first = case.run("build", &["--only", "d1", "--detail", "summary"]);
    assert!(
        text(&first.stderr).contains("mismatched types"),
        "ids follow source order"
    );
    assert!(!text(&first.stderr).contains("undefined_var"));
    let one = case.run("build", &["--only", "d2", "--detail", "summary"]);
    assert!(text(&one.stderr).contains("undefined_var"));
    assert!(!text(&one.stderr).contains("mismatched types"));
    let both_comma = case.run("build", &["--only", "d1,d2", "--detail", "summary"]);
    let both_twice = case.run(
        "build",
        &["--only", "d1", "--only", "d2", "--detail", "summary"],
    );
    assert_eq!(text(&both_comma.stderr), text(&both_twice.stderr));
    assert_eq!(text(&both_comma.stderr).matches("[d").count(), 2);
    let unknown = case.run("build", &["--only", "d9"]);
    assert_eq!(
        code(&unknown),
        1,
        "an unselected error still fails the build"
    );
    assert!(
        text(&unknown.stderr).contains("error: no diagnostic with id `d9` (ids run from d1 to d2)"),
        "{}",
        text(&unknown.stderr)
    );
    let json = case.run("build", &["--format", "json", "--only", "d9"]);
    let doc: Value = serde_json::from_slice(&json.stdout).unwrap();
    assert_eq!(doc["unknown_ids"], serde_json::json!(["d9"]));
}

#[test]
fn limit_and_show_noise_reach_the_renderer() {
    let case = Case::new("limit", SRC);
    let second = diagnostic(
        "error",
        Some("E0308"),
        "mismatched types",
        vec![span_of(
            "src/gen.rs",
            &case.rust,
            "x + undefined_var",
            true,
            None,
        )],
    );
    let noise = diagnostic(
        "warning",
        Some("unused_mut"),
        "variable does not need to be mutable",
        vec![span_of(
            "src/gen.rs",
            &case.rust,
            "mut all_streams",
            true,
            Some("help: remove this `mut`"),
        )],
    );
    case.failing_stream(&[case.undefined_var_error(), second, noise]);
    let blocks = |out: &std::process::Output| {
        text(&out.stderr)
            .lines()
            .filter(|l| l.starts_with(" --> "))
            .count()
    };
    assert_eq!(blocks(&case.run("build", &["--limit", "0"])), 0);
    assert_eq!(blocks(&case.run("build", &["--limit", "1"])), 1);
    assert_eq!(blocks(&case.run("build", &[])), 2);
    let hidden = case.run("build", &[]);
    assert!(
        text(&hidden.stderr).contains("hidden: 1 warning from generated code"),
        "{}",
        text(&hidden.stderr)
    );
    assert!(!text(&hidden.stderr).contains("unused_mut"));
    let shown = case.run("build", &["--show-noise"]);
    assert!(
        text(&shown.stderr).contains("warning[unused_mut]"),
        "{}",
        text(&shown.stderr)
    );
}

#[test]
fn warnings_about_generated_code_are_silent_and_never_fail_a_build() {
    let case = Case::new("noise", GOOD);
    let noise = diagnostic(
        "warning",
        Some("unused_mut"),
        "variable does not need to be mutable",
        vec![span_of(
            "src/gen.rs",
            &case.rust,
            "mut all_streams",
            true,
            Some("help: remove this `mut`"),
        )],
    );
    case.succeeding_stream(&[noise], None);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 0);
    assert_eq!(
        (text(&out.stdout), text(&out.stderr)),
        ("", ""),
        "a clean build says nothing"
    );
    let shown = case.run("build", &["--show-noise"]);
    assert_eq!(code(&shown), 0, "even shown, a warning is not an error");
    assert!(text(&shown.stderr).contains("warning[unused_mut]"));
}

#[test]
fn a_warning_in_the_users_code_is_shown_on_stderr_and_does_not_stop_run() {
    let source = "fn f(x: i32) -> i32 { let y = 1; x }\nrange(0, 3).map(f).return\n";
    let case = Case::new("warn", source);
    let rust = marigold_generate(source).unwrap().rust;
    let warning = diagnostic(
        "warning",
        Some("unused_variables"),
        "unused variable: `y`",
        vec![span_of(
            "src/gen.rs",
            &rust,
            "y = 1",
            true,
            Some("help: if this is intentional, prefix it with an underscore: `_y`"),
        )],
    );
    let exe = exe_script(&case, "printf '0\\n1\\n2\\n'");
    case.succeeding_stream(&[warning], Some(&exe));
    let out = case.run("run", &[]);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(
        text(&out.stdout),
        "0\n1\n2\n",
        "stdout is the program's and only the program's"
    );
    let (line, col) = line_col(source, "y = 1");
    assert!(
        text(&out.stderr).contains(&format!(
            "warning[unused_variables]: unused variable: `y`\n --> {NAME}:{line}:{col} [d1]"
        )),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn the_exit_code_says_who_failed() {
    let case = Case::new("exit", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    assert_eq!(
        code(&case.run("build", &[])),
        1,
        "the program has a compile error"
    );

    case.shim.stdout_template(&[]);
    case.shim.exit_with(101);
    case.shim
        .stderr_text("error: failed to download `tokio v1.0.0`\n");
    let out = case.run("build", &[]);
    assert_eq!(
        code(&out),
        2,
        "cargo failed and has nothing to say about the program"
    );
    assert_eq!(text(&out.stdout), "");
    assert!(
        text(&out.stderr).starts_with("error: failed to download `tokio v1.0.0`\n"),
        "cargo's own words come first"
    );
    assert!(
        text(&out.stderr)
            .contains("cargo failed (exit status 101) without a diagnostic for your program"),
        "{}",
        text(&out.stderr)
    );

    let dependency = serde_json::json!({
        "reason": "compiler-message", "package_id": "other 0.1.0", "manifest_path": "/elsewhere/Cargo.toml",
        "target": {"kind": ["lib"], "name": "other"},
        "message": diagnostic("error", Some("E0432"), "unresolved import `x`", vec![]),
    });
    case.shim
        .stdout_template(&[dependency.to_string(), finished_line(false)]);
    case.shim.stderr_text("");
    let out = case.run("build", &[]);
    assert_eq!(
        code(&out),
        2,
        "a dependency that does not compile is not the user's program"
    );
    assert!(
        text(&out.stderr).contains("error: unresolved import `x`"),
        "its own rendering is shown: {}",
        text(&out.stderr)
    );

    case.shim.stdout_template(&[]);
    case.shim.exit_with(0);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 0, "cargo succeeded");
}

#[test]
fn colour_is_chosen_by_the_flag_and_never_leaks_into_json_or_pipes() {
    let case = Case::new("colour", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let plain = case.run("build", &["--color", "never"]);
    assert!(!text(&plain.stderr).contains('\u{1b}'));
    let piped_default = case.run("build", &[]);
    assert_eq!(
        text(&piped_default.stderr),
        text(&plain.stderr),
        "a pipe is not a terminal"
    );
    let always = case.run("build", &["--color", "always"]);
    assert!(
        text(&always.stderr).contains("\u{1b}[1;31m"),
        "errors are bold red"
    );
    assert_eq!(strip_sgr(text(&always.stderr)), text(&plain.stderr));
    let mut c = case.command("build", &["--color", "always"]);
    c.env("NO_COLOR", "1");
    assert!(
        text(&guarded(c, None).stderr).contains('\u{1b}'),
        "an explicit flag beats NO_COLOR"
    );
    let mut c = case.command("build", &["--color", "auto"]);
    c.env("NO_COLOR", "1").env("CLICOLOR_FORCE", "1");
    assert!(!text(&guarded(c, None).stderr).contains('\u{1b}'));
    let json = case.run("build", &["--format", "json", "--color", "always"]);
    assert!(!json.stdout.contains(&0x1b) && json.stderr.is_empty());
    let human_stdout = case.run("build", &["--color", "always"]);
    assert_eq!(text(&human_stdout.stdout), "");
}

#[test]
fn the_terminal_width_comes_from_columns_and_bounds_every_line() {
    let case = Case::new("width", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut longest = std::collections::BTreeMap::new();
    for (columns, bound) in [
        ("60", 60),
        ("80", 80),
        ("120", 120),
        ("nonsense", 80),
        ("5", 60),
        ("100000", 400),
    ] {
        let mut c = case.command("build", &["--detail", "summary"]);
        c.env("COLUMNS", columns);
        let out = guarded(c, None);
        let mut widest = 0;
        for line in text(&out.stderr)
            .lines()
            .filter(|l| !l.starts_with("more:"))
        {
            assert!(line.chars().count() <= bound, "COLUMNS={columns}: {line:?}");
            widest = widest.max(line.chars().count());
        }
        longest.insert(columns, widest);
    }
    assert!(longest["80"] > longest["60"], "{longest:?}");
    assert!(
        longest["120"] > longest["80"],
        "a wider terminal shows more: {longest:?}"
    );
    assert_eq!(longest["nonsense"], longest["80"], "{longest:?}");
    assert_eq!(
        longest["5"], longest["60"],
        "narrower than 60 is 60: {longest:?}"
    );
    assert_eq!(
        longest["100000"], longest["120"],
        "the natural width of the line, far below the 400 bound: {longest:?}"
    );
}

#[test]
fn hint_commands_quote_the_file_name_for_the_shell() {
    let case = Case::new("quote", SRC);
    case.sb.write("my prog's.marigold", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.shim.command(&case.sb);
    c.arg("build").arg("my prog's.marigold");
    let out = guarded(c, None);
    assert!(
        text(&out.stderr)
            .contains("= more: marigold build 'my prog'\\''s.marigold' --only d1 --detail context"),
        "{}",
        text(&out.stderr)
    );
    assert!(
        case.sb.project("my_prog_s").join("src/gen.rs").exists(),
        "snake-cased project name as before"
    );
}

const MALFORMED_MESSAGE: &str =
    r#"{"reason":"compiler-message","manifest_path":"@MANIFEST@","message":{"message":5}}"#;

fn is_not_json_then_a_clean_build(case: &Case) {
    case.shim.raw_stdout_template(&format!(
        "this is not json\n{}\n{}\n",
        artifact_line("@MANIFEST@", None),
        finished_line(true)
    ));
}

#[test]
fn cargo_output_that_cannot_be_read_is_shown_on_stderr_and_fails_the_build() {
    let case = Case::new("damaged", GOOD);
    is_not_json_then_a_clean_build(&case);
    let out = case.run("build", &[]);
    assert_eq!(
        code(&out),
        2,
        "a report that may be missing diagnostics is not a clean build"
    );
    assert_eq!(text(&out.stdout), "");
    let err = text(&out.stderr);
    assert!(
        err.contains("error: could not read line 1 of cargo's output"),
        "{err}"
    );
    assert!(
        err.contains("this is not json"),
        "the line is quoted: {err}"
    );
    assert!(
        err.trim_end().ends_with(
            "line(s) of cargo's output could not be read, so the report may be incomplete"
        ),
        "{err}"
    );

    case.shim.stdout_template(&[
        MALFORMED_MESSAGE.to_string(),
        artifact_line("@MANIFEST@", None),
        finished_line(true),
    ]);
    let out = case.run("build", &[]);
    assert_eq!(
        code(&out),
        2,
        "a diagnostic that cannot be read is the same"
    );
    assert!(
        text(&out.stderr).contains("could not read line 1 of cargo's output"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_damaged_stream_leaves_json_stdout_empty_unless_the_program_has_an_error() {
    let case = Case::new("damaged-json", SRC);
    is_not_json_then_a_clean_build(&case);
    let out = case.run("build", &["--format", "json"]);
    assert_eq!(code(&out), 2);
    assert_eq!(text(&out.stdout), "", "a document with no errors would lie");
    assert!(
        text(&out.stderr).contains("this is not json"),
        "{}",
        text(&out.stderr)
    );

    let m = case.manifest();
    case.shim.stdout_template(&[
        "this is not json".to_string(),
        message_line(&m, &case.undefined_var_error()),
        finished_line(false),
    ]);
    case.shim.exit_with(101);
    let out = case.run("build", &["--format", "json"]);
    assert_eq!(
        code(&out),
        1,
        "the error in the program is still the verdict"
    );
    let doc: Value =
        serde_json::from_slice(&out.stdout).expect("the errors that were read are reported");
    assert_eq!(doc["counts"]["errors"], 1);
    assert!(
        text(&out.stderr).contains("could not read line 1 of cargo's output"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_damaged_stream_does_not_start_the_program() {
    let case = Case::new("damaged-run", GOOD);
    let sentinel = case.sb.path("started");
    let exe = exe_script(&case, &format!("touch '{}'", sentinel.display()));
    let m = case.manifest();
    case.shim.stdout_template(&[
        MALFORMED_MESSAGE.to_string(),
        artifact_line(&m, Some(&exe)),
        finished_line(true),
    ]);
    let out = case.run("run", &[]);
    assert_eq!(code(&out), 2, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "");
    assert!(
        !sentinel.exists(),
        "a build whose report is unreliable is not run"
    );
}

#[test]
fn only_the_first_unreadable_lines_are_quoted() {
    let case = Case::new("damaged-many", GOOD);
    let mut text_out = String::new();
    for n in 0..9 {
        text_out.push_str(&format!("garbage {n}\n"));
    }
    text_out.push_str(&format!(
        "{}\n{}\n",
        artifact_line("@MANIFEST@", None),
        finished_line(true)
    ));
    case.shim.raw_stdout_template(&text_out);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2);
    let err = text(&out.stderr);
    assert_eq!(err.matches("could not read line").count(), 5, "{err}");
    assert!(
        err.contains("garbage 4") && !err.contains("garbage 5"),
        "{err}"
    );
    assert!(
        err.contains("and 4 more lines of cargo's output could not be read"),
        "{err}"
    );
    assert!(
        err.contains("9 line(s) of cargo's output could not be read"),
        "{err}"
    );
}

#[test]
fn control_characters_in_unreadable_lines_are_escaped() {
    let case = Case::new("damaged-escape", GOOD);
    case.shim
        .raw_stdout_template(&format!("\u{1b}[31mred\u{7}\n{}\n", finished_line(true)));
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2);
    assert!(
        !text(&out.stderr).contains('\u{1b}') && !text(&out.stderr).contains('\u{7}'),
        "{:?}",
        text(&out.stderr)
    );
    assert!(
        text(&out.stderr).contains("\\u{1b}[31mred\\u{7}"),
        "{:?}",
        text(&out.stderr)
    );
}

#[test]
fn a_symlinked_home_does_not_hide_the_diagnostics() {
    let case = Case::new("symlink", SRC);
    let real = case.sb.path("real-home");
    std::fs::create_dir_all(&real).unwrap();
    let link = case.sb.path("link-home");
    std::os::unix::fs::symlink(&real, &link).unwrap();
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.shim.command(&case.sb);
    c.env("HOME", &link).arg("build").arg(NAME);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1);
    assert!(
        text(&out.stderr).contains(&format!("--> {} [d1]", column_of(SRC, "undefined_var"))),
        "the manifest path cargo prints (canonical) matches the one marigold wrote (through the link): {}",
        text(&out.stderr)
    );
}

#[test]
fn building_creates_only_the_cache_project_and_rewrites_nothing_that_is_unchanged() {
    let case = Case::new("hygiene", GOOD);
    case.succeeding_stream(&[], None);
    let before: Vec<_> = std::fs::read_dir(&case.sb.root)
        .unwrap()
        .map(|e| e.unwrap().file_name())
        .collect();
    case.run("build", &[]);
    let after: Vec<_> = std::fs::read_dir(&case.sb.root)
        .unwrap()
        .map(|e| e.unwrap().file_name())
        .collect();
    assert_eq!(
        before, after,
        "no file next to the program, none in the working directory"
    );
    assert_eq!(
        std::fs::read_dir(&case.sb.tmp).unwrap().count(),
        0,
        "no temporary file is left behind"
    );
    let home_entries: Vec<_> = std::fs::read_dir(&case.sb.home)
        .unwrap()
        .map(|e| e.unwrap().file_name().to_string_lossy().into_owned())
        .collect();
    assert_eq!(home_entries, [".marigold"]);

    let old = std::time::SystemTime::UNIX_EPOCH + std::time::Duration::from_secs(1_000_000_000);
    let project = case.sb.project("prog");
    for file in ["src/gen.rs", "src/main.rs", "Cargo.toml"] {
        let f = std::fs::File::options()
            .write(true)
            .open(project.join(file))
            .unwrap();
        f.set_modified(old).unwrap();
    }
    case.run("build", &[]);
    for file in ["src/gen.rs", "src/main.rs", "Cargo.toml"] {
        let modified = std::fs::metadata(project.join(file))
            .unwrap()
            .modified()
            .unwrap();
        assert_eq!(
            modified, old,
            "{file} is unchanged, so it is not rewritten and cargo sees a fresh crate"
        );
    }
}

#[test]
fn an_edited_program_replaces_the_generated_file_and_clean_removes_the_project() {
    let case = Case::new("edit", GOOD);
    case.succeeding_stream(&[], None);
    case.run("build", &[]);
    let first = case.sb.read_project_file("prog", "src/gen.rs");
    std::fs::write(&case.program, "range(0, 7).return\n").unwrap();
    case.run("build", &[]);
    let second = case.sb.read_project_file("prog", "src/gen.rs");
    assert_ne!(first, second);
    assert_eq!(
        second,
        marigold_generate("range(0, 7).return\n")
            .unwrap()
            .rust
            .as_bytes()
    );
    let mut c = marigold(&case.sb);
    c.arg("clean").arg(NAME);
    assert_eq!(code(&guarded(c, None)), 0);
    assert!(!case.sb.project("prog").exists());
}

#[test]
fn crlf_and_unicode_sources_are_generated_untrimmed_and_mapped_by_scalar_columns() {
    let source = "fn f(x: i32) -> i32 {\r\n    let note = \"\u{e9}\u{1f600}\"; x + undefined_var\r\n}\r\nrange(0, 3).map(f).return\r\n\r\n";
    let case = Case::new("crlf", source);
    case.failing_stream(&[case.undefined_var_error()]);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 1);
    assert_eq!(
        case.sb.read_project_file("prog", "src/gen.rs"),
        marigold_generate(source).unwrap().rust.as_bytes(),
        "the source is not trimmed or normalised before generation"
    );
    let (line, col) = line_col(source, "undefined_var");
    assert_eq!((line, col), (2, 26), "the emoji counts as one column");
    assert!(
        text(&out.stderr).contains(&format!("--> {NAME}:2:26 [d1]")),
        "{}",
        text(&out.stderr)
    );
    assert!(
        !text(&out.stderr).contains('\r'),
        "no carriage return reaches the terminal"
    );
}

#[test]
fn leading_blank_lines_and_indentation_stay_so_that_positions_index_the_file_on_disk() {
    let source = "\n\n   fn f(x: i32) -> i32 { x + undefined_var }\n   range(0, 3).map(f).return\n";
    let case = Case::new("leading", source);
    case.failing_stream(&[case.undefined_var_error()]);
    let out = case.run("build", &["--format", "json"]);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_str(text(&out.stdout)).unwrap();
    let start = source.find("undefined_var").unwrap();
    let range = &doc["diagnostics"][0]["location"]["range"];
    assert_eq!(range["start"], start);
    assert_eq!(range["end"], start + "undefined_var".len());
    assert_eq!(range["start_line"], 3);
    assert_eq!(range["start_column"], 30);
    assert_eq!(line_col(source, "undefined_var"), (3, 30));
}

#[test]
fn cargo_never_reads_marigolds_standard_input() {
    let case = Case::new("cargo-stdin", GOOD);
    case.succeeding_stream(&[], None);
    case.shim.record_stdin();
    let out = guarded(case.command("build", &[]), Some(b"belongs to the user\n"));
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(case.shim.invocations().len(), 1);
    assert_eq!(
        case.shim.stdin_seen(),
        b"",
        "cargo (and so build scripts) get an empty stdin, they cannot swallow piped data"
    );
}

#[test]
fn run_passes_the_programs_bytes_streams_and_exit_status_through_untouched() {
    let case = Case::new("passthrough", GOOD);
    let exe = exe_script(
        &case,
        "printf 'a\\r\\n\\377\\000b'; printf 'err line\\n' >&2; exit 3",
    );
    case.succeeding_stream(&[], Some(&exe));
    let out = case.run("run", &[]);
    assert_eq!(
        out.stdout, b"a\r\n\xff\x00b",
        "not a byte added, removed or re-encoded"
    );
    assert_eq!(
        text(&out.stderr),
        "err line\n",
        "the program's stderr stays on stderr"
    );
    assert_eq!(code(&out), 3);
    for wanted in [0, 1, 2, 101, 255] {
        let exe = exe_script(&case, &format!("exit {wanted}"));
        case.succeeding_stream(&[], Some(&exe));
        assert_eq!(code(&case.run("run", &[])), wanted);
    }
    for (signal, wanted) in [("TERM", 143), ("KILL", 137)] {
        let exe = exe_script(&case, &format!("kill -{signal} $$"));
        case.succeeding_stream(&[], Some(&exe));
        assert_eq!(
            code(&case.run("run", &[])),
            wanted,
            "SIG{signal} exits like a shell reports it"
        );
    }
}

#[test]
fn run_gives_the_program_marigolds_stdin_and_working_directory() {
    let case = Case::new("inherit", GOOD);
    let exe = exe_script(&case, "pwd -P; cat");
    case.succeeding_stream(&[], Some(&exe));
    let out = guarded(case.command("run", &[]), Some(b"piped in\n"));
    let root = case.sb.root.canonicalize().unwrap();
    assert_eq!(text(&out.stdout), format!("{}\npiped in\n", root.display()));

    let mut c = case.shim.command(&case.sb);
    c.arg("run");
    let out = guarded(c, Some(GOOD.as_bytes()));
    assert_eq!(
        text(&out.stdout),
        format!("{}\n", root.display()),
        "with the program on stdin the program sees end of file, it does not hang"
    );
}

#[test]
fn run_does_not_start_the_program_when_it_does_not_compile() {
    let case = Case::new("nostart", SRC);
    let sentinel = case.sb.path("started");
    let exe = exe_script(&case, &format!("touch '{}'", sentinel.display()));
    let m = case.manifest();
    case.shim.stdout_template(&[
        message_line(&m, &case.undefined_var_error()),
        artifact_line(&m, Some(&exe)),
        finished_line(false),
    ]);
    case.shim.exit_with(101);
    let out = case.run("run", &[]);
    assert_eq!(code(&out), 1);
    assert_eq!(text(&out.stdout), "");
    assert!(!sentinel.exists());
    assert!(text(&out.stderr).contains("[d1]"));
    assert!(text(&out.stderr).contains(&format!(
        "= more: marigold build {NAME} --only d1 --detail context"
    )));
}

#[test]
fn a_successful_build_without_an_executable_is_a_tool_error_for_run_only() {
    let case = Case::new("noexe", GOOD);
    case.succeeding_stream(&[], None);
    assert_eq!(code(&case.run("build", &[])), 0);
    let out = case.run("run", &[]);
    assert_eq!(code(&out), 2);
    assert_eq!(text(&out.stdout), "");
}

#[test]
fn a_reader_that_goes_away_early_is_not_a_panic_and_does_not_change_the_verdict() {
    let case = Case::new("epipe", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.command("build", &["--format", "json"]);
    c.stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped());
    let mut child = c.spawn().unwrap();
    drop(child.stdout.take());
    let out = child.wait_with_output().unwrap();
    assert!(
        !text(&out.stderr).contains("panicked"),
        "{}",
        text(&out.stderr)
    );
    assert_eq!(code(&out), 1);
}

#[test]
fn a_pipeline_sees_only_the_programs_output() {
    let case = Case::new("pipeline", GOOD);
    let exe = exe_script(&case, "printf '0\\n1\\n2\\n'");
    let m = case.manifest();
    let warning = diagnostic(
        "warning",
        Some("unused_variables"),
        "unused variable: `x`",
        vec![span_of("src/gen.rs", &case.rust, "x + 1", true, None)],
    );
    case.shim.stdout_template(&[
        message_line(&m, &warning),
        artifact_line(&m, Some(&exe)),
        finished_line(true),
    ]);
    let piped = pipeline(
        &case,
        &format!("\"$MG\" run {NAME} 2>report.txt | tr 0-9 a-j"),
    );
    assert_eq!(text(&piped.stdout), "a\nb\nc\n");
    let report = std::fs::read_to_string(case.sb.path("report.txt")).unwrap();
    assert!(
        report.contains("warning[unused_variables]: unused variable: `x`"),
        "the report went to stderr, not into the pipe: {report}"
    );
}

/// Runs a `sh -c` pipeline in the case's sandbox, with `$MG` naming the marigold binary and the
/// shim as the cargo it starts.
fn pipeline(case: &Case, script: &str) -> std::process::Output {
    let mut c = std::process::Command::new("sh");
    c.current_dir(&case.sb.root)
        .env("MG", env!("CARGO_BIN_EXE_marigold"))
        .env("HOME", &case.sb.home)
        .env("USERPROFILE", &case.sb.home)
        .env("CARGO", &case.shim.script)
        .env("MARIGOLD_WORKSPACE_PATH", env!("CARGO_MANIFEST_DIR"))
        .arg("-c")
        .arg(script);
    guarded(c, None)
}

fn absolute_path_scenario(case: &Case) -> (String, String) {
    let project = case.sb.project("prog");
    let given = project.display().to_string();
    let canonical = project
        .canonicalize()
        .map_or(given.clone(), |p| p.display().to_string());
    std::fs::create_dir_all(&project).unwrap();
    (given, canonical)
}

#[test]
fn absolute_build_paths_in_rustc_output_are_replaced_by_stable_ones() {
    let case = Case::new("abspaths", SRC);
    let (given, canonical) = absolute_path_scenario(&case);
    let cargo_home = case.sb.path("cargo-home");
    let registry = format!(
        "{}/registry/src/index.crates.io-1949cf8c6b5b557f",
        cargo_home.display()
    );
    let mut error = case.undefined_var_error();
    error["spans"][0]["file_name"] = serde_json::json!(format!("{given}/src/gen.rs"));
    error["rendered"] = serde_json::json!(format!(
        "error[E0425]: cannot find value `undefined_var` in this scope\n --> {given}/src/gen.rs:1:27\n  = note: also {canonical}/src/gen.rs and {registry}/tokio-1.0.0/src/lib.rs\n"
    ));
    error["children"] = serde_json::json!([diagnostic(
        "note",
        None,
        &format!("defined in {registry}/tokio-1.0.0/src/lib.rs and {canonical}/src/main.rs"),
        vec![span_of(
            &format!("{registry}/tokio-1.0.0/src/lib.rs"),
            "pub fn run() {}\n",
            "run",
            true,
            Some("defined here"),
        )],
    )]);
    case.failing_stream(&[error]);

    let mut c = case.command("build", &["--format", "json", "--detail", "raw"]);
    c.env("CARGO_HOME", &cargo_home);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let document = text(&out.stdout);
    let root = case.sb.root.display().to_string();
    let canonical_root = case.sb.root.canonicalize().unwrap().display().to_string();
    assert!(
        !document.contains(&root) && !document.contains(&canonical_root),
        "no absolute path of the build reaches the report: {document}"
    );
    let doc: Value = serde_json::from_str(document).unwrap();
    let d = &doc["diagnostics"][0];
    assert_eq!(
        d["location"]["precision"], "exact",
        "an absolute file name is still the generated file"
    );
    assert_eq!(d["generated"]["file"], "src/gen.rs");
    assert!(
        d["rendered"]
            .as_str()
            .unwrap()
            .contains(" --> src/gen.rs:1:27\n"),
        "{d}"
    );
    assert!(
        d["rendered"]
            .as_str()
            .unwrap()
            .contains("registry/tokio-1.0.0/src/lib.rs"),
        "{d}"
    );
    assert!(
        d["notes"][0]["message"]
            .as_str()
            .unwrap()
            .contains("defined in registry/tokio-1.0.0/src/lib.rs and src/main.rs"),
        "{d}"
    );

    let mut c = case.command("build", &["--detail", "raw"]);
    c.env("CARGO_HOME", &cargo_home);
    let human = guarded(c, None);
    for line in text(&human.stderr)
        .lines()
        .filter(|l| !l.starts_with("generated Rust:"))
    {
        assert!(
            !line.contains(&root) && !line.contains(&canonical_root),
            "{line}"
        );
    }
}

#[test]
fn a_path_that_only_looks_like_the_project_is_left_alone() {
    let case = Case::new("abspaths-near", SRC);
    let (given, _) = absolute_path_scenario(&case);
    let mut error = case.undefined_var_error();
    let near = format!("{given}-other/src/lib.rs");
    error["rendered"] = serde_json::json!(format!("error: see {near}\n"));
    case.failing_stream(&[error]);
    let out = case.run("build", &["--format", "json", "--detail", "raw"]);
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert!(
        doc["diagnostics"][0]["rendered"]
            .as_str()
            .unwrap()
            .contains(&near),
        "{doc}"
    );
}

fn rejected(case: &Case, subcommand: &str, args: &[&str]) -> std::process::Output {
    let out = case.run(subcommand, args);
    assert_eq!(
        code(&out),
        2,
        "{subcommand} {args:?}: {}",
        text(&out.stderr)
    );
    assert_eq!(text(&out.stdout), "", "{subcommand} {args:?}");
    assert!(
        case.shim.invocations().is_empty(),
        "{subcommand} {args:?}: cargo was started"
    );
    assert!(
        !case.sb.project("prog").exists(),
        "{subcommand} {args:?}: a project was written"
    );
    out
}

#[test]
fn the_hint_flags_are_accepted_exactly_as_the_report_prints_them() {
    let case = Case::new("flags-ok", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let accepted: &[&[&str]] = &[
        &["--only", "d1"],
        &["--only", "d1,d2,d10"],
        &["--only", "d1", "--only", "d2"],
        &["--only", "d007"],
        &["--detail", "summary"],
        &["--detail", "snippet"],
        &["--detail", "context"],
        &["--detail", "raw"],
        &["--detail", "0"],
        &["--detail", "3"],
        &["--limit", "0"],
        &["--limit", "5"],
        &["--limit", "007"],
        &["--show-noise"],
        &[
            "--only",
            "d1",
            "--detail",
            "context",
            "--limit",
            "2",
            "--show-noise",
        ],
        &[
            "--show-noise",
            "--limit",
            "2",
            "--detail",
            "raw",
            "--only",
            "d1",
        ],
    ];
    for flags in accepted {
        for subcommand in ["build", "run"] {
            let out = case.run(subcommand, flags);
            assert_eq!(
                code(&out),
                1,
                "{subcommand} {flags:?}: {}",
                text(&out.stderr)
            );
            assert!(
                !text(&out.stderr).contains("error: unexpected")
                    && !text(&out.stderr).contains("Usage:"),
                "{subcommand} {flags:?}: {}",
                text(&out.stderr)
            );
        }
    }
    let only = case.run("run", &["--only", "d1", "--detail", "context"]);
    let only_build = case.run("build", &["--only", "d1", "--detail", "context"]);
    assert_eq!(
        text(&only.stderr),
        text(&only_build.stderr),
        "run takes the same flags to the same effect as build"
    );
    assert!(
        text(&only.stderr).contains("generated Rust: "),
        "{}",
        text(&only.stderr)
    );
    let after_the_file = case
        .shim
        .command(&case.sb)
        .arg("build")
        .arg(NAME)
        .args(["--only", "d1", "--detail", "context"])
        .output()
        .unwrap();
    assert_eq!(
        code(&after_the_file),
        1,
        "flags may follow the file, as the hints print them"
    );
    assert!(text(&after_the_file.stderr).contains("[d1]"));
}

#[test]
fn values_outside_the_hint_flag_grammar_are_usage_errors_before_anything_happens() {
    let case = Case::new("flags-bad", GOOD);
    let bad: &[&[&str]] = &[
        &["--only", ""],
        &["--only", "d"],
        &["--only", "D1"],
        &["--only", "x1"],
        &["--only", "d1,"],
        &["--only", ",d1"],
        &["--only", "d1,,d2"],
        &["--only", "d1, d2"],
        &["--only", "d1 d2"],
        &["--only", "d-1"],
        &["--only", "d+1"],
        &["--only", "d1.5"],
        &["--detail", "Summary"],
        &["--detail", "4"],
        &["--detail", "-1"],
        &["--detail", "01"],
        &["--detail", ""],
        &["--detail", "all"],
        &["--limit", "-1"],
        &["--limit", "+3"],
        &["--limit", "3.5"],
        &["--limit", "1e3"],
        &["--limit", ""],
        &["--limit", " 3"],
        &["--limit", "99999999999999999999999999"],
        &["--show-noise=yes"],
        &["--only"],
        &["--detail"],
        &["--limit"],
    ];
    for flags in bad {
        for subcommand in ["build", "run"] {
            let out = rejected(&case, subcommand, flags);
            let names_it = text(&out.stderr).contains(flags[0].split('=').next().unwrap())
                || flags
                    .get(1)
                    .is_some_and(|v| !v.is_empty() && text(&out.stderr).contains(v));
            assert!(
                names_it,
                "{subcommand} {flags:?}: the message names the flag or the value: {}",
                text(&out.stderr)
            );
        }
    }
    let out = rejected(&case, "build", &["--only", "d1, d2"]);
    assert!(
        text(&out.stderr).contains("` d2` is not a diagnostic id"),
        "{}",
        text(&out.stderr)
    );
    let out = rejected(&case, "build", &["--detail", "loud"]);
    assert!(
        text(&out.stderr).contains("summary, snippet, context, raw, or 0 to 3"),
        "{}",
        text(&out.stderr)
    );
}

fn run_hint(case: &Case, command: &str) -> std::process::Output {
    assert!(command.starts_with("marigold build"), "{command}");
    let script = format!("marigold() {{ \"$MG\" \"$@\"; }}; {command}");
    let mut c = std::process::Command::new("sh");
    c.current_dir(&case.sb.root)
        .env("MG", env!("CARGO_BIN_EXE_marigold"))
        .env("HOME", &case.sb.home)
        .env("USERPROFILE", &case.sb.home)
        .env("CARGO", &case.shim.script)
        .env("MARIGOLD_WORKSPACE_PATH", env!("CARGO_MANIFEST_DIR"))
        .env_remove("COLUMNS")
        .arg("-c")
        .arg(script);
    guarded(c, None)
}

fn many_errors_and_a_noise_warning(case: &Case) {
    let mut all = vec![case.undefined_var_error()];
    let base = case.rust.find("range(").unwrap_or(0);
    for n in 0..24 {
        let at = base + n * 3;
        all.push(diagnostic(
            "error",
            Some("E0599"),
            &format!("no method named `m{n}` found"),
            vec![span_at("src/gen.rs", &case.rust, at, at + 2, true, None)],
        ));
    }
    all.push(diagnostic(
        "warning",
        Some("unused_mut"),
        "variable does not need to be mutable",
        vec![span_of(
            "src/gen.rs",
            &case.rust,
            "mut all_streams",
            true,
            None,
        )],
    ));
    case.failing_stream(&all);
}

#[test]
fn every_hint_the_json_report_prints_runs_as_printed_and_does_what_it_says() {
    let case = Case::new("hints-json", SRC);
    many_errors_and_a_noise_warning(&case);
    case.sb.write("my prog's.marigold", SRC);
    let mut c = case.shim.command(&case.sb);
    c.args([
        "build",
        "--format",
        "json",
        "--unoptimized",
        "--limit",
        "1",
        "--detail",
        "snippet",
        "my prog's.marigold",
    ]);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let mut hints: Vec<Value> = doc["disclosure"]["next"].as_array().unwrap().clone();
    for d in doc["diagnostics"].as_array().unwrap() {
        hints.extend(d["disclosure"]["next"].as_array().unwrap().iter().cloned());
    }
    let whys: std::collections::BTreeSet<&str> =
        hints.iter().map(|h| h["why"].as_str().unwrap()).collect();
    assert!(
        ["expand", "show_hidden", "expand_more", "list_omitted"]
            .iter()
            .all(|w| whys.contains(w)),
        "the scenario exercises every kind of hint: {whys:?}"
    );
    for hint in &hints {
        let command = hint["command"].as_str().unwrap();
        assert!(
            command.starts_with(
                "marigold build --format json --unoptimized 'my prog'\\''s.marigold' "
            ),
            "{command}"
        );
        let ran = run_hint(&case, command);
        assert_eq!(code(&ran), 1, "{command}: {}", text(&ran.stderr));
        let again: Value = serde_json::from_slice(&ran.stdout)
            .unwrap_or_else(|e| panic!("{command}: {e}: {}", text(&ran.stdout)));
        let args: Vec<&str> = hint["args"]
            .as_array()
            .unwrap()
            .iter()
            .map(|a| a.as_str().unwrap())
            .collect();
        if let Some(at) = args.iter().position(|a| *a == "--detail") {
            assert_eq!(again["detail"]["name"], args[at + 1], "{command}");
        }
        if let Some(at) = args.iter().position(|a| *a == "--only") {
            let ids: Vec<&str> = again["diagnostics"]
                .as_array()
                .unwrap()
                .iter()
                .map(|d| d["id"].as_str().unwrap())
                .collect();
            assert_eq!(ids, [args[at + 1]], "{command}");
        }
        match hint["why"].as_str().unwrap() {
            "show_hidden" => assert_eq!(again["hidden"], serde_json::json!([]), "{command}"),
            "list_omitted" => assert_eq!(again["counts"]["omitted"], 0, "{command}"),
            "expand_more" => assert!(again["counts"]["shown"].as_u64().unwrap() >= 1, "{command}"),
            _ => {}
        }
    }
}

#[test]
fn every_hint_the_human_report_prints_runs_as_printed() {
    let case = Case::new("hints-human", SRC);
    many_errors_and_a_noise_warning(&case);
    case.sb.write("my prog's.marigold", SRC);
    let mut c = case.shim.command(&case.sb);
    c.args(["build", "--limit", "1", "my prog's.marigold"]);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let mut commands = Vec::new();
    for line in text(&out.stderr).lines() {
        if let Some(at) = line.find("more: ") {
            let rest = &line[at + "more: ".len()..];
            commands.push(rest.split("   (").next().unwrap().to_string());
        }
    }
    assert!(
        commands.len() >= 3,
        "the footer and the entries name commands: {}",
        text(&out.stderr)
    );
    for command in commands {
        assert!(
            command.starts_with("marigold build 'my prog'\\''s.marigold' "),
            "{command}"
        );
        let ran = run_hint(&case, &command);
        assert_eq!(code(&ran), 1, "{command}: {}", text(&ran.stderr));
        assert!(
            text(&ran.stderr).contains("error["),
            "{command}: {}",
            text(&ran.stderr)
        );
        assert_eq!(text(&ran.stdout), "", "{command}");
    }
}

#[test]
fn a_long_file_name_is_kept_whole_in_the_printed_commands() {
    let case = Case::new("longname", SRC);
    let name = format!("{}.marigold", "a_rather_long_program_name_".repeat(4));
    assert!(name.len() > 100);
    case.sb.write(&name, SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.shim.command(&case.sb);
    c.arg("build").arg(&name);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1);
    assert!(
        text(&out.stderr).contains(&format!(
            "= more: marigold build {name} --only d1 --detail context"
        )),
        "a command to copy is never shortened: {}",
        text(&out.stderr)
    );
    let mut c = case.shim.command(&case.sb);
    c.args(["build", "--format", "json"]).arg(&name);
    let doc: Value = serde_json::from_slice(&guarded(c, None).stdout).unwrap();
    assert_eq!(doc["file"], name.as_str(), "the JSON file name is whole");
    assert_eq!(
        doc["diagnostics"][0]["disclosure"]["next"][0]["command"],
        format!("marigold build --format json {name} --only d1 --detail snippet").as_str()
    );
}

#[test]
fn a_failed_compile_in_a_pipeline_leaves_the_pipe_empty_and_says_why_on_stderr() {
    let case = Case::new("pipe-fail", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let piped = pipeline(
        &case,
        &format!("{{ \"$MG\" run {NAME} 2>report.txt; echo \"status=$?\" >status.txt; }} | wc -c"),
    );
    assert_eq!(
        text(&piped.stdout).trim(),
        "0",
        "nothing reaches the next command of the pipe"
    );
    assert_eq!(
        std::fs::read_to_string(case.sb.path("status.txt"))
            .unwrap()
            .trim(),
        "status=1"
    );
    let report = std::fs::read_to_string(case.sb.path("report.txt")).unwrap();
    assert!(report.contains("error[E0425]"), "{report}");
}

#[test]
fn the_json_report_of_a_build_is_one_document_for_the_next_command_of_a_pipe() {
    let case = Case::new("pipe-json", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let piped = pipeline(
        &case,
        &format!("{{ \"$MG\" build --format json {NAME} 2>report.txt; echo \"status=$?\" >status.txt; }} | grep -c '\"version\": 1'"),
    );
    assert_eq!(text(&piped.stdout).trim(), "1");
    assert_eq!(
        std::fs::read_to_string(case.sb.path("status.txt"))
            .unwrap()
            .trim(),
        "status=1"
    );
    assert!(!std::fs::read_to_string(case.sb.path("report.txt"))
        .unwrap()
        .contains("\"version\""));
}

#[test]
fn a_program_piped_in_and_its_output_piped_on_works_without_a_file() {
    let case = Case::new("pipe-stdin", GOOD);
    let exe = exe_script(&case, "printf '0\\n1\\n2\\n'");
    case.succeeding_stream(&[], Some(&exe));
    let piped = pipeline(
        &case,
        &format!("cat {NAME} | \"$MG\" run 2>report.txt | tr 0-9 a-j"),
    );
    assert_eq!(text(&piped.stdout), "a\nb\nc\n");
}

fn noise_warning(case: &Case) -> Value {
    diagnostic(
        "warning",
        Some("unused_mut"),
        "variable does not need to be mutable",
        vec![span_of(
            "src/gen.rs",
            &case.rust,
            "mut all_streams",
            true,
            None,
        )],
    )
}

#[test]
fn a_failed_build_still_reports_the_diagnostics_it_hides_and_names_the_file_only_for_own_ones() {
    let case = Case::new("hidden-on-failure", SRC);
    let m = case.manifest();
    let dependency = serde_json::json!({
        "reason": "compiler-message", "package_id": "other 0.1.0", "manifest_path": "/elsewhere/Cargo.toml",
        "target": {"kind": ["lib"], "name": "other"},
        "message": diagnostic("error", Some("E0432"), "unresolved import `x`", vec![]),
    });
    case.shim.stdout_template(&[
        message_line(&m, &noise_warning(&case)),
        dependency.to_string(),
        finished_line(false),
    ]);
    case.shim.exit_with(101);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2);
    assert!(
        text(&out.stderr).contains("hidden: 1 warning from generated code"),
        "the report says what it left out even when cargo failed: {}",
        text(&out.stderr)
    );

    case.shim
        .stdout_template(&[dependency.to_string(), finished_line(false)]);
    let out = case.run("build", &["--detail", "context"]);
    assert_eq!(code(&out), 2);
    assert!(
        !text(&out.stderr).contains("generated Rust:"),
        "no diagnostic of the program, no generated file to look at: {}",
        text(&out.stderr)
    );

    case.failing_stream(&[case.undefined_var_error()]);
    let out = case.run("build", &["--detail", "context"]);
    assert_eq!(code(&out), 1);
    assert!(
        text(&out.stderr).contains("generated Rust: "),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_successful_build_with_only_notes_still_shows_them() {
    let case = Case::new("notes-only", GOOD);
    let note = diagnostic(
        "note",
        None,
        "a standalone note about the build",
        vec![span_of("src/gen.rs", &case.rust, "all_streams", true, None)],
    );
    case.succeeding_stream(&[note], None);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert!(
        text(&out.stderr).contains("a standalone note about the build"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn exactly_five_unreadable_lines_are_all_quoted_and_a_long_line_is_cut() {
    let case = Case::new("damaged-five", GOOD);
    let mut text_out = format!("{}\n", "x".repeat(500));
    for n in 0..4 {
        text_out.push_str(&format!("garbage {n}\n"));
    }
    text_out.push_str("garbage 4\ngarbage 5\n");
    text_out.push_str(&format!("{}\n", finished_line(true)));
    case.shim.raw_stdout_template(&text_out);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2);
    let err = text(&out.stderr);
    assert_eq!(err.matches("could not read line").count(), 5, "{err}");
    assert!(
        err.contains("garbage 3") && !err.contains("garbage 4"),
        "{err}"
    );
    assert!(
        err.contains("and 2 more lines of cargo's output could not be read"),
        "{err}"
    );
    assert!(err.contains("7 line(s) of cargo's output"), "{err}");
    assert!(err.contains("..."), "{err}");
    assert!(!err.contains(&"x".repeat(250)), "a long line is cut: {err}");

    let mut exactly_five = String::new();
    for n in 0..5 {
        exactly_five.push_str(&format!("garbage {n}\n"));
    }
    exactly_five.push_str(&format!("{}\n", finished_line(true)));
    case.shim.raw_stdout_template(&exactly_five);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2);
    assert!(
        !text(&out.stderr).contains("more lines"),
        "nothing is left out, so nothing is counted: {}",
        text(&out.stderr)
    );
}

#[test]
fn run_starts_the_executable_of_the_program_and_not_another_artifact() {
    let case = Case::new("which-exe", GOOD);
    let m = case.manifest();
    let first = exe_script(&case, "echo first");
    let second = case.sb.path("second-program");
    write_executable(&second, "#!/bin/sh\necho second\n");
    let example = case.sb.path("example-program");
    write_executable(&example, "#!/bin/sh\necho example\n");
    let other = case.sb.path("other-program");
    write_executable(&other, "#!/bin/sh\necho other\n");

    let example_artifact = serde_json::json!({
        "reason": "compiler-artifact", "package_id": "x", "manifest_path": m,
        "target": {"kind": ["example"], "crate_types": ["bin"], "name": "e"},
        "executable": example.to_str().unwrap(), "fresh": false,
    })
    .to_string();
    let other_artifact = serde_json::json!({
        "reason": "compiler-artifact", "package_id": "y", "manifest_path": "/elsewhere/Cargo.toml",
        "target": {"kind": ["bin"], "crate_types": ["bin"], "name": "o"},
        "executable": other.to_str().unwrap(), "fresh": false,
    })
    .to_string();
    case.shim.stdout_template(&[
        artifact_line(&m, Some(&first)),
        artifact_line(&m, Some(&second)),
        example_artifact,
        other_artifact,
        finished_line(true),
    ]);
    let out = case.run("run", &[]);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(
        text(&out.stdout),
        "second\n",
        "the last binary of the program, not a library, an example or another package's binary"
    );
}

#[cfg(target_os = "linux")]
#[test]
fn a_json_document_that_cannot_be_written_is_a_tool_failure() {
    let case = Case::new("full-disk", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let piped = pipeline(
        &case,
        &format!("\"$MG\" build --format json {NAME} >/dev/full 2>err.txt; echo \"status=$?\""),
    );
    assert_eq!(text(&piped.stdout).trim(), "status=2");
    let err = std::fs::read_to_string(case.sb.path("err.txt")).unwrap();
    assert!(err.contains("error: could not write to stdout"), "{err}");
}

#[test]
fn json_documents_and_reports_do_not_carry_colour_or_absolute_paths_in_labels_and_expansions() {
    let case = Case::new("abspaths-labels", SRC);
    let project = case.sb.project("prog");
    std::fs::create_dir_all(&project).unwrap();
    let given = project.display().to_string();
    let mut error = case.undefined_var_error();
    error["spans"][0]["label"] = serde_json::json!(format!("see {given}/src/main.rs"));
    error["spans"][0]["expansion"] = serde_json::json!({
        "span": span_of(&format!("{given}/src/main.rs"), "fn main() {}\n", "main", true, None),
        "macro_decl_name": "include!",
        "def_site_span": null,
    });
    error["message"] = serde_json::json!(format!("cannot find value in {given}/src/gen.rs"));
    case.failing_stream(&[error]);
    let out = case.run(
        "build",
        &["--format", "json", "--detail", "raw", "--color", "always"],
    );
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let document = text(&out.stdout);
    assert!(!document.contains('\u{1b}'), "no colour in a document");
    assert!(!document.contains(&given), "{document}");
    assert!(document.contains("see src/main.rs"), "{document}");
}

#[test]
fn the_generated_position_of_a_diagnostic_is_its_line_in_the_file_on_disk() {
    let case = Case::new("generated-line", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let out = case.run("build", &["--format", "json", "--detail", "context"]);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let generated = &doc["diagnostics"][0]["generated"];
    let (line, column) = line_col(&case.rust, "undefined_var");
    assert_eq!(generated["file"], "src/gen.rs", "{generated}");
    assert_eq!(generated["line"], line, "{generated}");
    assert_eq!(generated["column"], column, "{generated}");
    let on_disk = std::fs::read_to_string(case.sb.project("prog").join("src/gen.rs")).unwrap();
    assert_eq!(on_disk, case.rust);
    assert!(
        on_disk
            .lines()
            .nth(line - 1)
            .unwrap()
            .contains(generated["text"].as_str().unwrap()),
        "{generated}"
    );
}

#[test]
fn the_generated_excerpt_of_a_human_report_is_numbered_like_the_file_on_disk() {
    let case = Case::new("excerpt-lines", SRC);
    let glue = diagnostic(
        "error",
        Some("E0599"),
        "no method named `nope` found",
        vec![span_of(
            "src/gen.rs",
            &case.rust,
            "all_streams",
            true,
            Some("here"),
        )],
    );
    case.failing_stream(&[glue]);
    let out = case.run("build", &["--detail", "context", "--show-noise"]);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let (line, column) = line_col(&case.rust, "all_streams");
    assert!(
        text(&out.stderr).contains(&format!("src/gen.rs:{line}:{column}")),
        "{}",
        text(&out.stderr)
    );
    assert!(
        text(&out.stderr).contains(&format!("\n{line} | ")),
        "the excerpt rows carry the line number of the file on disk: {}",
        text(&out.stderr)
    );
}

#[test]
fn an_empty_cargo_variable_means_cargo_from_the_path() {
    let case = Case::new("k01", GOOD);
    case.succeeding_stream(&[], None);
    let bin = case.sb.path("bin");
    std::fs::create_dir_all(&bin).unwrap();
    std::fs::copy(&case.shim.script, bin.join("cargo")).unwrap();
    let mut c = case.shim.command(&case.sb);
    c.env("CARGO", "");
    let path = format!("{}:{}", bin.display(), std::env::var("PATH").unwrap());
    c.env("PATH", path).arg("build").arg(NAME);
    let out = guarded(c, None);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(case.shim.invocations().len(), 1);
}

#[test]
fn every_shell_metacharacter_in_a_file_name_is_quoted_in_the_hint() {
    let case = Case::new("k02", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    for c in [
        '~', '*', '?', '#', ';', '&', '|', '(', ')', '<', '>', '[', ']', '{', '}', '!', '\\', '"',
        '`', '$', ' ', '\t', '\n', '\'', '^',
    ] {
        let name = format!("a{c}b.marigold");
        case.sb.write(&name, SRC);
        let mut cmd = case.shim.command(&case.sb);
        cmd.arg("build").arg(&name);
        let out = guarded(cmd, None);
        let hint_line = text(&out.stderr)
            .lines()
            .find(|l| l.contains("= more: marigold build"))
            .unwrap_or_else(|| panic!("{c:?}: {}", text(&out.stderr)))
            .to_string();
        assert!(
            hint_line.contains("marigold build '"),
            "{c:?} must be quoted: {hint_line}"
        );
    }
}

#[cfg(target_os = "linux")]
fn tty(case: &Case, extra_env: &str, shell_tail: &str) -> String {
    let script = format!("{extra_env} \"$MG\" build {NAME} {shell_tail}");
    let mut c = std::process::Command::new("script");
    c.current_dir(&case.sb.root)
        .env("MG", env!("CARGO_BIN_EXE_marigold"))
        .env("HOME", &case.sb.home)
        .env("CARGO", &case.shim.script)
        .env("MARIGOLD_WORKSPACE_PATH", env!("CARGO_MANIFEST_DIR"))
        .env_remove("NO_COLOR")
        .env("TERM", "xterm")
        .args(["-qec", &format!("sh -c '{script}'"), "/dev/null"]);
    let out = guarded(c, None);
    text(&out.stdout).to_string()
}

#[cfg(target_os = "linux")]
#[test]
fn auto_colour_follows_stderr_being_a_terminal_and_no_color_and_term() {
    if std::process::Command::new("script")
        .arg("--version")
        .output()
        .is_err()
    {
        return;
    }
    let case = Case::new("k03", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let esc = '\u{1b}';
    let on_tty = tty(&case, "", "");
    assert!(on_tty.contains(esc), "stderr is a terminal: {on_tty:?}");
    assert!(!tty(&case, "NO_COLOR=1", "").contains(esc), "NO_COLOR");
    assert!(
        tty(&case, "NO_COLOR=", "").contains(esc),
        "empty NO_COLOR is unset"
    );
    assert!(!tty(&case, "TERM=dumb", "").contains(esc), "TERM=dumb");
    assert!(
        tty(&case, "", "1>/dev/null").contains(esc),
        "stdout redirected, stderr still a terminal: coloured"
    );
    assert!(
        !tty(&case, "", "2>/dev/null; cat /dev/null").contains(esc),
        "stderr redirected away from the terminal"
    );
    let redirected = tty(&case, "", "2>err.txt");
    assert!(!redirected.contains(esc));
    let file = std::fs::read_to_string(case.sb.path("err.txt")).unwrap();
    assert!(!file.contains(esc), "a file is not a terminal: {file:?}");
}

#[test]
fn a_canonical_project_path_in_rustc_text_is_also_replaced_when_home_is_a_symlink() {
    let case = Case::new("k04", SRC);
    let real = case.sb.path("real-home");
    std::fs::create_dir_all(&real).unwrap();
    let link = case.sb.path("link-home");
    std::os::unix::fs::symlink(&real, &link).unwrap();
    let canonical = real.canonicalize().unwrap().join(".marigold/prog");
    std::fs::create_dir_all(&canonical).unwrap();
    let mut error = case.undefined_var_error();
    error["spans"][0]["file_name"] =
        serde_json::json!(format!("{}/src/gen.rs", canonical.display()));
    error["rendered"] = serde_json::json!(format!(
        "error: x\n --> {}/src/gen.rs:1:1\n",
        canonical.display()
    ));
    case.failing_stream(&[error]);
    let mut c = case.shim.command(&case.sb);
    c.env("HOME", &link)
        .args(["build", "--format", "json", "--detail", "raw", NAME]);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(
        doc["diagnostics"][0]["location"]["precision"], "exact",
        "{doc}"
    );
    assert!(
        !text(&out.stdout).contains(&real.canonicalize().unwrap().display().to_string()),
        "{doc}"
    );
}

#[test]
fn the_default_cargo_home_is_home_dot_cargo() {
    let case = Case::new("k05", SRC);
    let registry = case
        .sb
        .home
        .join(".cargo/registry/src/index.crates.io-1949cf8c6b5b557f");
    let mut error = case.undefined_var_error();
    error["rendered"] = serde_json::json!(format!(
        "error: see {}/tokio-1.0.0/src/lib.rs\n",
        registry.display()
    ));
    case.failing_stream(&[error]);
    let mut c = case.shim.command(&case.sb);
    c.env_remove("CARGO_HOME")
        .args(["build", "--format", "json", "--detail", "raw", NAME]);
    let out = guarded(c, None);
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let rendered = doc["diagnostics"][0]["rendered"].as_str().unwrap();
    assert!(
        rendered.contains("see registry/tokio-1.0.0/src/lib.rs"),
        "{rendered}"
    );
}

#[test]
fn warnings_of_other_packages_are_not_shown_even_when_cargo_fails() {
    let case = Case::new("k06", SRC);
    let dep_warning = serde_json::json!({
        "reason": "compiler-message", "package_id": "other 0.1.0", "manifest_path": "/elsewhere/Cargo.toml",
        "target": {"kind": ["lib"], "name": "other"},
        "message": diagnostic("warning", Some("unused_imports"), "unused import: `dep_only_word`", vec![]),
    });
    let m = message_line("@MANIFEST@", &case.undefined_var_error());
    case.shim
        .stdout_template(&[dep_warning.to_string(), m, finished_line(false)]);
    case.shim.exit_with(101);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 1);
    assert!(
        !text(&out.stderr).contains("dep_only_word"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_201_character_unreadable_line_is_cut_and_a_200_one_is_not() {
    let case = Case::new("k07", GOOD);
    for (len, cut) in [(200usize, false), (201, true)] {
        let line = "y".repeat(len);
        case.shim
            .raw_stdout_template(&format!("{line}\n{}\n", finished_line(true)));
        let out = case.run("build", &[]);
        assert_eq!(code(&out), 2);
        assert_eq!(text(&out.stderr).contains(&line), !cut, "len {len}");
    }
}

#[test]
fn an_unwritable_cache_is_a_tool_failure_with_a_message() {
    let case = Case::new("k08", GOOD);
    case.succeeding_stream(&[], None);
    std::fs::write(case.sb.home.join(".marigold"), "a file, not a directory").unwrap();
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "");
    assert!(
        text(&out.stderr).contains("could not write the generated project"),
        "{}",
        text(&out.stderr)
    );
    assert!(case.shim.invocations().is_empty());
}

#[test]
fn the_raw_level_also_names_the_generated_file() {
    let case = Case::new("k09", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let out = case.run("build", &["--detail", "raw"]);
    assert!(
        text(&out.stderr).trim_end().ends_with(&format!(
            "generated Rust: {}/src/gen.rs",
            case.sb.project("prog").display()
        )),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_cargo_killed_by_a_signal_is_a_tool_failure_that_says_so() {
    let case = Case::new("k10", GOOD);
    let killer = case.sb.path("killer-cargo");
    write_executable(&killer, "#!/bin/sh\nkill -KILL $$\n");
    let mut c = case.shim.command(&case.sb);
    c.env("CARGO", &killer).arg("build").arg(NAME);
    let out = guarded(c, None);
    assert_eq!(code(&out), 2);
    assert!(
        text(&out.stderr).contains("cargo failed (killed by a signal)"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn an_error_in_a_successful_cargo_stream_still_fails_the_build() {
    let case = Case::new("k11", SRC);
    case.succeeding_stream(&[case.undefined_var_error()], None);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
}

#[test]
fn an_executable_that_cannot_be_started_is_a_tool_failure() {
    let case = Case::new("k12", GOOD);
    let missing: PathBuf = case.sb.path("no-such-program");
    case.succeeding_stream(&[], Some(&missing));
    let out = case.run("run", &[]);
    assert_eq!(code(&out), 2, "{}", text(&out.stderr));
    assert!(
        text(&out.stderr).contains("error: could not run "),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn bare_marigold_is_run_with_an_optimized_build() {
    let case = Case::new("k13", GOOD);
    let exe = exe_script(&case, "printf 'hi\\n'");
    case.succeeding_stream(&[], Some(&exe));
    let out = guarded(case.shim.command(&case.sb), Some(GOOD.as_bytes()));
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "hi\n");
    let calls = case.shim.invocations();
    assert_eq!(calls.len(), 1);
    assert!(
        calls[0].iter().any(|l| l == "arg=--release"),
        "{:?}",
        calls[0]
    );
}

#[test]
fn run_honours_the_report_flags() {
    let case = Case::new("k14", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let coloured = case.run("run", &["--color", "always"]);
    assert!(
        text(&coloured.stderr).contains('\u{1b}'),
        "run --color always"
    );
    let summary = case.run("run", &["--detail", "summary"]);
    let build_summary = case.run("build", &["--detail", "summary"]);
    assert_eq!(text(&summary.stderr), text(&build_summary.stderr));
    assert!(
        !text(&summary.stderr).contains("  |"),
        "{}",
        text(&summary.stderr)
    );
    let unknown = case.run("run", &["--only", "d9"]);
    assert!(
        text(&unknown.stderr).contains("no diagnostic with id `d9`"),
        "{}",
        text(&unknown.stderr)
    );
}

#[test]
fn run_finds_the_executable_when_home_is_a_symlink() {
    let case = Case::new("k15", GOOD);
    let real = case.sb.path("real-home");
    std::fs::create_dir_all(&real).unwrap();
    let link = case.sb.path("link-home");
    std::os::unix::fs::symlink(&real, &link).unwrap();
    let exe = exe_script(&case, "printf 'ran\\n'");
    case.succeeding_stream(&[], Some(&exe));
    let mut c = case.shim.command(&case.sb);
    c.env("HOME", &link).arg("run").arg(NAME);
    let out = guarded(c, None);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "ran\n");
}

#[test]
fn a_program_from_stdin_has_hints_that_say_they_need_a_file() {
    let case = Case::new("k16", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.shim.command(&case.sb);
    c.arg("build");
    let out = guarded(c, Some(SRC.as_bytes()));
    assert!(
        text(&out.stderr).contains("= more: marigold build FILE --only d1 --detail context\n"),
        "{}",
        text(&out.stderr)
    );
    assert!(
        text(&out.stderr).trim_end().ends_with(
            "note: the program was read from stdin; to run a `more:` command, save the program to a file and use its name for FILE"
        ),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn c1_control_characters_in_cargo_lines_are_escaped() {
    let case = Case::new("k17", GOOD);
    case.shim
        .raw_stdout_template(&format!("a\u{9b}31mred\u{85}x\n{}\n", finished_line(true)));
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2);
    assert!(
        !text(&out.stderr).contains('\u{9b}') && !text(&out.stderr).contains('\u{85}'),
        "{:?}",
        text(&out.stderr)
    );
}

#[test]
fn cargo_runs_in_the_users_working_directory() {
    let case = Case::new("k18", GOOD);
    case.succeeding_stream(&[], None);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 0);
    let calls = case.shim.invocations();
    let cwd = calls[0]
        .iter()
        .find_map(|l| l.strip_prefix("cwd="))
        .unwrap();
    assert_eq!(
        cwd,
        case.sb.root.canonicalize().unwrap().display().to_string()
    );
}

#[test]
fn the_hint_of_an_unoptimized_run_keeps_unoptimized() {
    let case = Case::new("k19", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let out = case.run("run", &["-u"]);
    assert!(
        text(&out.stderr).contains(
            "= more: marigold build --unoptimized prog.marigold --only d1 --detail context"
        ),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_program_that_fails_to_parse_under_run_prints_human_text() {
    let case = Case::with_rust("k20", "range(0,", String::new());
    let out = case.run("run", &[]);
    assert_eq!(code(&out), 1);
    assert!(
        text(&out.stderr).starts_with("prog.marigold:1:"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn diagnostic_ids_are_d_and_digits_only() {
    let case = Case::new("k21", GOOD);
    for bad in ["d1a", "dx", "d1_", "d0x1", "d१"] {
        let out = case.run("build", &["--only", bad]);
        assert_eq!(code(&out), 2, "{bad}: {}", text(&out.stderr));
        assert!(
            text(&out.stderr).contains("is not a diagnostic id"),
            "{bad}: {}",
            text(&out.stderr)
        );
    }
}

#[test]
fn limit_errors_say_what_is_wrong() {
    let case = Case::new("k22", GOOD);
    for bad in ["1e3", "many", ""] {
        let out = case.run("build", &["--limit", bad]);
        assert_eq!(code(&out), 2);
        assert!(
            text(&out.stderr).contains("is not a non-negative integer"),
            "{bad:?}: {}",
            text(&out.stderr)
        );
    }
}

#[test]
fn single_character_and_underscore_stems_get_sane_project_names() {
    let case = Case::new("k23", GOOD);
    case.succeeding_stream(&[], None);
    case.sb.write("a.marigold", GOOD);
    case.sb.write("_prog.marigold", GOOD);
    for file in ["a.marigold", "_prog.marigold"] {
        let mut c = case.shim.command(&case.sb);
        c.arg("build").arg(file);
        assert_eq!(code(&guarded(c, None)), 0);
    }
    assert!(case
        .sb
        .project("marigold_program")
        .join("src/gen.rs")
        .exists());
    assert!(case.sb.project("prog").join("src/gen.rs").exists());
}

#[test]
fn columns_zero_is_clamped_not_replaced_by_the_default() {
    let case = Case::new("k24", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.shim.command(&case.sb);
    c.env("COLUMNS", "0")
        .args(["build", "--detail", "summary", NAME]);
    let out = guarded(c, None);
    for line in text(&out.stderr)
        .lines()
        .filter(|l| !l.starts_with("more:"))
    {
        assert!(line.chars().count() <= 60, "{line:?}");
    }
}

#[test]
fn an_absolute_generated_file_name_inside_an_expansion_is_normalised_too() {
    let case = Case::new("k26", SRC);
    let real = case.sb.path("real-home");
    std::fs::create_dir_all(&real).unwrap();
    let link = case.sb.path("link-home");
    std::os::unix::fs::symlink(&real, &link).unwrap();
    let canonical = real.canonicalize().unwrap().join(".marigold/prog");
    std::fs::create_dir_all(&canonical).unwrap();
    let mut error = case.undefined_var_error();
    let inner = span_of(
        &format!("{}/src/gen.rs", canonical.display()),
        &case.rust,
        "undefined_var",
        true,
        None,
    );
    let mut outer = span_of(
        "/deps/dep-1.0.0/src/lib.rs",
        "pub fn f() {}\n",
        "f",
        true,
        Some("in this macro"),
    );
    outer["expansion"] =
        serde_json::json!({"span": inner, "macro_decl_name": "dep::mac!", "def_site_span": null});
    error["spans"] = serde_json::json!([outer]);
    case.failing_stream(&[error]);
    let mut c = case.shim.command(&case.sb);
    c.env("HOME", &link)
        .args(["build", "--format", "json", NAME]);
    let out = guarded(c, None);
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let start = SRC.find("undefined_var").unwrap();
    assert_eq!(
        doc["diagnostics"][0]["location"]["range"]["start"], start,
        "{doc}"
    );
}

#[test]
fn a_dependency_error_without_rendered_text_is_still_shown() {
    let case = Case::new("k27", GOOD);
    let mut d = diagnostic("error", Some("E0432"), "unresolved import `zzz`", vec![]);
    d["rendered"] = Value::Null;
    let dependency = serde_json::json!({
        "reason": "compiler-message", "package_id": "other 0.1.0", "manifest_path": "/elsewhere/Cargo.toml",
        "target": {"kind": ["lib"], "name": "other"}, "message": d,
    });
    case.shim
        .stdout_template(&[dependency.to_string(), finished_line(false)]);
    case.shim.exit_with(101);
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2);
    assert!(
        text(&out.stderr).contains("error: unresolved import `zzz`\n"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_file_named_like_a_flag_gets_a_hint_that_runs_as_printed() {
    let case = Case::new("dash", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    case.sb.write("-dash.marigold", SRC);
    let mut c = case.shim.command(&case.sb);
    c.args(["build", "--unoptimized", "--", "-dash.marigold"]);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    assert!(
        text(&out.stderr).contains(
            "= more: marigold build --unoptimized ./-dash.marigold --only d1 --detail context"
        ),
        "{}",
        text(&out.stderr)
    );
    let ran = run_hint(
        &case,
        "marigold build --unoptimized ./-dash.marigold --only d1 --detail context",
    );
    assert_eq!(code(&ran), 1, "{}", text(&ran.stderr));
    assert!(
        text(&ran.stderr).contains("error[E0425]"),
        "{}",
        text(&ran.stderr)
    );
}

#[test]
fn the_json_hints_of_a_program_on_stdin_name_a_placeholder_file() {
    let case = Case::new("stdin-json", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.shim.command(&case.sb);
    c.args(["build", "--format", "json"]);
    let out = guarded(c, Some(SRC.as_bytes()));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(
        doc["diagnostics"][0]["disclosure"]["next"][0]["command"],
        "marigold build --format json FILE --only d1 --detail snippet"
    );
}

#[test]
fn text_after_a_registry_index_directory_without_a_following_slash_is_kept() {
    let case = Case::new("registry-tail", SRC);
    let cargo_home = case.sb.path("cargo-home");
    let mut error = case.undefined_var_error();
    error["rendered"] = serde_json::json!(format!(
        "error: cannot read {}/registry/src/index.crates.io-1949cf8c6b5b557f (permission denied) more words\n",
        cargo_home.display()
    ));
    case.failing_stream(&[error]);
    let mut c = case.shim.command(&case.sb);
    c.env("CARGO_HOME", &cargo_home)
        .args(["build", "--format", "json", "--detail", "raw", NAME]);
    let out = guarded(c, None);
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let rendered = doc["diagnostics"][0]["rendered"].as_str().unwrap();
    assert!(
        rendered.contains("error: cannot read registry/ (permission denied) more words"),
        "{rendered}"
    );
}

#[test]
fn install_and_uninstall_use_the_cargo_program_too_and_name_a_missing_one() {
    let case = Case::new("install-cargo", GOOD);
    case.succeeding_stream(&[], None);
    for subcommand in ["install", "uninstall"] {
        let out = case.run(subcommand, &[]);
        assert_eq!(code(&out), 0, "{subcommand}: {}", text(&out.stderr));
    }
    let calls = case.shim.invocations();
    assert_eq!(calls.len(), 2, "both went through $CARGO: {calls:?}");
    assert_eq!(calls[0][0], "arg=install");
    assert_eq!(calls[1][0], "arg=uninstall");
    assert_eq!(calls[1][1], "arg=prog");
    let missing = case.sb.path("nope/cargo");
    for subcommand in ["install", "uninstall"] {
        let mut c = case.command(subcommand, &[]);
        c.env("CARGO", &missing);
        let out = guarded(c, None);
        assert_eq!(code(&out), 2, "{subcommand}: {}", text(&out.stderr));
        assert!(
            text(&out.stderr).contains(&format!(
                "error: could not run `{}` (from $CARGO): ",
                missing.display()
            )),
            "{subcommand}: {}",
            text(&out.stderr)
        );
    }
}

#[test]
fn a_missing_cargo_is_named_with_the_variable_it_came_from() {
    let case = Case::new("nocargo-name", GOOD);
    let missing = case.sb.path("nope/cargo");
    let mut c = case.command("build", &[]);
    c.env("CARGO", &missing);
    let out = guarded(c, None);
    assert!(
        text(&out.stderr).contains(&format!(
            "error: could not run `{}` (from $CARGO): ",
            missing.display()
        )),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_relative_home_still_maps_and_finds_the_project() {
    let case = Case::new("relative-home", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = case.command("build", &["--format", "json"]);
    c.env("HOME", "relhome").env("USERPROFILE", "relhome");
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(
        doc["diagnostics"][0]["location"]["precision"], "exact",
        "{doc}"
    );
    assert!(case
        .sb
        .root
        .join("relhome/.marigold/prog/src/gen.rs")
        .exists());
}

const COULD_NOT_COMPILE: &str =
    "error: could not compile `prog` (bin \"prog\") due to 1 previous error\n";

#[test]
fn cargos_progress_lines_stay_but_its_could_not_compile_line_is_dropped_when_the_report_explains_it(
) {
    let case = Case::new("trailer", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    case.shim
        .stderr_text(&format!("   Compiling prog v0.0.1\n{COULD_NOT_COMPILE}"));
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 1);
    let err = text(&out.stderr);
    assert!(
        err.starts_with("   Compiling prog v0.0.1\nerror[E0425]"),
        "{err}"
    );
    assert!(!err.contains("could not compile"), "{err}");
}

#[test]
fn cargos_could_not_compile_line_is_kept_when_no_diagnostic_is_about_the_program() {
    let case = Case::new("trailer-kept", GOOD);
    case.shim.stdout_template(&[finished_line(false)]);
    case.shim.exit_with(101);
    case.shim
        .stderr_text(&format!("   Compiling prog v0.0.1\n{COULD_NOT_COMPILE}"));
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 2);
    let err = text(&out.stderr);
    assert!(err.contains(COULD_NOT_COMPILE), "{err}");
    assert!(
        err.find("could not compile").unwrap() < err.find("without a diagnostic").unwrap(),
        "{err}"
    );
}

#[test]
fn cargo_is_told_whether_to_colour_its_own_output_by_the_color_flag() {
    let case = Case::new("cargo-color", GOOD);
    let recorder = case.sb.path("record-cargo");
    let record = case.sb.path("term-color.txt");
    write_executable(
        &recorder,
        &format!(
            "#!/bin/sh\necho \"${{CARGO_TERM_COLOR:-unset}}\" >> {}\nexit 0\n",
            record.display()
        ),
    );
    for (flags, term_color, want) in [
        (vec!["--color", "always"], None, "always"),
        (vec!["--color", "never"], None, "never"),
        (vec![], None, "never"),
        (vec![], Some("always"), "always"),
        (vec!["--color", "never"], Some("always"), "never"),
    ] {
        let mut c = case.command("build", &flags);
        c.env("CARGO", &recorder).env_remove("CARGO_TERM_COLOR");
        if let Some(value) = term_color {
            c.env("CARGO_TERM_COLOR", value);
        }
        let _ = guarded(c, None);
        let recorded = std::fs::read_to_string(&record).unwrap();
        assert_eq!(
            recorded.lines().last(),
            Some(want),
            "{flags:?} {term_color:?}"
        );
    }
}

#[test]
fn the_footer_says_how_many_diagnostics_only_left_out() {
    let case = Case::new("only-footer", SRC);
    let second = diagnostic(
        "error",
        Some("E0599"),
        "no method named `nope` found",
        vec![span_of("src/gen.rs", &case.rust, "all_streams", true, None)],
    );
    case.failing_stream(&[case.undefined_var_error(), second]);
    let out = case.run("build", &["--only", "d1"]);
    assert_eq!(code(&out), 1);
    let err = text(&out.stderr);
    assert!(
        err.contains("\n1 error shown; not selected by --only: 1 diagnostic\n"),
        "{err}"
    );
    let all = case.run("build", &[]);
    assert!(
        text(&all.stderr).contains("\n2 errors shown\n"),
        "{}",
        text(&all.stderr)
    );
}

#[test]
fn a_shared_target_directory_does_not_leak_into_the_raw_text() {
    let case = Case::new("target-dir", SRC);
    let target = case.sb.path("shared-target");
    let mut error = case.undefined_var_error();
    error["rendered"] = serde_json::json!(format!(
        "error: the full type name has been written to '{}/debug/deps/prog.long-type-1.txt'\n",
        target.display()
    ));
    case.failing_stream(&[error]);
    let mut c = case.shim.command(&case.sb);
    c.env("CARGO_TARGET_DIR", &target)
        .args(["build", "--format", "json", "--detail", "raw", NAME]);
    let out = guarded(c, None);
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert!(
        doc["diagnostics"][0]["rendered"]
            .as_str()
            .unwrap()
            .contains("written to 'target/debug/deps/prog.long-type-1.txt'"),
        "{doc}"
    );
}

#[test]
fn every_line_of_cargos_stderr_reaches_ours_including_blank_ones() {
    let case = Case::new("stderr-blank", GOOD);
    case.succeeding_stream(&[], None);
    case.shim
        .stderr_text("first\n\n\nsecond\nlast line without a newline");
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 0);
    assert_eq!(
        text(&out.stderr),
        "first\n\n\nsecond\nlast line without a newline"
    );
}

#[test]
fn a_line_that_is_not_utf8_in_cargos_output_does_not_hide_the_diagnostics() {
    let case = Case::new("qa-utf8", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let template = case.sb.root.join("shim/stdout.template");
    let mut bytes = std::fs::read(&template).unwrap();
    bytes.extend_from_slice(b"\xff\xfe not json\n");
    std::fs::write(&template, bytes).unwrap();
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    assert!(
        text(&out.stderr).contains("error[E0425]"),
        "{}",
        text(&out.stderr)
    );
    assert!(
        text(&out.stderr).contains("not json"),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn a_line_that_is_not_utf8_in_cargos_stderr_is_forwarded() {
    let case = Case::new("qa-utf8-err", GOOD);
    case.succeeding_stream(&[], None);
    std::fs::write(
        case.sb.root.join("shim/stderr.txt"),
        b"before\n\xffbad\nafter\n",
    )
    .unwrap();
    let out = case.run("build", &[]);
    assert_eq!(code(&out), 0);
    let err = text(&out.stderr);
    assert!(
        err.contains("before\n") && err.contains("bad\n") && err.contains("after\n"),
        "{err:?}"
    );
}

#[test]
fn only_footer_counts_repeats_not_entries() {
    let case = Case::new("qa-only-repeats", SRC);
    let second = diagnostic(
        "error",
        Some("E0599"),
        "no method named `nope` found",
        vec![span_of("src/gen.rs", &case.rust, "all_streams", true, None)],
    );
    case.failing_stream(&[
        case.undefined_var_error(),
        second.clone(),
        second.clone(),
        second,
    ]);
    let out = case.run("build", &["--only", "d1"]);
    assert_eq!(code(&out), 1);
    let err = text(&out.stderr);
    assert!(
        err.contains("not selected by --only: 3 diagnostics"),
        "{err}"
    );
}

#[cfg(unix)]
#[test]
fn a_symlinked_target_directory_is_shortened_in_its_canonical_spelling_too() {
    let case = Case::new("qa-target-link", SRC);
    let real = case.sb.path("real-target");
    std::fs::create_dir_all(&real).unwrap();
    let link = case.sb.path("link-target");
    std::os::unix::fs::symlink(&real, &link).unwrap();
    let canonical = real.canonicalize().unwrap();
    let mut error = case.undefined_var_error();
    error["rendered"] = serde_json::json!(format!(
        "error: written to '{}/debug/deps/prog.long-type-1.txt'\n",
        canonical.display()
    ));
    case.failing_stream(&[error]);
    let mut c = case.shim.command(&case.sb);
    c.env("CARGO_TARGET_DIR", &link)
        .args(["build", "--format", "json", "--detail", "raw", NAME]);
    let out = guarded(c, None);
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert!(
        doc["diagnostics"][0]["rendered"]
            .as_str()
            .unwrap()
            .contains("written to 'target/debug/deps/prog.long-type-1.txt'"),
        "{doc}"
    );
}

#[test]
fn a_target_directory_above_the_project_does_not_turn_src_gen_rs_into_target_prog() {
    let case = Case::new("qa-target-above", SRC);
    let project = case.sb.project("prog");
    let mut error = case.undefined_var_error();
    error["rendered"] = serde_json::json!(format!("error: see {}/src/gen.rs\n", project.display()));
    case.failing_stream(&[error]);
    let mut c = case.shim.command(&case.sb);
    c.env("CARGO_TARGET_DIR", &case.sb.home)
        .args(["build", "--format", "json", "--detail", "raw", NAME]);
    let out = guarded(c, None);
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let rendered = doc["diagnostics"][0]["rendered"]
        .as_str()
        .unwrap()
        .to_string();
    assert!(rendered.contains("see src/gen.rs"), "{rendered}");
}

#[test]
fn the_reserved_names_are_all_avoided() {
    for reserved in [
        "con",
        "aux",
        "prn",
        "nul",
        "core",
        "std",
        "alloc",
        "proc_macro",
        "loop",
        "gen",
        "test",
        "build",
        "deps",
        "examples",
        "incremental",
    ] {
        let file = format!("{reserved}.marigold");
        let sb = Sandbox::new("qa-reserved-run");
        let shim = Shim::new(&sb);
        sb.write(&file, GOOD);
        shim.stdout_template(&[finished_line(true)]);
        let mut c = shim.command(&sb);
        c.arg("build").arg(&file);
        let _ = guarded(c, None);
        assert!(
            sb.project(&format!("{reserved}_program"))
                .join("Cargo.toml")
                .exists(),
            "{reserved}"
        );
    }
}

#[cfg(target_os = "linux")]
#[test]
fn bare_marigold_colours_on_a_terminal() {
    if std::process::Command::new("script")
        .arg("--version")
        .output()
        .is_err()
    {
        return;
    }
    let case = Case::new("qa-bare-tty", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let mut c = std::process::Command::new("script");
    c.current_dir(&case.sb.root)
        .env("MG", env!("CARGO_BIN_EXE_marigold"))
        .env("HOME", &case.sb.home)
        .env("CARGO", &case.shim.script)
        .env("MARIGOLD_WORKSPACE_PATH", env!("CARGO_MANIFEST_DIR"))
        .env_remove("NO_COLOR")
        .env("TERM", "xterm")
        .args(["-qec", &format!("sh -c '\"$MG\" < {NAME}'"), "/dev/null"]);
    let out = guarded(c, None);
    assert!(
        text(&out.stdout).contains('\u{1b}'),
        "{:?}",
        text(&out.stdout)
    );
}

#[test]
fn a_dash_file_name_with_blanks_and_a_quote_gets_a_quoted_hint_that_runs() {
    let case = Case::new("qa-dash-quote", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let name = "-a b'c.marigold";
    case.sb.write(name, SRC);
    let mut c = case.shim.command(&case.sb);
    c.args(["build", "--unoptimized", "--", name]);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let wanted = "marigold build --unoptimized './-a b'\\''c.marigold' --only d1 --detail context";
    assert!(text(&out.stderr).contains(wanted), "{}", text(&out.stderr));
    let ran = run_hint(&case, wanted);
    assert_eq!(code(&ran), 1, "{}", text(&ran.stderr));
    assert!(
        text(&ran.stderr).contains("error[E0425]"),
        "{}",
        text(&ran.stderr)
    );
}

#[test]
fn an_empty_cargo_variable_is_not_named_as_the_origin() {
    let case = Case::new("qa-empty-cargo", GOOD);
    for subcommand in ["build", "install"] {
        let mut c = case.command(subcommand, &[]);
        c.env("CARGO", "").env("PATH", case.sb.path("nowhere"));
        let out = guarded(c, None);
        assert_eq!(code(&out), 2, "{}", text(&out.stderr));
        let err = text(&out.stderr);
        assert!(
            err.contains("error: could not run `cargo`: "),
            "{subcommand}: {err}"
        );
        assert!(!err.contains("$CARGO"), "{subcommand}: {err}");
    }
}

#[test]
fn a_dash_file_in_a_directory_gets_the_dot_slash_too() {
    let case = Case::new("qa-dash-dir", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    std::fs::create_dir_all(case.sb.path("-d")).unwrap();
    case.sb.write("-d/x.marigold", SRC);
    let mut c = case.shim.command(&case.sb);
    c.args(["build", "--unoptimized", "--", "-d/x.marigold"]);
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let wanted = "marigold build --unoptimized ./-d/x.marigold --only d1 --detail context";
    assert!(text(&out.stderr).contains(wanted), "{}", text(&out.stderr));
    let ran = run_hint(&case, wanted);
    assert_eq!(code(&ran), 1, "{}", text(&ran.stderr));
}

#[test]
fn the_stdin_note_is_only_printed_when_the_report_has_a_hint() {
    let case = Case::new("qa-stdin-note", SRC);
    case.failing_stream(&[case.undefined_var_error()]);
    let with_hint = guarded(case.shim.command(&case.sb), Some(SRC.as_bytes()));
    assert!(
        text(&with_hint.stderr).contains("more: "),
        "{}",
        text(&with_hint.stderr)
    );
    assert!(text(&with_hint.stderr).contains("read from stdin"));
    let mut c = case.shim.command(&case.sb);
    c.args(["build", "--detail", "raw", "--only", "d1"]);
    let raw = guarded(c, Some(SRC.as_bytes()));
    assert_eq!(code(&raw), 1);
    assert!(
        !text(&raw.stderr).contains("more: "),
        "{}",
        text(&raw.stderr)
    );
    assert!(
        !text(&raw.stderr).contains("read from stdin"),
        "{}",
        text(&raw.stderr)
    );
}

#[test]
fn uninstall_of_a_cargo_killed_by_a_signal_is_not_success() {
    let case = Case::new("qa-uninstall-kill", GOOD);
    write_executable(&case.shim.script, "#!/bin/sh\nkill -9 $$\n");
    let out = case.run("uninstall", &[]);
    assert_eq!(code(&out), 137, "{}", text(&out.stderr));
}

#[test]
fn install_of_a_cargo_killed_by_a_signal_exits_with_128_plus_the_signal() {
    let case = Case::new("install-kill", GOOD);
    write_executable(&case.shim.script, "#!/bin/sh\nkill -9 $$\n");
    let out = case.run("install", &[]);
    assert_eq!(code(&out), 137, "{}", text(&out.stderr));
}
