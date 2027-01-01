//! `marigold build` / `marigold run` against the real cargo and rustc (issue #400, task T6).
//!
//! Every test shares one target directory (`CARGO_TARGET_TMPDIR/cli-target`, also used by
//! `run_cli.rs`), so the dependencies are compiled once per `cargo test` run. The first call
//! (`real::warm_up`) may use the network and has no hang guard; everything after it runs with
//! `CARGO_NET_OFFLINE=true` under the plain 60 s hang guard. Set `MARIGOLD_TEST_NO_CARGO=1` to
//! skip these tests where there is no toolchain (CI must not: `skipping_is_not_possible_in_ci`).
//! Always `--unoptimized`: the optimized profile only changes how long the compile takes.
#![cfg(all(feature = "cli", not(target_family = "wasm")))]

mod build_support;

use build_support::*;
use serde_json::Value;
use std::path::Path;

fn build(sb: &Sandbox, args: &[&str], file: &str) -> std::process::Output {
    let mut c = real::marigold_real(sb);
    c.arg("build").arg("--unoptimized").args(args).arg(file);
    guarded(c, None)
}

fn copy_golden(sb: &Sandbox, name: &str) -> String {
    let from = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/golden/emit")
        .join(format!("{name}.marigold"));
    let to = format!("{name}.marigold");
    sb.write(&to, std::fs::read(from).unwrap());
    to
}

#[test]
fn skipping_is_not_possible_in_ci() {
    if std::env::var_os("CI").is_some() {
        assert!(
            std::env::var_os("MARIGOLD_TEST_NO_CARGO").is_none(),
            "the real-cargo tests must run in CI"
        );
    }
}

#[test]
fn an_error_in_a_function_body_points_at_the_marigold_line_and_column() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-body");
    let src = "fn f(x: i32) -> i32 { x + undefined_var }\nrange(0, 3).map(f).return\n";
    sb.write("body_error.marigold", src);
    let file = "body_error.marigold";
    let out = build(&sb, &[], file);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "");
    let err = text(&out.stderr);
    let (line, col) = line_col(src, "undefined_var");
    assert!(
        err.contains("error[E0425]: cannot find value `undefined_var` in this scope\n"),
        "{err}"
    );
    assert!(
        err.contains(&format!("--> body_error.marigold:{line}:{col} [d1]\n")),
        "{err}"
    );
    assert!(
        err.contains("1 | fn f(x: i32) -> i32 { x + undefined_var }\n"),
        "{err}"
    );
    let caret_row = err
        .lines()
        .find(|l| l.contains("^^^^^^^^^^^^^"))
        .expect("an exact underline");
    assert_eq!(
        caret_row.find('^').unwrap() - caret_row.find('|').unwrap(),
        col + 1,
        "the carets sit under the identifier: {err}"
    );
    assert!(
        !err.contains("src/main.rs") && !err.contains("src/gen.rs\n"),
        "no generated-code position at the default level: {err}"
    );
    assert!(!err.contains("MarigoldFinish"), "{err}");
}

#[test]
fn an_unterminated_string_or_comment_in_a_function_body_points_at_its_opening_delimiter() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-unterminated");
    let cases = [
        (
            "unterminated_string",
            "fn f(x: i32) -> String { \"abc.to_string() }\nrange(0, 3).map(f).return\n",
            "\"abc",
            "error[E0765]: unterminated double quote string\n",
            "^ ",
        ),
        (
            "unterminated_comment",
            "fn f(x: i32) -> i32 {\n    /* x }\nrange(0, 3).map(f).return\n",
            "/* x",
            "error[E0758]: unterminated block comment\n",
            "^^ ",
        ),
    ];
    for (name, src, at, message, carets) in cases {
        let file = format!("{name}.marigold");
        sb.write(&file, src);
        let out = build(&sb, &[], &file);
        assert_eq!(code(&out), 1, "{name}: {}", text(&out.stderr));
        let err = text(&out.stderr);
        let (line, col) = line_col(src, at);
        assert!(err.contains(message), "{name}: {err}");
        assert!(
            err.contains(&format!("--> {file}:{line}:{col} [d1]\n")),
            "{name}: {err}"
        );
        assert!(
            !err.contains("stale") && !err.contains("no source location"),
            "{name}: {err}"
        );
        assert!(err.contains(carets.trim_end()), "{name}: {err}");
    }
}

#[test]
fn the_json_report_of_a_real_build_is_one_document_with_exact_ranges() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-json");
    let src = "fn f(x: i32) -> i32 { x + undefined_var }\nrange(0, 3).map(f).return\n";
    sb.write("json_error.marigold", src);
    let file = "json_error.marigold";
    let out = build(&sb, &["--format", "json"], file);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).expect("stdout is one JSON document");
    assert_eq!(doc["version"], 1);
    let d = &doc["diagnostics"][0];
    assert_eq!(d["code"], "E0425");
    assert_eq!(d["location"]["precision"], "exact");
    let start = src.find("undefined_var").unwrap();
    assert_eq!(d["location"]["range"]["start"], start);
    assert_eq!(d["location"]["range"]["end"], start + 13);
    assert_eq!(
        doc["counts"]["hidden_noise"], 0,
        "the glue's own lints are allowed, so no program has glue warnings: {doc}"
    );
    assert!(
        !text(&out.stderr).contains("\"version\""),
        "stderr never carries the document"
    );

    let next = d["disclosure"]["next"][1]["command"]
        .as_str()
        .unwrap()
        .to_string();
    assert!(
        next.starts_with("marigold build --format json --unoptimized "),
        "{next}"
    );
    assert!(next.ends_with("--only d1 --detail context"), "{next}");
    let words: Vec<&str> = next.split(' ').collect();
    let mut again = real::marigold_real(&sb);
    again.args(&words[1..]);
    let out2 = guarded(again, None);
    let doc2: Value = serde_json::from_slice(&out2.stdout).unwrap();
    assert_eq!(
        doc2["diagnostics"][0]["id"], "d1",
        "a hint is a command that runs and gives the same diagnostic"
    );
    assert!(
        doc2["diagnostics"][0]["provenance"].is_object(),
        "context level is deeper than summary"
    );
}

#[test]
fn a_clean_program_builds_without_a_word_from_marigold_and_run_prints_only_its_output() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-clean");
    sb.write(
        "clean_run.marigold",
        "fn f(x: i32) -> i32 { x * 2 }\nrange(0, 4).map(f).return\n",
    );
    let file = "clean_run.marigold";
    let out = build(&sb, &[], file);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "");
    let err = text(&out.stderr);
    for line in err.lines() {
        let line = line.trim_start();
        assert!(
            [
                "Compiling",
                "Finished",
                "Locking",
                "Fresh",
                "Blocking",
                "Downloaded",
                "Downloading"
            ]
            .iter()
            .any(|p| line.starts_with(p)),
            "only cargo's own progress lines, nothing about the generated glue warnings: {err}"
        );
    }
    let mut c = real::marigold_real(&sb);
    c.arg("run").arg("--unoptimized").arg(file);
    let out = guarded(c, None);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "0\n2\n4\n6\n");
}

#[test]
fn every_stage_kind_runs_whichever_variant_of_the_generated_code_the_cli_was_built_with() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-stages");
    let functions = "fn even(x: i32) -> bool { x % 2 == 0 }\nfn half(x: i32) -> Option<i32> { if x % 2 == 0 { Some(x / 2) } else { None } }\nfn dbl(x: i32) -> i32 { x * 2 }\nfn add(a: i32, b: i32) -> i32 { a + b }\nfn cmp(a: &i32, b: &i32) -> std::cmp::Ordering { a.cmp(b) }\n";
    let programs = [
        (
            "filter",
            "range(0, 10).filter(even).return",
            "0\n2\n4\n6\n8\n",
        ),
        (
            "filter_after_map",
            "range(0, 5).map(dbl).filter(even).return",
            "0\n2\n4\n6\n8\n",
        ),
        (
            "filter_map",
            "range(0, 6).filter_map(half).return",
            "0\n1\n2\n",
        ),
        ("fold", "range(0, 5).fold(0, add).return", "10\n"),
        (
            "keep_first_n",
            "range(0, 5).keep_first_n(2, cmp).return",
            "3\n4\n",
        ),
        (
            "variable_filter_map",
            "odds = range(0, 6).filter_map(half)\nodds.map(dbl).return",
            "0\n2\n4\n",
        ),
        (
            "variable",
            "evens = range(0, 10).filter(even)\nevens.map(dbl).return",
            "0\n4\n8\n12\n16\n",
        ),
    ];
    for (name, program, expected) in programs {
        let file = format!("stage_{name}.marigold");
        sb.write(&file, format!("{functions}{program}\n"));
        let mut c = real::marigold_real(&sb);
        c.arg("run").arg("--unoptimized").arg(&file);
        let out = guarded(c, None);
        assert_eq!(code(&out), 0, "{name}: {}", text(&out.stderr));
        let mut printed: Vec<&str> = text(&out.stdout).lines().collect();
        let mut wanted: Vec<&str> = expected.lines().collect();
        printed.sort_unstable();
        wanted.sort_unstable();
        assert_eq!(printed, wanted, "{name}");
    }
}

#[test]
fn a_warning_in_the_users_code_is_shown_and_the_build_still_succeeds() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-warn");
    let src = "fn f(x: i32) -> i32 { let y = 1; x }\nrange(0, 3).map(f).return\n";
    sb.write("user_warning.marigold", src);
    let file = "user_warning.marigold";
    let out = build(&sb, &[], file);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    let (line, col) = line_col(src, "y = 1");
    assert!(
        text(&out.stderr).contains("warning[unused_variables]: unused variable: `y`\n"),
        "{}",
        text(&out.stderr)
    );
    assert!(
        text(&out.stderr).contains(&format!("--> user_warning.marigold:{line}:{col} [d1]")),
        "{}",
        text(&out.stderr)
    );
}

#[test]
fn crlf_and_astral_characters_before_the_error_do_not_shift_the_position() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-crlf");
    let src = "fn f(x: i32) -> i32 {\r\n    let note = \"\u{e9}\u{1f600}\"; x + undefined_var\r\n}\r\nrange(0, 3).map(f).return\r\n\r\n";
    sb.write("crlf_unicode.marigold", src);
    let file = "crlf_unicode.marigold";
    let out = build(&sb, &["--format", "json"], file);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let r = &doc["diagnostics"][0]["location"]["range"];
    assert_eq!(
        (r["start_line"].as_u64(), r["start_column"].as_u64()),
        (Some(2), Some(26))
    );
    assert_eq!(r["start"], src.find("undefined_var").unwrap());
    let human = build(&sb, &[], "crlf_unicode.marigold");
    assert!(!text(&human.stderr).contains('\r'));
}

#[test]
fn every_golden_program_builds_or_fails_for_the_reason_the_program_has() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-golden");
    let compiles = [
        "g01_unnamed_returning",
        "g02_unnamed_nonreturning",
        "g03_var_named_returning",
        "g06_struct_plain",
        "g07_struct_bounded",
        "g08_enum_and_range",
        "g09_fn",
        "g11_struct_enum_struct_interleave",
        "g12_read_file",
        "g15_two_of_each",
        "g16_unicode",
        "g17_crlf",
        "g19_empty",
        "g20_whitespace_only",
        "g22_bounded_enum_ref",
        "g23_only_declarations",
        "g24_stream_var_only",
        "g26_bounded_types_example",
    ];
    let undefined_function = [
        "g04_var_named_nonreturning",
        "g05_var_from_prior",
        "g13_select_all",
        "g14_multiline",
        "g18_trailing_ws_between_vars",
        "g21_all_stream_fns",
        "g25_corpus_multi_consumer",
    ];
    for name in compiles {
        let file = copy_golden(&sb, name);
        let out = build(&sb, &[], &file);
        assert_eq!(code(&out), 0, "{name}: {}", text(&out.stderr));
        assert_eq!(text(&out.stdout), "", "{name}");
        assert!(
            !text(&out.stderr).contains("[d1]"),
            "{name}: {}",
            text(&out.stderr)
        );
    }
    for name in undefined_function {
        let file = copy_golden(&sb, name);
        let out = build(&sb, &[], &file);
        assert_eq!(code(&out), 1, "{name}: {}", text(&out.stderr));
        assert_eq!(text(&out.stdout), "", "{name}");
        let err = text(&out.stderr);
        assert!(err.contains("error[E0425]"), "{name}: {err}");
        assert!(
            err.contains(&format!("--> {name}.marigold:")),
            "{name}: {err}"
        );
        assert!(!err.contains("src/main.rs"), "{name}: {err}");
        let json = build(&sb, &["--format", "json"], &file);
        let doc: Value = serde_json::from_slice(&json.stdout).unwrap();
        let source = std::fs::read_to_string(sb.path(&file)).unwrap();
        let mut named = 0;
        for d in doc["diagnostics"].as_array().unwrap() {
            let message = d["rustc_message"].as_str().unwrap();
            let Some(undefined) = message.split('`').nth(1).filter(|_| d["code"] == "E0425") else {
                continue;
            };
            let range = &d["location"]["range"];
            let (start, end) = (
                range["start"].as_u64().unwrap() as usize,
                range["end"].as_u64().unwrap() as usize,
            );
            assert!(
                source[start..end].contains(undefined),
                "{name}: `{undefined}` is not in {:?} ({start}..{end})",
                &source[start..end]
            );
            named += 1;
        }
        assert!(named >= 1, "{name}: {doc}");
    }
    let file = copy_golden(&sb, "g10_out_of_order");
    let out = build(&sb, &[], &file);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    assert!(
        text(&out.stderr).contains("error[E"),
        "{}",
        text(&out.stderr)
    );
    assert!(
        !text(&out.stderr).contains("g10_out_of_order.marigold:1:1"),
        "an error in generated glue is not given an invented position: {}",
        text(&out.stderr)
    );
    assert!(!text(&out.stderr).contains("panicked"));
    assert_eq!(compiles.len() + undefined_function.len() + 1, 26);
}

#[test]
fn file_names_that_are_not_valid_package_names_still_build() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-names");
    for name in [
        "123abc.marigold",
        "fn.marigold",
        "test.marigold",
        "my prog's.marigold",
        "h\u{e9}llo.marigold",
        "UPPER.marigold",
        "a.b.marigold",
        "dash-.marigold",
        "x_.marigold",
        "with space.mg",
        "build.marigold",
        "deps.marigold",
        "examples.marigold",
        "incremental.marigold",
    ] {
        sb.write(name, "range(0, 1).return\n");
        let out = build(&sb, &[], name);
        assert_eq!(code(&out), 0, "{name}: {}", text(&out.stderr));
    }
}

#[test]
fn an_ancestor_workspace_does_not_break_file_names_or_the_build() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-ancestor");
    std::fs::write(sb.home.join("Cargo.toml"), "[workspace]\nmembers = []\n").unwrap();
    let src = "fn f(x: i32) -> i32 { x + undefined_var }\nrange(0, 3).map(f).return\n";
    sb.write("ancestor_ws.marigold", src);
    let file = "ancestor_ws.marigold";
    let out = build(&sb, &["--format", "json"], file);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(
        doc["diagnostics"][0]["location"]["precision"], "exact",
        "{doc}"
    );
}

#[test]
fn a_compile_error_and_a_panic_have_different_exit_codes_and_the_panic_is_the_programs() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-exit");
    sb.write(
        "bad.marigold",
        "fn f(x: i32) -> i32 { x + nope }\nrange(0, 3).map(f).return\n",
    );
    let mut c = real::marigold_real(&sb);
    c.arg("run").arg("--unoptimized").arg("bad.marigold");
    assert_eq!(code(&guarded(c, None)), 1);

    sb.write(
        "panics.marigold",
        "fn inv(x: i32) -> i32 { 100 / x }\nrange(0, 2).map(inv).return\n",
    );
    let mut c = real::marigold_real(&sb);
    c.arg("run").arg("--unoptimized").arg("panics.marigold");
    let out = guarded(c, None);
    assert_eq!(code(&out), 101, "{}", text(&out.stderr));
    assert!(
        text(&out.stderr).contains("attempt to divide by zero"),
        "{}",
        text(&out.stderr)
    );
    assert!(!text(&out.stderr).contains("[d1]"));
}

#[cfg(unix)]
#[test]
fn a_reader_that_stops_early_ends_the_program_quietly_like_head_does_to_any_unix_tool() {
    use std::io::{BufRead, BufReader};
    use std::process::Stdio;
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-pipe");
    sb.write("pipe_head.marigold", "range(0, 5000000).return\n");
    let mut c = real::marigold_real(&sb);
    c.arg("run")
        .arg("--unoptimized")
        .arg("pipe_head.marigold")
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let mut child = c.spawn().unwrap();
    let stdout = child.stdout.take().unwrap();
    let mut first = Vec::new();
    let mut reader = BufReader::new(stdout);
    for _ in 0..2 {
        let mut line = String::new();
        reader.read_line(&mut line).unwrap();
        first.push(line);
    }
    drop(reader);
    let out = child.wait_with_output().unwrap();
    assert_eq!(first, ["0\n", "1\n"]);
    let err = text(&out.stderr);
    assert!(
        !err.contains("panicked") && !err.contains("Broken pipe"),
        "{err}"
    );
    assert_eq!(code(&out), 0, "{err}");
}

#[cfg(target_os = "linux")]
#[test]
fn a_write_error_other_than_a_closed_pipe_is_still_reported_and_fails_the_program() {
    use std::process::Stdio;
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-full");
    sb.write("write_full.marigold", "range(0, 3).return\n");
    let mut c = real::marigold_real(&sb);
    c.arg("run")
        .arg("--unoptimized")
        .arg("write_full.marigold")
        .stdin(Stdio::null())
        .stdout(
            std::fs::OpenOptions::new()
                .write(true)
                .open("/dev/full")
                .unwrap(),
        )
        .stderr(Stdio::piped());
    let out = c.spawn().unwrap().wait_with_output().unwrap();
    let err = text(&out.stderr);
    assert!(err.contains("failed printing to stdout"), "{err}");
    assert_eq!(code(&out), 101, "{err}");
}

#[test]
fn relative_paths_of_a_program_are_relative_to_the_working_directory() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-cwd");
    sb.write(
        "writer.marigold",
        "range(0, 3).write_file(\"rel.csv\", csv)\n",
    );
    let mut c = real::marigold_real(&sb);
    c.arg("run").arg("--unoptimized").arg("writer.marigold");
    let out = guarded(c, None);
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(
        std::fs::read_to_string(sb.path("rel.csv")).unwrap(),
        "0\n1\n2\n"
    );
}

#[test]
fn run_reads_its_program_from_stdin_when_no_file_is_given() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-stdin");
    let mut c = real::marigold_real(&sb);
    c.arg("run").arg("--unoptimized");
    let out = guarded(c, Some(b"range(0, 3).return\n"));
    assert_eq!(code(&out), 0, "{}", text(&out.stderr));
    assert_eq!(text(&out.stdout), "0\n1\n2\n");
    assert!(sb.project("marigold_program").join("src/gen.rs").exists());
}

#[cfg(unix)]
#[test]
fn real_pipelines_carry_only_the_programs_output_and_the_reports_stay_on_stderr() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-pipes");
    sb.write(
        "pipe_good.marigold",
        "fn f(x: i32) -> i32 { x * 2 }\nrange(0, 4).map(f).return\n",
    );
    sb.write(
        "pipe_bad.marigold",
        "fn f(x: i32) -> i32 { x * nope }\nrange(0, 4).map(f).return\n",
    );

    let out = guarded(
        real::shell(
            &sb,
            "\"$MG\" run --unoptimized pipe_good.marigold 2>err.txt | tr 0-9 a-j",
        ),
        None,
    );
    assert_eq!(text(&out.stdout), "a\nc\ne\ng\n");
    let err = std::fs::read_to_string(sb.path("err.txt")).unwrap();
    assert!(!err.contains("[d1]") && !err.contains("error"), "{err}");

    let out = guarded(
        real::shell(
            &sb,
            "{ \"$MG\" run --unoptimized pipe_bad.marigold 2>err.txt; echo \"status=$?\" >status.txt; } | wc -c",
        ),
        None,
    );
    assert_eq!(
        text(&out.stdout).trim(),
        "0",
        "a program that does not compile prints nothing into the pipe"
    );
    assert_eq!(
        std::fs::read_to_string(sb.path("status.txt"))
            .unwrap()
            .trim(),
        "status=1"
    );
    let err = std::fs::read_to_string(sb.path("err.txt")).unwrap();
    assert!(
        err.contains("error[E0425]") && err.contains("pipe_bad.marigold:1:"),
        "{err}"
    );

    let out = guarded(
        real::shell(
            &sb,
            "{ \"$MG\" build --unoptimized --format json pipe_bad.marigold 2>err.txt; echo \"status=$?\" >status.txt; } | grep -c '\"version\": 1'",
        ),
        None,
    );
    assert_eq!(
        text(&out.stdout).trim(),
        "1",
        "one JSON document for the next command of the pipe"
    );
    assert_eq!(
        std::fs::read_to_string(sb.path("status.txt"))
            .unwrap()
            .trim(),
        "status=1"
    );
}

#[cfg(unix)]
fn deny_warnings_in_the_project(sb: &Sandbox) -> std::path::PathBuf {
    let wrapper = sb.path("deny-warnings.sh");
    build_support::shim::write_executable(
        &wrapper,
        "#!/bin/sh\nrustc=\"$1\"\nshift\nexec \"$rustc\" \"$@\" -D warnings\n",
    );
    wrapper
}

#[cfg(unix)]
#[test]
fn denying_warnings_does_not_fail_programs_because_of_the_generated_glue() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-deny");
    let wrapper = deny_warnings_in_the_project(&sb);
    for name in [
        "g01_unnamed_returning",
        "g02_unnamed_nonreturning",
        "g03_var_named_returning",
        "g06_struct_plain",
        "g08_enum_and_range",
        "g09_fn",
        "g11_struct_enum_struct_interleave",
        "g15_two_of_each",
        "g16_unicode",
        "g26_bounded_types_example",
    ] {
        let file = copy_golden(&sb, name);
        let mut c = real::marigold_real(&sb);
        c.env("RUSTC_WORKSPACE_WRAPPER", &wrapper)
            .arg("build")
            .arg("--unoptimized")
            .arg(&file);
        let out = guarded(c, None);
        assert_eq!(
            code(&out),
            0,
            "{name}: glue lints (unused_imports, unused_mut) stay allowed under -D warnings: {}",
            text(&out.stderr)
        );
    }
}

#[cfg(unix)]
#[test]
fn denying_warnings_still_fails_on_a_warning_in_the_users_own_code() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-deny-user");
    let wrapper = deny_warnings_in_the_project(&sb);
    let src = "fn f(x: i32) -> i32 {\n    let unused = 1;\n    x\n}\nrange(0, 3).map(f).return\n";
    sb.write("user_warning_denied.marigold", src);
    let mut c = real::marigold_real(&sb);
    c.env("RUSTC_WORKSPACE_WRAPPER", &wrapper)
        .args(["build", "--unoptimized", "--format", "json"])
        .arg("user_warning_denied.marigold");
    let out = guarded(c, None);
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let diagnostics = doc["diagnostics"].as_array().unwrap();
    assert_eq!(diagnostics.len(), 1, "{doc}");
    assert_eq!(diagnostics[0]["code"], "unused_variables");
    assert_eq!(diagnostics[0]["location"]["range"]["start_line"], 2);
    assert_eq!(doc["counts"]["hidden_noise"], 0);
}

#[test]
fn a_literal_out_of_range_for_the_inferred_type_is_a_compile_error_on_its_own_marigold_line() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-overflow");
    sb.write(
        "overflow.marigold",
        "fn f(x: i32) -> i32 { x }\nrange(3000000000, 3000000003).map(f).return\n",
    );
    let out = build(&sb, &["--format", "json"], "overflow.marigold");
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let d = &doc["diagnostics"][0];
    assert_eq!(d["code"], "overflowing_literals", "{doc}");
    assert_eq!(d["location"]["range"]["start_line"], 2, "{doc}");
    assert_eq!(d["location"]["range"]["start_column"], 1, "{doc}");
    assert_eq!(
        d["location"]["range"]["end_column"], 30,
        "the range(...) input that holds the literal: {doc}"
    );
}

#[test]
fn an_undefined_fold_initial_function_is_explained_like_the_fold_function() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-fold-init");
    sb.write(
        "fold_init.marigold",
        "fn add(a: i32, b: i32) -> i32 { a + b }\nrange(0, 5).fold(zero_value, add).return\n",
    );
    let out = build(
        &sb,
        &["--format", "json", "--detail", "snippet"],
        "fold_init.marigold",
    );
    assert_eq!(code(&out), 1, "{}", text(&out.stderr));
    let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
    let d = &doc["diagnostics"][0];
    assert_eq!(d["title"], "function `zero_value` is not defined", "{doc}");
    assert_eq!(d["explanation"]["rule"], "undefined-function", "{doc}");
}

#[test]
fn an_undefined_function_in_fold_and_keep_first_n_is_explained_like_one_in_map() {
    if real::skipped() {
        return;
    }
    let sb = Sandbox::new("e2e-fold");
    for (stage, source, name) in [
        ("fold", "range(0, 5).fold(0, add_them).return\n", "add_them"),
        (
            "keep_first_n",
            "range(0, 5).keep_first_n(2, order_them).return\n",
            "order_them",
        ),
    ] {
        let file = format!("undefined_{stage}.marigold");
        sb.write(&file, source);
        let out = build(&sb, &["--format", "json", "--detail", "snippet"], &file);
        assert_eq!(code(&out), 1, "{stage}: {}", text(&out.stderr));
        let doc: Value = serde_json::from_slice(&out.stdout).unwrap();
        let d = &doc["diagnostics"][0];
        assert_eq!(
            d["explanation"]["rule"], "undefined-function",
            "{stage}: {doc}"
        );
        assert_eq!(
            d["title"],
            format!("function `{name}` is not defined"),
            "{stage}"
        );
        assert!(
            d["explanation"]["help"]
                .as_str()
                .unwrap()
                .contains(&format!("`.{stage}(...)`")),
            "{stage}: {doc}"
        );
    }
}
