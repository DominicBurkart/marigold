//! End-to-end tests for `marigold emit --format html` (issue #400, task T7).
//!
//! Needs `--features cli`. Oracles: `marigold_grammar::viewer::render_html` over
//! `marigold_generate` (the page must be exactly the library's), the existing golden JSON documents of
//! `tests/golden/emit` (the embedded data block must equal them), and `--format rust` (the failure
//! behaviour must be identical).
#![cfg(feature = "cli")]

use marigold_grammar::emit::EmitDocument;
use marigold_grammar::marigold_generate;
use marigold_grammar::viewer::render_html;
use serde_json::Value;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};

fn marigold() -> Command {
    Command::new(env!("CARGO_BIN_EXE_marigold"))
}

fn golden_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/golden/emit")
}

fn golden_variant() -> &'static str {
    if cfg!(any(feature = "tokio", feature = "async-std")) {
        "io_and_async_runtime"
    } else {
        "io"
    }
}

fn run_stdin(args: &[&str], input: &[u8]) -> Output {
    let mut child = marigold()
        .arg("emit")
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdin = child.stdin.take().unwrap();
    let input = input.to_vec();
    let writer = std::thread::spawn(move || {
        let _ = stdin.write_all(&input);
    });
    let out = child.wait_with_output().unwrap();
    writer.join().unwrap();
    out
}

fn programs() -> Vec<(String, String)> {
    let mut v: Vec<_> = std::fs::read_dir(golden_dir())
        .unwrap()
        .flatten()
        .filter(|e| e.path().extension().is_some_and(|x| x == "marigold"))
        .map(|e| {
            (
                e.path().file_stem().unwrap().to_string_lossy().into_owned(),
                std::fs::read_to_string(e.path()).unwrap(),
            )
        })
        .collect();
    v.sort();
    v
}

fn data_block(page: &str) -> &str {
    let open = "<script type=\"application/json\" id=\"marigold-document\">";
    let start = page.find(open).unwrap() + open.len();
    &page[start..start + page[start..].find("</script>").unwrap()]
}

#[test]
fn html_output_is_exactly_the_library_page_for_every_golden_program() {
    let all = programs();
    assert!(all.len() >= 26);
    for (name, src) in all {
        let out = run_stdin(&["--format", "html"], src.as_bytes());
        assert!(out.status.success(), "{name}: {out:?}");
        assert!(out.stderr.is_empty(), "{name}");
        let page = String::from_utf8(out.stdout).unwrap();
        let program = marigold_generate(&src).unwrap();
        let document = EmitDocument::new(&src, &program.rust, &program.map);
        assert_eq!(page, render_html(&document), "{name}");
    }
}

#[test]
fn the_embedded_document_is_the_golden_json_document() {
    for (name, src) in programs() {
        let path = golden_dir()
            .join(golden_variant())
            .join(format!("{name}.json"));
        let Ok(text) = std::fs::read_to_string(&path) else {
            continue;
        };
        let out = run_stdin(&["--format", "html"], src.as_bytes());
        let page = String::from_utf8(out.stdout).unwrap();
        let embedded: Value = serde_json::from_str(data_block(&page)).unwrap();
        let mut golden: Value = serde_json::from_str(&text).unwrap();
        golden["features"] = embedded["features"].clone();
        assert_eq!(embedded, golden, "{name}");
    }
}

#[test]
fn html_is_deterministic_and_the_same_from_a_file_and_from_stdin() {
    let (name, src) = programs()
        .into_iter()
        .find(|(n, _)| n.starts_with("g16"))
        .unwrap();
    let path = std::env::temp_dir().join(format!(
        "marigold-html-{}-{name}.marigold",
        std::process::id()
    ));
    std::fs::write(&path, &src).unwrap();
    let a = marigold()
        .args(["emit", "--format", "html"])
        .arg(&path)
        .output()
        .unwrap();
    let b = marigold()
        .args(["emit", "--format", "html"])
        .arg(&path)
        .output()
        .unwrap();
    let c = run_stdin(&["--format", "html"], src.as_bytes());
    let _ = std::fs::remove_file(&path);
    assert!(a.status.success());
    assert_eq!(a.stdout, b.stdout);
    assert_eq!(a.stdout, c.stdout);
    assert!(a.stdout.is_ascii());
}

#[test]
fn a_program_that_does_not_compile_fails_exactly_like_format_rust() {
    for src in ["range(0, 3", "x =", "range(0, 3).return §", "fn f( { }"] {
        let html = run_stdin(&["--format", "html"], src.as_bytes());
        let rust = run_stdin(&["--format", "rust"], src.as_bytes());
        assert_eq!(html.status.code(), Some(1), "{src:?}");
        assert!(
            html.stdout.is_empty(),
            "{src:?}: stdout is a complete page or empty"
        );
        assert_eq!(html.stderr, rust.stderr, "{src:?}");
    }
}

#[test]
fn an_unreadable_input_exits_2_with_no_page() {
    let out = marigold()
        .args(["emit", "--format", "html", "/nonexistent/file.marigold"])
        .output()
        .unwrap();
    assert_eq!(out.status.code(), Some(2));
    assert!(out.stdout.is_empty());
}

#[test]
fn the_empty_program_has_a_page_with_no_segments() {
    let out = run_stdin(&["--format", "html"], b"");
    assert!(out.status.success());
    let page = String::from_utf8(out.stdout).unwrap();
    let embedded: Value = serde_json::from_str(data_block(&page)).unwrap();
    assert_eq!(embedded["segments"], serde_json::json!([]));
}

#[test]
fn help_describes_the_html_format_and_unknown_formats_are_still_rejected() {
    let help = marigold().args(["emit", "--help"]).output().unwrap();
    let text = String::from_utf8_lossy(&help.stdout);
    assert!(text.contains("html"), "{text}");
    assert!(text.contains("#seg=N"), "{text}");
    let bad = marigold()
        .args(["emit", "--format", "pdf"])
        .output()
        .unwrap();
    assert_eq!(bad.status.code(), Some(2));
    assert!(String::from_utf8_lossy(&bad.stderr).contains("html"));
}

#[test]
fn a_reader_that_goes_away_early_is_not_an_error() {
    let mut child = marigold()
        .args(["emit", "--format", "html"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(b"range(0, 3).return")
        .unwrap();
    drop(child.stdout.take());
    let status = child.wait().unwrap();
    assert!(status.success());
}
