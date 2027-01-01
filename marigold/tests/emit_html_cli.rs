//! End-to-end tests for `marigold emit --format html` (issue #400, task T7).
//!
//! Needs `--features cli`. Oracles: `marigold_grammar::viewer::render_html` over
//! `marigold_generate` (the page must be exactly the library's), the existing golden JSON documents of
//! `tests/golden/emit` (the embedded data block must equal them), and `--format rust` (the failure
//! behaviour must be identical).
#![cfg(feature = "cli")]

use marigold_grammar::emit::EmitDocument;
use marigold_grammar::marigold_generate;
use marigold_grammar::viewer::{render_html, render_html_with, ViewerOptions};
use serde_json::Value;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::time::{Duration, Instant};

const HANG_GUARD_SECONDS: u64 = 60;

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

fn run_guarded(mut command: Command, input: &[u8]) -> Output {
    let mut child = command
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
    let mut stdout = child.stdout.take().unwrap();
    let mut stderr = child.stderr.take().unwrap();
    let out_reader = std::thread::spawn(move || {
        let mut bytes = Vec::new();
        let _ = stdout.read_to_end(&mut bytes);
        bytes
    });
    let err_reader = std::thread::spawn(move || {
        let mut bytes = Vec::new();
        let _ = stderr.read_to_end(&mut bytes);
        bytes
    });
    let started = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break status;
        }
        if started.elapsed() > Duration::from_secs(HANG_GUARD_SECONDS) {
            let _ = child.kill();
            let _ = child.wait();
            panic!("hang guard: the marigold process ran for more than {HANG_GUARD_SECONDS}s");
        }
        std::thread::sleep(Duration::from_millis(10));
    };
    writer.join().unwrap();
    Output {
        status,
        stdout: out_reader.join().unwrap(),
        stderr: err_reader.join().unwrap(),
    }
}

fn run_stdin(args: &[&str], input: &[u8]) -> Output {
    let mut command = marigold();
    command.arg("emit").args(args);
    run_guarded(command, input)
}

fn run_file(args: &[&str], path: &Path) -> Output {
    let mut command = marigold();
    command.arg("emit").args(args).arg(path);
    run_guarded(command, b"")
}

fn temp_program(file_name: &str, source: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("marigold-html-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join(file_name);
    std::fs::write(&path, source).unwrap();
    path
}

fn title_of(page: &str) -> &str {
    let start = page.find("<title>").unwrap() + "<title>".len();
    &page[start..start + page[start..].find("</title>").unwrap()]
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
fn html_is_deterministic_and_a_file_differs_from_stdin_only_by_its_title() {
    let (name, src) = programs()
        .into_iter()
        .find(|(n, _)| n.starts_with("g16"))
        .unwrap();
    let path = temp_program(&format!("{name}.marigold"), &src);
    let a = run_file(&["--format", "html"], &path);
    let b = run_file(&["--format", "html"], &path);
    let c = run_stdin(&["--format", "html"], src.as_bytes());
    let _ = std::fs::remove_file(&path);
    assert!(a.status.success());
    assert_eq!(a.stdout, b.stdout);
    assert!(a.stdout.is_ascii());
    let from_file = String::from_utf8(a.stdout).unwrap();
    let from_stdin = String::from_utf8(c.stdout).unwrap();
    assert_ne!(from_file, from_stdin, "the file's name is in its title");
    assert!(from_file.contains(&format!("<h1 id=\"mv-title\">{name}</h1>")));
    assert_eq!(
        from_file
            .replacen(
                &format!("<title>{name}</title>"),
                "<title>Marigold source map</title>",
                1
            )
            .replacen(
                &format!("<h1 id=\"mv-title\">{name}</h1>"),
                "<h1 id=\"mv-title\">Marigold source and generated Rust</h1>",
                1
            ),
        from_stdin
    );
}

#[test]
fn the_page_title_is_the_file_stem_escaped_and_the_default_for_stdin() {
    let src = "range(0, 3).return";
    let program = marigold_generate(src).unwrap();
    let document = EmitDocument::new(src, &program.rust, &program.map);
    let mut stems = vec!["plain", "with space", "a&b'c", "e\u{301}\u{1f600}"];
    if !cfg!(windows) {
        stems.push("a<b>&\"'");
    }
    for stem in stems {
        let path = temp_program(&format!("{stem}.marigold"), src);
        let out = run_file(&["--format", "html"], &path);
        let _ = std::fs::remove_file(&path);
        assert!(out.status.success(), "{stem}");
        let page = String::from_utf8(out.stdout).unwrap();
        assert_eq!(
            page,
            render_html_with(&document, &ViewerOptions::new().with_title(stem)),
            "{stem}"
        );
        assert!(!title_of(&page).contains(['<', '>', '"']), "{stem}");
    }
    let out = run_stdin(&["--format", "html"], src.as_bytes());
    let page = String::from_utf8(out.stdout).unwrap();
    assert_eq!(page, render_html(&document));
    assert_eq!(title_of(&page), "Marigold source map");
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
fn an_input_too_large_to_check_fails_exactly_like_format_rust() {
    let dir = std::env::temp_dir().join(format!("marigold-html-big-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let path = dir.join("too_big.marigold");
    std::fs::write(
        &path,
        format!("{}range(0,", " ".repeat(10 * 1024 * 1024 + 1)),
    )
    .unwrap();
    let html = run_file(&["--format", "html"], &path);
    let rust = run_file(&["--format", "rust"], &path);
    let _ = std::fs::remove_dir_all(&dir);
    assert_eq!(html.status.code(), Some(1));
    assert!(html.stdout.is_empty());
    let stderr = String::from_utf8_lossy(&html.stderr).into_owned();
    assert!(
        stderr.contains(":1:10485770: error[syntax-error]: Parse error"),
        "{stderr}"
    );
    assert_eq!(html.stderr, rust.stderr);
}

#[test]
fn an_unreadable_input_exits_2_with_no_page() {
    let out = run_file(
        &["--format", "html"],
        Path::new("/nonexistent/file.marigold"),
    );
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
    let help = run_stdin(&["--help"], b"");
    let text = String::from_utf8_lossy(&help.stdout);
    assert!(text.contains("html"), "{text}");
    assert!(text.contains("#seg=N"), "{text}");
    assert!(text.contains("#src=A-B"), "{text}");
    assert!(text.contains("#gen=A-B"), "{text}");
    assert!(
        text.contains("The page title is the name of FILE without its extension."),
        "{text}"
    );
    let bad = run_stdin(&["--format", "pdf"], b"");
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
    let started = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break status;
        }
        if started.elapsed() > Duration::from_secs(HANG_GUARD_SECONDS) {
            let _ = child.kill();
            let _ = child.wait();
            panic!("hang guard: the marigold process ran for more than {HANG_GUARD_SECONDS}s");
        }
        std::thread::sleep(Duration::from_millis(10));
    };
    assert!(status.success());
}

#[cfg(target_os = "linux")]
#[test]
fn a_full_disk_is_exit_two_not_silent_success_for_html() {
    let path = temp_program("full.marigold", "range(0, 3).return");
    let mut command = marigold();
    command
        .args(["emit", "--format", "html"])
        .arg(&path)
        .stdout(
            std::fs::OpenOptions::new()
                .write(true)
                .open("/dev/full")
                .unwrap(),
        )
        .stderr(Stdio::piped());
    let mut child = command.spawn().unwrap();
    let mut stderr = child.stderr.take().unwrap();
    let reader = std::thread::spawn(move || {
        let mut bytes = Vec::new();
        let _ = stderr.read_to_end(&mut bytes);
        bytes
    });
    let started = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break status;
        }
        if started.elapsed() > Duration::from_secs(HANG_GUARD_SECONDS) {
            let _ = child.kill();
            let _ = child.wait();
            panic!("hang guard: the marigold process ran for more than {HANG_GUARD_SECONDS}s");
        }
        std::thread::sleep(Duration::from_millis(10));
    };
    let stderr = String::from_utf8_lossy(&reader.join().unwrap()).into_owned();
    assert_eq!(status.code(), Some(2), "{stderr}");
    assert!(stderr.contains("could not write to stdout"), "{stderr}");
}

#[test]
fn the_documentation_mentions_the_html_format() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    for file in [
        "README.md",
        "marigold/README.md",
        "integrations/claude/README.md",
        "integrations/claude/skills/marigold/SKILL.md",
    ] {
        let text = std::fs::read_to_string(root.join(file)).unwrap();
        assert!(
            text.contains("html"),
            "{file} does not mention the html format"
        );
    }
    let skill =
        std::fs::read_to_string(root.join("integrations/claude/skills/marigold/SKILL.md")).unwrap();
    assert!(skill.contains("--format html"));
    let too_wide: Vec<_> = skill
        .lines()
        .enumerate()
        .skip(4)
        .filter(|(_, line)| line.chars().count() > 80)
        .map(|(n, _)| n + 1)
        .collect();
    assert!(
        too_wide.is_empty(),
        "SKILL.md lines over 80 columns: {too_wide:?}"
    );
}
