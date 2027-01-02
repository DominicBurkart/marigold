#![cfg(all(feature = "cli", not(target_family = "wasm")))]

use std::io::Write;
use std::process::{Command, Output, Stdio};

fn analyze(args: &[&str], stdin: &str) -> Output {
    let mut child = Command::new(env!("CARGO_BIN_EXE_marigold"))
        .arg("analyze")
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(stdin.as_bytes())
        .unwrap();
    child.wait_with_output().unwrap()
}

fn streams(out: &Output) -> usize {
    assert!(out.status.success(), "{out:?}");
    let json: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    json["streams"].as_array().unwrap().len()
}

#[test]
fn analyzes_a_program_from_a_file() {
    let path = std::env::temp_dir().join(format!(
        "marigold-analyze-cli-{}.marigold",
        std::process::id()
    ));
    std::fs::write(&path, "\n  range(0, 10).return\n").unwrap();
    let out = analyze(&[path.to_str().unwrap()], "");
    std::fs::remove_file(&path).unwrap();
    assert_eq!(streams(&out), 1);
}

#[test]
fn analyzes_a_program_from_stdin() {
    assert_eq!(
        streams(&analyze(&[], "range(0, 3).return\nrange(0, 4).return\n")),
        2
    );
}

#[test]
fn a_program_that_does_not_parse_exits_nonzero_with_no_output() {
    let out = analyze(&[], "range(");
    assert!(!out.status.success(), "{out:?}");
    assert!(out.stdout.is_empty());
}

#[test]
fn a_missing_file_exits_nonzero() {
    let out = analyze(&["/nonexistent/marigold-program"], "");
    assert!(!out.status.success(), "{out:?}");
}

#[test]
fn take_while_reports_an_upper_bound_and_constant_space() {
    let out = analyze(
        &[],
        "fn less_than_4(i: &i32) -> bool {\n  *i < 4\n}\n\nrange(0, 10).take_while(less_than_4).write_file(\"/proc/stdout\", csv)\n",
    );
    assert!(out.status.success(), "{out:?}");
    let json: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    let stream = &json["streams"][0];
    assert_eq!(stream["space_class"], "O(1)");
    assert_eq!(stream["exact_space"], "O(1)");
    assert_eq!(stream["cardinality"], "\u{2264}10");
}

#[test]
fn reports_the_cardinality_of_skip_and_take() {
    for (stream, expected) in [
        ("range(0, 10).skip(4)", "6"),
        ("range(0, 3).skip(10)", "0"),
        ("range(0, 3).skip(3)", "0"),
        ("range(0, 3).skip(0)", "3"),
        ("range(0, 6).skip(3)", "3"),
        ("range(-5, 0).skip(2)", "3"),
        ("range(0, 10).skip(3).take(2)", "2"),
        ("range(0, 10).skip(3).skip(3)", "4"),
        ("range(0, 5).take(10)", "5"),
    ] {
        let out = analyze(&[], &format!("{stream}.write_file(\"/proc/stdout\", csv)"));
        assert!(out.status.success(), "{stream}: {out:?}");
        let json: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
        assert_eq!(json["program_cardinality"], expected, "{stream}");
        assert_eq!(json["streams"][0]["cardinality"], expected, "{stream}");
    }
}
