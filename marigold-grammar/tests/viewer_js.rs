//! Tier 2: the pure logic of the viewer script (byte to UTF-16 offsets, tokenizers, the segment
//! index and its lookups, URL hashes, page integrity) is tested with `node --test`, which needs
//! no packages. The fixtures are written here from the library's `SourceMap`, so the script is
//! checked against `generated_for_source_innermost` and `source_for_generated`, not against
//! itself. Without node this test prints a loud notice and passes, unless
//! `MARIGOLD_REQUIRE_NODE=1` is set.
#![cfg(not(target_family = "wasm"))]

mod common;
#[path = "common/viewer.rs"]
mod viewer_common;

use std::path::Path;
use std::process::Command;
use viewer_common::{
    node_or_skip, node_required, run_with_hang_guard, rust_corpus_files, scratch_dir,
    write_fixtures,
};

#[test]
fn the_viewer_script_passes_its_node_tests() {
    let Some(node) = node_or_skip() else { return };
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let keep = std::env::var_os("MARIGOLD_KEEP_FIXTURES").map(std::path::PathBuf::from);
    let fixtures = keep.clone().unwrap_or_else(|| scratch_dir("fixtures"));
    std::fs::create_dir_all(&fixtures).unwrap();
    write_fixtures(&fixtures, true);
    let mut command = Command::new(node);
    let mut files: Vec<_> = std::fs::read_dir(root.join("tests/viewer_js"))
        .unwrap()
        .flatten()
        .map(|e| e.path())
        .filter(|p| p.to_string_lossy().ends_with(".test.mjs"))
        .collect();
    files.sort();
    assert!(!files.is_empty());
    command
        .arg("--test")
        .args(&files)
        .env("MARIGOLD_VIEWER_FIXTURES", &fixtures)
        .env(
            "MARIGOLD_VIEWER_DIR",
            std::env::var("MARIGOLD_VIEWER_DIR")
                .unwrap_or_else(|_| root.join("src/viewer").display().to_string()),
        )
        .env("MARIGOLD_PEST", root.join("src/marigold.pest"));
    let (ok, output) = run_with_hang_guard(command, 60);
    if keep.is_none() {
        let _ = std::fs::remove_dir_all(&fixtures);
    }
    assert!(ok, "node tests failed:\n{output}");
}

fn env_of(pairs: &'static [(&'static str, &'static str)]) -> impl Fn(&str) -> Option<String> {
    move |name| {
        pairs
            .iter()
            .find(|(k, _)| *k == name)
            .map(|(_, v)| v.to_string())
    }
}

#[test]
fn a_missing_node_is_a_failure_when_requested_explicitly_or_in_ci() {
    assert!(!node_required(env_of(&[])));
    assert!(node_required(env_of(&[("MARIGOLD_REQUIRE_NODE", "1")])));
    assert!(node_required(env_of(&[("MARIGOLD_REQUIRE_NODE", "yes")])));
    assert!(node_required(env_of(&[("CI", "true")])));
    assert!(node_required(env_of(&[("GITHUB_ACTIONS", "true")])));
    assert!(node_required(env_of(&[
        ("CI", "true"),
        ("MARIGOLD_REQUIRE_NODE", "1")
    ])));
}

#[test]
fn falsy_values_do_not_count_as_set() {
    for falsy in ["", "0", "false", "FALSE", "no", "off", " 0 "] {
        let value: &'static str = Box::leak(falsy.to_string().into_boxed_str());
        let pairs: &'static [(&'static str, &'static str)] =
            Box::leak(vec![("MARIGOLD_REQUIRE_NODE", value)].into_boxed_slice());
        assert!(!node_required(env_of(pairs)), "{falsy:?}");
    }
    assert!(!node_required(env_of(&[("CI", "false")])));
    assert!(!node_required(env_of(&[("CI", "")])));
    assert!(
        !node_required(env_of(&[("CI", "true"), ("MARIGOLD_REQUIRE_NODE", "0")])),
        "an explicit 0 turns the requirement off even in CI"
    );
}

fn rerun_without_node(env: &[(&str, &str)]) -> (bool, String) {
    let mut command = Command::new(std::env::current_exe().unwrap());
    command
        .args(["the_viewer_script_passes_its_node_tests", "--exact"])
        .env_remove("CI")
        .env_remove("GITHUB_ACTIONS")
        .env_remove("MARIGOLD_REQUIRE_NODE")
        .env("MARIGOLD_NODE", "marigold-no-such-node-binary");
    for (name, value) in env {
        command.env(name, value);
    }
    run_with_hang_guard(command, 60)
}

#[test]
fn without_node_the_test_skips_loudly_unless_node_is_required() {
    let (ok, output) = rerun_without_node(&[]);
    assert!(ok, "{output}");
    assert!(
        output.contains("*** SKIPPED: node is not installed"),
        "{output}"
    );
    assert!(output.contains("1 passed"), "{output}");
    let (ok, output) = rerun_without_node(&[("CI", "true"), ("MARIGOLD_REQUIRE_NODE", "0")]);
    assert!(ok && output.contains("SKIPPED"), "{output}");
    for env in [
        [("MARIGOLD_REQUIRE_NODE", "1")],
        [("CI", "true")],
        [("GITHUB_ACTIONS", "true")],
    ] {
        let (ok, output) = rerun_without_node(&env);
        assert!(!ok, "{env:?}: {output}");
        assert!(output.contains("node is required"), "{env:?}: {output}");
        assert!(!output.contains("SKIPPED"), "{env:?}: {output}");
    }
}

#[test]
fn the_rust_corpus_walk_stays_inside_its_root_and_is_bounded() {
    let outer = scratch_dir("corpus");
    let root = outer.join("crate");
    std::fs::create_dir_all(root.join("src/deep")).unwrap();
    std::fs::write(outer.join("outside.rs"), "fn outside() {}").unwrap();
    std::fs::write(root.join("src/a.rs"), "fn a() {}").unwrap();
    std::fs::write(root.join("src/deep/b.rs"), "fn b() {}").unwrap();
    std::fs::write(root.join("src/notes.txt"), "not rust").unwrap();
    #[cfg(unix)]
    {
        std::os::unix::fs::symlink(&outer, root.join("src/up")).unwrap();
        std::os::unix::fs::symlink(outer.join("outside.rs"), root.join("src/link.rs")).unwrap();
    }
    let files = rust_corpus_files(&root, 100, 1 << 20);
    let names: Vec<_> = files
        .iter()
        .map(|p| p.strip_prefix(&root).unwrap().to_path_buf())
        .collect();
    let expected: Vec<std::path::PathBuf> = vec![
        ["src", "a.rs"].iter().collect(),
        ["src", "deep", "b.rs"].iter().collect(),
    ];
    assert_eq!(names, expected);
    assert_eq!(rust_corpus_files(&root, 1, 1 << 20).len(), 1, "file cap");
    assert_eq!(rust_corpus_files(&root, 100, 10).len(), 1, "byte cap");
    assert_eq!(
        rust_corpus_files(&root, 100, 18).len(),
        2,
        "two 9-byte files fit in 18 bytes"
    );
    assert_eq!(rust_corpus_files(&root, 100, 17).len(), 1, "but not in 17");
    assert_eq!(
        rust_corpus_files(&root, 2, 1 << 20).len(),
        2,
        "file cap fits"
    );
    let _ = std::fs::remove_dir_all(&outer);
}
