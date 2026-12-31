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
use viewer_common::{node_or_skip, run_with_hang_guard, scratch_dir, write_fixtures};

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
    let (ok, output) = run_with_hang_guard(command, 120);
    if keep.is_none() {
        let _ = std::fs::remove_dir_all(&fixtures);
    }
    assert!(ok, "node tests failed:\n{output}");
}
