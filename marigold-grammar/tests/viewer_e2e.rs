//! Tier 3: the viewer page in a real headless Chromium, driven over the DevTools protocol by
//! `tests/viewer_e2e/run.mjs` (plain node, no packages). Slow and dependent on a browser, so it
//! is `#[ignore]`d: it is never part of `cargo test`, and when it is asked for it never skips
//! silently. Missing node or Chrome fails the test.
//!
//! ```text
//! cargo test -p marigold-grammar --test viewer_e2e -- --ignored --nocapture
//! ```
//!
//! `MARIGOLD_CHROME` names the browser binary; otherwise `google-chrome`, `chromium` and the
//! Playwright browsers directory are tried. `MARIGOLD_E2E_ONLY=<regex>` runs a subset.
#![cfg(not(target_family = "wasm"))]

mod common;
#[path = "common/viewer.rs"]
mod viewer_common;

use std::path::Path;
use std::process::Command;
use viewer_common::{run_with_hang_guard, scratch_dir, tool_available, write_fixtures};

#[test]
#[ignore = "needs node and Chrome or Chromium; run with --ignored"]
fn the_viewer_page_works_in_a_real_browser() {
    let node = std::env::var("MARIGOLD_NODE").unwrap_or_else(|_| "node".to_string());
    assert!(
        tool_available(&node),
        "this test needs node, and `{node}` cannot be run"
    );
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let fixtures = scratch_dir("e2e");
    write_fixtures(&fixtures, false);
    let profile = scratch_dir("e2e-chrome-profile");
    let mut command = Command::new(node);
    command
        .arg(root.join("tests/viewer_e2e/run.mjs"))
        .env("MARIGOLD_VIEWER_FIXTURES", &fixtures)
        .env("MARIGOLD_VIEWER_DIR", root.join("src/viewer"))
        .env("MARIGOLD_CHROME_PROFILE", &profile);
    let (ok, output) = run_with_hang_guard(command, 600);
    let _ = std::fs::remove_dir_all(&fixtures);
    let _ = std::fs::remove_dir_all(&profile);
    println!("{output}");
    assert!(ok, "browser tests failed:\n{output}");
    assert!(
        output.contains("\n1.."),
        "the browser run did not finish:\n{output}"
    );
}
