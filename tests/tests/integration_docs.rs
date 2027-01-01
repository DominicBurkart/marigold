use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};

const DOCS: &[&str] = &[
    "integrations/claude/README.md",
    "integrations/claude/skills/marigold/SKILL.md",
    "integrations/codex/README.md",
    "integrations/codex/AGENTS.md",
    "integrations/pi/README.md",
    "integrations/pi/skills/marigold/SKILL.md",
];

const NOT_DIAGNOSTIC_CODES: &[&str] = &[
    "a-b",
    "async-std",
    "build-finished",
    "compiler-artifact",
    "compiler-message",
    "failure-note",
    "future-level",
    "site-a",
    "site-b",
    "stage-function-argument-count",
    "stage-function-argument-type",
    "stage-function-return-type",
    "stream-variable-item-not-copy",
    "undefined-function",
];

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("..")
}

fn read(path: &Path) -> String {
    fs::read_to_string(path).unwrap_or_else(|e| panic!("{}: {e}", path.display()))
}

fn rust_sources(dir: &Path) -> Vec<PathBuf> {
    fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
        .map(|entry| entry.expect("directory entry").path())
        .flat_map(|path| {
            if path.is_dir() {
                rust_sources(&path)
            } else if path.extension().is_some_and(|x| x == "rs") {
                vec![path]
            } else {
                Vec::new()
            }
        })
        .collect()
}

fn is_kebab_case(s: &str) -> bool {
    s.contains('-')
        && s.split('-')
            .all(|word| !word.is_empty() && word.bytes().all(|b| b.is_ascii_lowercase()))
}

fn diagnostic_codes() -> BTreeSet<String> {
    rust_sources(&root().join("marigold-grammar/src"))
        .iter()
        .flat_map(|path| {
            let source = read(path);
            let production = source
                .split("#[cfg(test)]\nmod tests")
                .next()
                .unwrap_or_default();
            production
                .lines()
                .filter(|line| !line.trim_start().starts_with("//"))
                .flat_map(|line| line.split('"'))
                .filter(|s| is_kebab_case(s) && !NOT_DIAGNOSTIC_CODES.contains(s))
                .map(str::to_owned)
                .collect::<Vec<_>>()
        })
        .collect()
}

#[test]
fn diagnostic_codes_are_found_in_the_grammar_sources() {
    let codes = diagnostic_codes();
    for known in [
        "syntax-error",
        "cyclic-bound",
        "codegen-error",
        "undefined-fn",
        "redeclared-stream-variable",
        "resolver-diagnostics-truncated",
    ] {
        assert!(codes.contains(known), "{known} not found in {codes:?}");
    }
}

#[test]
fn integration_docs_list_every_diagnostic_code() {
    let codes = diagnostic_codes();
    let missing: Vec<String> = DOCS
        .iter()
        .flat_map(|doc| {
            let text = read(&root().join(doc));
            codes
                .iter()
                .filter(|code| !text.contains(&format!("`{code}`")))
                .map(|code| format!("{doc}: `{code}`"))
                .collect::<Vec<_>>()
        })
        .collect();
    assert!(
        missing.is_empty(),
        "diagnostic codes missing from integration docs (a kebab-case literal in \
         marigold-grammar that is not a diagnostic code belongs in NOT_DIAGNOSTIC_CODES):\n{}",
        missing.join("\n")
    );
}
