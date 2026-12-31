#![cfg(feature = "otel")]

use marigold_grammar::{marigold_generate_instrumented, marigold_parse_instrumented};
use std::fs;
use std::path::PathBuf;

mod common;
use common::programs::PROGRAMS;

fn config_dir() -> &'static str {
    match (
        cfg!(any(feature = "tokio", feature = "async-std")),
        cfg!(feature = "io"),
    ) {
        (false, false) => "plain",
        (false, true) => "io",
        (true, false) => "async",
        (true, true) => "async-io",
    }
}

fn fixtures_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/otel_golden")
}

fn index_text() -> String {
    let mut out = String::new();
    for (name, src, opts) in PROGRAMS {
        let tag = opts.tag();
        out.push_str(&format!(
            "{name}\t{tag}\t{}\n",
            src.replace('\t', "\\t")
                .replace('\r', "\\r")
                .replace('\n', "\\n")
        ));
    }
    out
}

fn blessing() -> bool {
    std::env::var_os("MARIGOLD_BLESS_GOLDEN").is_some()
}

const CONFIG_DIRS: [&str; 4] = ["plain", "io", "async", "async-io"];

const BLESSED: &str = "golden fixtures were rewritten: review `git diff`, then run again without MARIGOLD_BLESS_GOLDEN";

fn golden_names() -> Vec<String> {
    let mut names: Vec<String> = PROGRAMS
        .iter()
        .map(|(n, _, _)| format!("{n}.rs.golden"))
        .collect();
    names.sort();
    names
}

fn file_names(dir: &std::path::Path) -> Vec<String> {
    let mut names: Vec<String> = fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
        .map(|e| e.unwrap().file_name().into_string().unwrap())
        .collect();
    names.sort();
    names
}

#[test]
fn instrumented_code_matches_golden_fixtures_byte_for_byte() {
    let dir = fixtures_root().join(config_dir());
    let bless = blessing();
    if bless {
        fs::create_dir_all(&dir).unwrap();
        fs::write(fixtures_root().join("index.tsv"), index_text()).unwrap();
        let wanted = golden_names();
        for name in file_names(&dir) {
            if !wanted.contains(&name) {
                fs::remove_file(dir.join(name)).unwrap();
            }
        }
    }
    for (name, src, opts) in PROGRAMS {
        let generated = marigold_parse_instrumented(src, &opts.options())
            .unwrap_or_else(|e| panic!("program {name} failed to generate: {e:?}"));
        let path = dir.join(format!("{name}.rs.golden"));
        if bless {
            fs::write(&path, &generated).unwrap();
        }
        let expected = fs::read(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        assert!(
            expected == generated.as_bytes(),
            "instrumented code for {name} differs from {}",
            path.display()
        );
        let mapped = marigold_generate_instrumented(src, &opts.options()).unwrap();
        assert!(
            expected == mapped.rust.as_bytes(),
            "mapped instrumented code for {name} differs from {}",
            path.display()
        );
    }
    assert!(!bless, "{BLESSED}");
}

#[test]
fn golden_index_lists_every_program() {
    assert!(!blessing(), "{BLESSED}");
    let expected = fs::read_to_string(fixtures_root().join("index.tsv")).unwrap();
    assert_eq!(expected, index_text());
}

#[test]
fn programs_have_unique_names() {
    let mut names: Vec<_> = PROGRAMS.iter().map(|(n, _, _)| *n).collect();
    names.sort_unstable();
    names.dedup();
    assert_eq!(names.len(), PROGRAMS.len());
}

#[test]
fn every_fixture_file_belongs_to_a_program() {
    assert!(!blessing(), "{BLESSED}");
    let mut root = file_names(&fixtures_root());
    let mut want_root: Vec<String> = CONFIG_DIRS.iter().map(|d| d.to_string()).collect();
    want_root.push("index.tsv".to_string());
    want_root.sort();
    root.sort();
    assert_eq!(root, want_root);
    let want = golden_names();
    for config in CONFIG_DIRS {
        assert_eq!(
            file_names(&fixtures_root().join(config)),
            want,
            "fixture directory {config} lists different programs than PROGRAMS"
        );
    }
}
