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
            src.replace('\r', "\\r").replace('\n', "\\n")
        ));
    }
    out
}

fn blessing() -> bool {
    std::env::var_os("MARIGOLD_BLESS_GOLDEN").is_some()
}

#[test]
fn instrumented_code_matches_golden_fixtures_byte_for_byte() {
    let dir = fixtures_root().join(config_dir());
    let bless = blessing();
    if bless {
        fs::create_dir_all(&dir).unwrap();
        fs::write(fixtures_root().join("index.tsv"), index_text()).unwrap();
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
}

#[test]
fn golden_index_lists_every_program() {
    if blessing() {
        return;
    }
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
    if blessing() {
        return;
    }
    let dir = fixtures_root().join(config_dir());
    let mut on_disk: Vec<String> = fs::read_dir(&dir)
        .unwrap()
        .map(|e| e.unwrap().file_name().into_string().unwrap())
        .collect();
    on_disk.sort();
    let mut want: Vec<String> = PROGRAMS
        .iter()
        .map(|(n, _, _)| format!("{n}.rs.golden"))
        .collect();
    want.sort();
    assert_eq!(on_disk, want);
}
