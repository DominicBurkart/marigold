use std::fs;
use std::path::{Path, PathBuf};

use collection_build::Collection;

fn fixture() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixture_collection")
}

fn generated(file: &str) -> String {
    let out = tempfile::tempdir().unwrap();
    Collection::new(fixture(), out.path(), "collection_build_fixture").generate();
    fs::read_to_string(out.path().join(file)).unwrap()
}

fn grammar_variant() -> &'static str {
    let probe = "struct S { a: i32 }\nfn f(x: i32) -> i32 { x }\nrange(0, 1).map(f).return";
    let rust = marigold_grammar::marigold_generate(probe).unwrap().rust;
    match (rust.contains("serde"), rust.contains("buffered")) {
        (false, false) => "plain",
        (true, false) => "io",
        (false, true) => "async",
        (true, true) => "io_async",
    }
}

fn check(file: &str) {
    let golden = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests/golden")
        .join(grammar_variant())
        .join(format!("{file}.txt"));
    let actual = generated(file);
    if std::env::var_os("COLLECTION_BUILD_BLESS").is_some() {
        fs::create_dir_all(golden.parent().unwrap()).unwrap();
        fs::write(&golden, &actual).unwrap();
    }
    let expected =
        fs::read_to_string(&golden).unwrap_or_else(|e| panic!("{}: {e}", golden.display()));
    assert_eq!(
        actual,
        expected,
        "{} changed; if that is intended, run the test again with COLLECTION_BUILD_BLESS=1 for \
         each of: no features, `io`, and `-p marigold --features marigold/tokio` with and \
         without `io`",
        golden.display()
    );
}

#[test]
fn the_generated_modules_of_the_fixture_are_the_golden_text() {
    check("discovered_programs.rs");
}

#[test]
fn the_generated_bench_list_of_the_fixture_is_the_golden_text() {
    check("discovered_benches.rs");
}
