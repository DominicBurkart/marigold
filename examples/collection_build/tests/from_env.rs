use std::fs;

use collection_build::Collection;

#[test]
fn from_env_reads_the_variables_cargo_gives_a_build_script() {
    let out = tempfile::tempdir().unwrap();
    let root = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/fixture_collection");
    std::env::set_var("CARGO_MANIFEST_DIR", root);
    std::env::set_var("OUT_DIR", out.path());
    std::env::set_var("CARGO_PKG_NAME", "collection-build-fixture");

    let collection = Collection::from_env();
    assert_eq!(
        collection,
        Collection::new(root, out.path(), "collection_build_fixture")
    );
    collection.generate();

    let benches = fs::read_to_string(out.path().join("discovered_benches.rs")).unwrap();
    assert!(benches.contains("let rt = collection_build_fixture::runtime();"));
    assert!(out.path().join("discovered_programs.rs").is_file());
}
