use std::collections::BTreeSet;
use std::fs;
use std::path::Path;

fn listed_programs(root: &Path) -> BTreeSet<String> {
    fs::read_to_string(root.join("README.md"))
        .unwrap()
        .lines()
        .filter(|line| line.starts_with('|'))
        .filter_map(|line| line.split('`').nth(1).map(str::to_string))
        .filter(|name| !name.contains(['/', '<']))
        .collect()
}

fn programs(root: &Path) -> BTreeSet<String> {
    fs::read_dir(root.join("programs"))
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().and_then(|e| e.to_str()) == Some("marigold"))
        .map(|path| path.file_stem().unwrap().to_str().unwrap().to_string())
        .collect()
}

fn contains_a_test(source: &str) -> bool {
    source.lines().any(|line| line.trim() == "#[test]")
}

#[test]
fn contains_a_test_needs_a_test_attribute() {
    assert!(!contains_a_test(""));
    assert!(!contains_a_test("#![cfg(feature = \"io\")]\n"));
    assert!(!contains_a_test("// #[test]\nfn helper() {}\n"));
    assert!(contains_a_test("#[test]\nfn runs() {}\n"));
    assert!(contains_a_test("proptest! {\n    #[test]\n}\n"));
}

#[test]
fn readme_lists_karps_twenty_one_problems() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    assert_eq!(listed_programs(root).len(), 21);
}

#[test]
fn every_program_is_listed_tested_and_documented() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let listed = listed_programs(root);
    let programs = programs(root);
    assert!(!programs.is_empty());
    for name in programs {
        assert!(listed.contains(&name), "{name} is not in the README table");
        for file in [format!("tests/{name}.rs"), format!("docs/{name}.md")] {
            assert!(root.join(&file).is_file(), "{file} is missing");
        }
        let tests = fs::read_to_string(root.join(format!("tests/{name}.rs"))).unwrap();
        assert!(contains_a_test(&tests), "tests/{name}.rs has no test");
    }
}
