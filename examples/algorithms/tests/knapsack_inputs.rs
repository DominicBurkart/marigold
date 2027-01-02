use std::path::Path;
use std::process::Command;

use proptest::prelude::*;

const SOURCE: &str = include_str!("../programs/knapsack.marigold");
const STREAM: &str = "range(0, 10020).fold(empty_row, take_or_skip).map(best).return";

fn best_by_include_or_exclude(items: &[(usize, u32)], capacity: usize) -> u32 {
    let Some((&(weight, value), rest)) = items.split_first() else {
        return 0;
    };
    let skipped = best_by_include_or_exclude(rest, capacity);
    match capacity.checked_sub(weight) {
        Some(left) => skipped.max(value + best_by_include_or_exclude(rest, left)),
        None => skipped,
    }
}

/// The program reads its instance with `include!`, so each instance is compiled:
/// the declarations unchanged, with the stream written as the same iterator fold
/// over one cell per item and capacity.
fn run_program(directory: &Path, items: &[(usize, u32)], capacity: usize) -> u32 {
    let (declarations, stream) = SOURCE.split_once("\nrange(").unwrap();
    assert_eq!(format!("range({}", stream.trim_end()), STREAM);
    let data = directory.join("data/knapsack");
    std::fs::create_dir_all(&data).unwrap();
    std::fs::write(data.join("items.rs"), format!("{items:?}")).unwrap();
    std::fs::write(data.join("capacity.rs"), capacity.to_string()).unwrap();
    let cells = items.len() * (capacity + 1);
    let main = format!(
        "fn main() {{ println!(\"{{}}\", best((0..{cells}).fold(empty_row(), take_or_skip))); }}"
    );
    let source = directory.join("knapsack.rs");
    std::fs::write(&source, format!("{declarations}\n{main}\n")).unwrap();
    let binary = directory.join("knapsack");
    let compiled = Command::new(std::env::var_os("RUSTC").unwrap_or_else(|| "rustc".into()))
        .args(["--edition", "2021", "-A", "warnings", "-o"])
        .arg(&binary)
        .arg(&source)
        .env("CARGO_MANIFEST_DIR", directory)
        .status()
        .unwrap();
    assert!(compiled.success());
    let output = Command::new(&binary).output().unwrap();
    assert!(output.status.success(), "{output:?}");
    String::from_utf8(output.stdout)
        .unwrap()
        .trim()
        .parse()
        .unwrap()
}

proptest! {
    #![proptest_config(ProptestConfig { cases: 24, max_shrink_iters: 64, ..ProptestConfig::default() })]

    #[test]
    fn finds_the_best_subset_value_of_any_instance(
        items in prop::collection::vec((0usize..16, 0u32..100), 1..11),
        capacity in 0usize..48,
    ) {
        let directory = tempfile::tempdir().unwrap();
        prop_assert_eq!(
            run_program(directory.path(), &items, capacity),
            best_by_include_or_exclude(&items, capacity)
        );
    }
}
