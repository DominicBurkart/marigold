use std::fs;
use std::path::Path;

use marigold_grammar::diagnostics::ByteRange;
use marigold_grammar::source_map::{GeneratedProgram, Segment, SegmentKind, SourceMap};

use super::{
    assert_layout, assert_prelude_in_sync, module, names_impl_export, Collection, IMPL_EXPORTS,
    IMPL_IMPORT,
};

const DOUBLE: &str = "fn double(x: i32) -> i32 { x * 2 }\n";

fn collection(programs: &[(&str, &str)]) -> tempfile::TempDir {
    let root = tempfile::tempdir().unwrap();
    fs::create_dir(root.path().join("programs")).unwrap();
    for (file, source) in programs {
        fs::write(root.path().join("programs").join(file), source).unwrap();
    }
    root
}

fn generate(programs: &[(&str, &str)]) -> (String, String) {
    let root = collection(programs);
    let out = tempfile::tempdir().unwrap();
    Collection::new(root.path(), out.path(), "some-collection").generate();
    (
        fs::read_to_string(out.path().join("discovered_programs.rs")).unwrap(),
        fs::read_to_string(out.path().join("discovered_benches.rs")).unwrap(),
    )
}

fn hand_built(rust: &str, kind: SegmentKind) -> GeneratedProgram {
    let segment = Segment::new(
        ByteRange {
            start: 0,
            end: rust.len(),
        },
        ByteRange { start: 0, end: 0 },
        kind,
        0,
        Some("declared".to_string()),
    );
    GeneratedProgram::new(rust.to_string(), SourceMap::new(vec![segment]))
}

fn module_of(program: &GeneratedProgram) -> String {
    module(
        Path::new("hand_built.marigold"),
        "hand_built",
        "programs/hand_built",
        "",
        program,
    )
}

#[test]
fn an_empty_collection_generates_an_empty_bench_list() {
    let (programs, benches) = generate(&[]);
    assert_eq!(programs, "");
    assert_eq!(
        benches,
        "fn bench_discovered_programs(c: &mut Criterion) {\n    \
         let rt = some_collection::runtime();\n}\n"
    );
}

#[test]
fn programs_are_generated_in_name_order_and_other_files_are_ignored() {
    let source = format!("{DOUBLE}range(0, 3).map(double).return\n");
    let (programs, benches) = generate(&[
        ("zeta.marigold", &source),
        ("alpha.marigold", &source),
        ("notes.md", "not a program"),
        ("marigold", "not a program"),
    ]);
    let alpha = programs.find("pub mod alpha {").unwrap();
    let zeta = programs.find("pub mod zeta {").unwrap();
    assert_eq!(alpha, 0);
    assert!(alpha < zeta);
    assert_eq!(programs.matches("pub mod ").count(), 2);
    assert_eq!(
        benches,
        "fn bench_discovered_programs(c: &mut Criterion) {\n    \
         let rt = some_collection::runtime();\n    \
         c.bench_function(\"alpha\", |b| {\n        \
         b.to_async(&rt).iter(some_collection::alpha::run);\n    });\n    \
         c.bench_function(\"zeta\", |b| {\n        \
         b.to_async(&rt).iter(some_collection::zeta::run);\n    });\n}\n"
    );
}

#[test]
fn a_module_holds_the_source_the_instance_directory_and_both_run_functions() {
    let (programs, _) = generate(&[(
        "doubles.marigold",
        &format!("{DOUBLE}range(0, 3).map(double).return\n"),
    )]);
    for expected in [
        "include_str!(concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/programs/doubles.marigold\"));",
        "pub const INSTANCE_DIR: &str = concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/programs/doubles\");",
        "pub fn double(x: i32) -> i32 { x * 2 }",
        "pub async fn run() -> Vec<i32> {",
        "pub async fn run_in(instance_dir: &std::path::Path) -> Vec<i32> {",
        "#[allow(unused_mut, unused_variables, clippy::let_and_return, clippy::clone_on_copy, \
         clippy::manual_swap)]",
    ] {
        assert!(programs.contains(expected), "{expected} is not in {programs}");
    }
    assert_eq!(programs.matches("fn double").count(), 1);
}

#[test]
fn structs_fields_and_enums_are_public() {
    let (programs, _) = generate(&[(
        "tagged.marigold",
        "enum Kind { A, B }\nstruct Tagged { value: i32, kind: Kind }\n\
         fn tag(value: i32) -> Tagged { Tagged { value, kind: Kind::A } }\n\
         range(0, 3).map(tag).return\n",
    )]);
    for expected in [
        "pub enum Kind {",
        "pub struct Tagged {",
        "pub value: i32",
        "pub kind: Kind",
        "pub async fn run() -> Vec<Tagged> {",
    ] {
        assert!(
            programs.contains(expected),
            "{expected} is not in {programs}"
        );
    }
}

#[test]
fn a_program_that_reads_a_file_needs_io_and_reads_from_the_instance_directory() {
    let (programs, benches) = generate(&[(
        "rows.marigold",
        "struct Row { id: u32 }\nfn id(row: Row) -> u32 { row.id }\n\
         read_file(\"rows.csv\", csv, struct=Row).ok_or_panic().map(id).return\n",
    )]);
    assert!(programs.starts_with("#[cfg(feature = \"io\")]\npub mod rows {"));
    assert!(programs.contains("fs::File::open(instance_dir.join(\"rows.csv\"))"));
    assert!(benches.contains("    #[cfg(feature = \"io\")]\n    c.bench_function(\"rows\","));
}

#[test]
fn the_item_type_of_a_filter_map_is_the_type_inside_the_option() {
    let (programs, _) = generate(&[(
        "halves.marigold",
        "fn half(x: i32) -> Option<[i32; 1]> { Some([x / 2]) }\n\
         range(0, 3).filter_map(half).return\n",
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<[i32; 1]> {"));
}

#[test]
fn filter_and_keep_first_n_may_follow_the_typed_stage() {
    let (programs, _) = generate(&[(
        "kept.marigold",
        "fn zero() -> u8 { 0 }\nfn count(total: u8, x: i32) -> u8 { total + 1 }\n\
         fn keep(total: u8) -> bool { true }\n\
         fn order(a: &u8, b: &u8) -> std::cmp::Ordering { a.cmp(b) }\n\
         range(0, 3).fold(zero, count).filter(keep).keep_first_n(1, order).return\n",
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<u8> {"));
}

#[test]
#[should_panic(expected = "broken.marigold: ")]
fn a_program_that_does_not_parse_panics_with_its_path() {
    generate(&[("broken.marigold", "range(0,")]);
}

#[test]
#[should_panic(expected = "a discovered program has exactly one stream that ends in `.return`")]
fn two_returning_streams_panic() {
    generate(&[(
        "two.marigold",
        &format!("{DOUBLE}range(0, 3).map(double).return\nrange(3, 6).map(double).return\n"),
    )]);
}

#[test]
#[should_panic(expected = "a discovered program has exactly one stream that ends in `.return`")]
fn no_returning_stream_panics() {
    generate(&[("none.marigold", DOUBLE)]);
}

#[test]
#[should_panic(
    expected = "the item type of a discovered program is the return type of its last `map`, `fold` or `filter_map` function"
)]
fn a_stream_without_a_typed_stage_panics() {
    generate(&[("untyped.marigold", "range(0, 3).return\n")]);
}

#[test]
#[should_panic(expected = "only `filter` and `keep_first_n` may follow that stage")]
fn a_stage_that_changes_the_item_after_the_typed_stage_panics() {
    generate(&[(
        "pairs.marigold",
        &format!("{DOUBLE}range(0, 3).map(double).combinations(2).return\n"),
    )]);
}

#[test]
#[should_panic(expected = "`double` does not return Option<T>")]
fn a_filter_map_function_that_does_not_return_an_option_panics() {
    generate(&[(
        "not_optional.marigold",
        &format!("{DOUBLE}range(0, 3).filter_map(double).return\n"),
    )]);
}

#[test]
#[should_panic(expected = "no function `missing`")]
fn a_typed_stage_that_names_an_undeclared_function_panics() {
    generate(&[("missing.marigold", "range(0, 3).map(missing).return\n")]);
}

#[test]
#[should_panic(expected = "hand_built.marigold: read_file does not open a file")]
fn a_read_file_that_opens_no_file_panics() {
    module_of(&hand_built("read()", SegmentKind::InputReadFile));
}

#[test]
#[should_panic(expected = "hand_built.marigold: read_file path is not a string literal")]
fn a_read_file_path_that_is_not_a_literal_panics() {
    module_of(&hand_built(
        "fs::File::open(path)",
        SegmentKind::InputReadFile,
    ));
}

#[test]
#[should_panic(expected = "hand_built.marigold: no `fn ` in a declaration")]
fn a_function_declaration_without_its_keyword_panics() {
    module_of(&hand_built("nothing", SegmentKind::Function));
}

#[test]
#[should_panic(expected = "hand_built.marigold: no `struct ` in a declaration")]
fn a_struct_declaration_without_its_keyword_panics() {
    module_of(&hand_built("nothing", SegmentKind::Struct));
}

#[test]
#[should_panic(expected = "hand_built.marigold: no `enum ` in a declaration")]
fn an_enum_declaration_without_its_keyword_panics() {
    module_of(&hand_built("nothing", SegmentKind::Enum));
}

#[test]
fn a_function_that_names_ordering_without_a_path_imports_marigold_impl() {
    let (programs, _) = generate(&[(
        "ordered.marigold",
        &format!(
            "{DOUBLE}fn order(a: &i32, b: &i32) -> Ordering {{ a.cmp(b) }}\n\
             range(0, 3).map(double).keep_first_n(1, order).return\n"
        ),
    )]);
    assert!(programs.contains(&format!(
        "\"/programs/ordered\");\n\n{IMPL_IMPORT}pub fn double"
    )));
}

#[test]
fn a_struct_field_that_names_ordering_without_a_path_imports_marigold_impl() {
    let (programs, _) = generate(&[(
        "compared.marigold",
        "struct Compared { result: Ordering }\n\
         fn compare(x: i32) -> Compared { Compared { result: x.cmp(&1) } }\n\
         range(0, 3).map(compare).return\n",
    )]);
    assert_eq!(programs.matches(IMPL_IMPORT).count(), 1);
}

#[test]
fn a_program_that_qualifies_its_names_does_not_import_marigold_impl() {
    let (programs, _) = generate(&[(
        "qualified.marigold",
        &format!(
            "struct Row {{ id: u32 }}\nenum Kind {{ A, B }}\n{DOUBLE}\
             fn order(a: &i32, b: &i32) -> std::cmp::Ordering {{ a.cmp(b) }}\n\
             range(0, 3).map(double).keep_first_n(1, order).return\n"
        ),
    )]);
    assert!(!programs.contains("unused_imports"));
}

#[test]
fn only_a_name_without_a_path_or_receiver_counts() {
    assert!(names_impl_export("fn f() -> Ordering {"));
    assert!(names_impl_export("Ordering"));
    assert!(names_impl_export("let x = 0..Ordering::Less as i32;"));
    assert!(names_impl_export("futures::future::ready(1)"));
    assert!(!names_impl_export("fn f() -> std::cmp::Ordering {"));
    assert!(!names_impl_export("std::cmp :: Ordering"));
    assert!(!names_impl_export("items.permutations(2)"));
    assert!(!names_impl_export("fn ordering(my_Ordering: Orderings) {}"));
    assert!(!names_impl_export(""));
}

#[test]
fn the_export_list_is_the_public_names_of_marigold_impl() {
    let lib = Path::new(env!("CARGO_MANIFEST_DIR")).join("../../marigold-impl/src/lib.rs");
    let exported: std::collections::BTreeSet<String> = fs::read_to_string(lib)
        .unwrap()
        .lines()
        .filter_map(|line| {
            line.strip_prefix("pub use ")
                .or_else(|| line.strip_prefix("pub mod "))
        })
        .map(|item| {
            let path = item.trim_end_matches([';', '{', ' ']);
            path.rsplit("::").next().unwrap().to_string()
        })
        .collect();
    let listed: std::collections::BTreeSet<String> =
        IMPL_EXPORTS.iter().map(|name| name.to_string()).collect();
    assert_eq!(listed, exported);
}

const ROW: &str = "struct Row { id: u32 }\nfn keep(row: Row) -> bool { true }\n\
                   fn order(a: &Row, b: &Row) -> std::cmp::Ordering { a.id.cmp(&b.id) }\n";

#[test]
fn the_item_type_of_an_unwrapped_read_file_is_its_struct() {
    let (programs, _) = generate(&[(
        "rows.marigold",
        &format!("{ROW}read_file(\"rows.csv\", csv, struct=Row).ok_or_panic().return\n"),
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<Row> {"));
    assert!(programs.contains("pub async fn run_in(instance_dir: &std::path::Path) -> Vec<Row> {"));
}

#[test]
fn ok_filter_and_keep_first_n_may_follow_read_file() {
    let (programs, _) = generate(&[(
        "rows.marigold",
        &format!(
            "{ROW}read_file(\"struct=Wrong.csv\", csv, struct = Row, infer_compression=false)\
             .ok().filter(keep).keep_first_n(2, order).return\n"
        ),
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<Row> {"));
}

#[test]
#[should_panic(expected = "followed by `ok` or `ok_or_panic`")]
fn a_read_file_stream_that_keeps_its_results_panics() {
    generate(&[(
        "results.marigold",
        &format!("{ROW}read_file(\"rows.csv\", csv, struct=Row).return\n"),
    )]);
}

#[test]
#[should_panic(expected = "To any other stream, add a `map` whose function returns the item type")]
fn an_ok_after_a_typed_stage_panics() {
    generate(&[(
        "mapped.marigold",
        "struct Row { id: u32 }\nfn checked(row: Row) -> Result<u32, u32> { Ok(row.id) }\n\
         read_file(\"rows.csv\", csv, struct=Row).ok_or_panic().map(checked).ok().return\n",
    )]);
}

#[test]
#[should_panic(expected = "To any other stream, add a `map` whose function returns the item type")]
fn a_stream_of_a_range_alone_says_what_to_add() {
    generate(&[("untyped.marigold", "range(0, 3).return\n")]);
}

const READS_ROWS: &str = "struct Row { id: u32 }\n\
                          read_file(\"rows.csv\", csv, struct=Row).ok_or_panic().return\n";

#[test]
fn a_collection_without_pointers_watches_its_programs_and_build_script() {
    let root = collection(&[("rows.marigold", READS_ROWS)]);
    let generated = Collection::new(root.path(), "unused", "some_collection").build();
    assert_eq!(generated.watched, ["programs", "build.rs"]);
}

#[test]
fn an_instance_pointer_names_the_instance_directory_and_is_watched() {
    let root = collection(&[
        ("first.marigold", READS_ROWS),
        ("first.instance", "shared/rows\n"),
        ("second.marigold", READS_ROWS),
        ("second.instance", "  shared/rows  "),
        ("third.marigold", READS_ROWS),
    ]);
    fs::create_dir_all(root.path().join("shared/rows")).unwrap();
    let generated = Collection::new(root.path(), "unused", "some_collection").build();
    assert_eq!(
        generated
            .modules
            .matches(
                "pub const INSTANCE_DIR: &str = \
                 concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/shared/rows\");"
            )
            .count(),
        2
    );
    assert!(generated.modules.contains(
        "pub const INSTANCE_DIR: &str = concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/programs/third\");"
    ));
    assert!(generated.modules.contains(
        "include_str!(concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/programs/first.marigold\"));"
    ));
    assert_eq!(
        generated.watched,
        ["programs", "build.rs", "shared/rows", "shared/rows"]
    );
}

#[test]
#[should_panic(expected = "`programs/rows/` exists too")]
fn an_instance_pointer_beside_an_instance_directory_panics() {
    let root = collection(&[
        ("rows.marigold", READS_ROWS),
        ("rows.instance", "shared/rows"),
    ]);
    fs::create_dir_all(root.path().join("shared/rows")).unwrap();
    fs::create_dir(root.path().join("programs/rows")).unwrap();
    Collection::new(root.path(), "unused", "some_collection").build();
}

#[test]
#[should_panic(expected = "`shared/missing` is not a directory relative to the crate root")]
fn an_instance_pointer_to_a_missing_directory_panics() {
    let root = collection(&[
        ("rows.marigold", READS_ROWS),
        ("rows.instance", "shared/missing"),
    ]);
    Collection::new(root.path(), "unused", "some_collection").build();
}

#[test]
#[should_panic(expected = "`` is not a directory relative to the crate root")]
fn an_empty_instance_pointer_panics() {
    let root = collection(&[("rows.marigold", READS_ROWS), ("rows.instance", "\n")]);
    Collection::new(root.path(), "unused", "some_collection").build();
}

#[test]
#[should_panic(expected = "is not a directory relative to the crate root")]
fn an_absolute_instance_pointer_panics() {
    let root = collection(&[("rows.marigold", READS_ROWS)]);
    let elsewhere = tempfile::tempdir().unwrap();
    fs::write(
        root.path().join("programs/rows.instance"),
        elsewhere.path().to_str().unwrap(),
    )
    .unwrap();
    Collection::new(root.path(), "unused", "some_collection").build();
}

const PRELUDE: &str = "struct Row {\n    id: u32,\n}\n\nenum Kind { A, B }\n\n\
                       fn mix(x: u64) -> u64 {\n    x ^ (x >> 33)\n}\n";

fn with_prelude(programs: &[(&str, &str)]) -> tempfile::TempDir {
    let root = collection(programs);
    fs::create_dir(root.path().join("shared")).unwrap();
    fs::write(root.path().join("shared/prelude.marigold"), PRELUDE).unwrap();
    root
}

#[test]
fn a_collection_without_a_prelude_is_in_sync() {
    let root = collection(&[("doubles.marigold", DOUBLE)]);
    assert_prelude_in_sync(root.path());
}

#[test]
fn programs_that_repeat_or_do_not_use_the_prelude_are_in_sync() {
    let root = with_prelude(&[
        (
            "all.marigold",
            &format!("fn own(x: u64) -> u64 {{ x }}\n{PRELUDE}range(0, 3).return\n"),
        ),
        (
            "moved.marigold",
            "  fn mix(x: u64) -> u64 {\n    x ^ (x >> 33)\n}  \n\nrange(0, 3).return\n\
             enum Kind { A, B }\n",
        ),
        ("none.marigold", &format!("{DOUBLE}range(0, 3).return\n")),
        ("notes.md", "fn mix() differs here and is not a program"),
    ]);
    assert_prelude_in_sync(root.path());
}

#[test]
#[should_panic(
    expected = "these declarations differ from the ones in shared/prelude.marigold: `mix` in "
)]
fn a_function_that_differs_from_the_prelude_panics() {
    let root = with_prelude(&[(
        "drifted.marigold",
        "fn mix(x: u64) -> u64 {\n    x ^ (x >> 31)\n}\nrange(0, 3).return\n",
    )]);
    assert_prelude_in_sync(root.path());
}

#[test]
#[should_panic(expected = "`mix` in ")]
fn whitespace_inside_a_declaration_matters() {
    let root = with_prelude(&[(
        "spaced.marigold",
        "fn mix(x: u64) -> u64 {\n  x ^ (x >> 33)\n}\nrange(0, 3).return\n",
    )]);
    assert_prelude_in_sync(root.path());
}

#[test]
#[should_panic(expected = "`Row` in ")]
fn a_prelude_name_reused_for_another_declaration_panics() {
    let root = with_prelude(&[(
        "reused.marigold",
        "fn Row(x: u64) -> u64 { x }\nrange(0, 3).return\n",
    )]);
    assert_prelude_in_sync(root.path());
}

#[test]
fn every_drifted_declaration_is_named_with_its_file() {
    let root = with_prelude(&[
        (
            "first.marigold",
            "struct Row { id: u64 }\nenum Kind { A }\n",
        ),
        ("second.marigold", "enum Kind { B, A }\n"),
    ]);
    let path = root.path().to_path_buf();
    let panic = std::panic::catch_unwind(|| assert_prelude_in_sync(path)).unwrap_err();
    let message = panic.downcast_ref::<String>().unwrap();
    assert_eq!(message.matches("first.marigold").count(), 2);
    assert_eq!(message.matches("second.marigold").count(), 1);
    assert_eq!(message.matches("`Kind` in ").count(), 2);
    assert_eq!(message.matches("`Row` in ").count(), 1);
}

#[test]
#[should_panic(expected = "prelude.marigold: ")]
fn a_prelude_that_does_not_parse_panics_with_its_path() {
    let root = collection(&[]);
    fs::create_dir(root.path().join("shared")).unwrap();
    fs::write(root.path().join("shared/prelude.marigold"), "fn mix(").unwrap();
    assert_prelude_in_sync(root.path());
}

const README: &str = "# Some collection\n\n\
    | No. | Name   | Program  |\n| --: | ------ | -------- |\n\
    |   1 | First  | `first`  |\n|   2 | Second | `second` |\n\n\
    | File                       | Holds       |\n| -------------------------- | ----------- |\n\
    | `programs/<name>.marigold` | the program |\n| `tests/<name>.rs`          | its tests   |\n\
    | `docs/<name>.md`           | its `docs`  |\n";

fn laid_out(programs: &[&str]) -> tempfile::TempDir {
    let root = collection(&[]);
    fs::write(root.path().join("README.md"), README).unwrap();
    fs::create_dir(root.path().join("tests")).unwrap();
    fs::create_dir(root.path().join("docs")).unwrap();
    for name in programs {
        fs::write(
            root.path().join(format!("programs/{name}.marigold")),
            READS_ROWS,
        )
        .unwrap();
        fs::write(
            root.path().join(format!("tests/{name}.rs")),
            "#[test]\nfn runs() {}\n",
        )
        .unwrap();
        fs::write(root.path().join(format!("docs/{name}.md")), "").unwrap();
    }
    root
}

fn layout_problems(root: &Path, expected_members: usize) -> String {
    let path = root.to_path_buf();
    let panic = std::panic::catch_unwind(|| assert_layout(path, expected_members)).unwrap_err();
    panic.downcast_ref::<String>().unwrap().clone()
}

#[test]
fn other_files_and_instance_directories_do_not_break_the_layout() {
    let root = laid_out(&["first", "second"]);
    fs::create_dir(root.path().join("programs/second")).unwrap();
    fs::write(root.path().join("programs/notes.txt"), "").unwrap();
    assert_layout(root.path(), 2);
}

#[test]
fn the_karp_collection_has_the_layout() {
    assert_layout(
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../karp_np_complete"),
        21,
    );
}

#[test]
fn a_program_may_have_an_instance_pointer_in_place_of_its_directory() {
    let root = laid_out(&["first", "second"]);
    fs::create_dir_all(root.path().join("shared/rows")).unwrap();
    fs::write(root.path().join("programs/first.instance"), "shared/rows\n").unwrap();
    fs::write(
        root.path().join("programs/second.instance"),
        "shared/rows\n",
    )
    .unwrap();
    assert_layout(root.path(), 2);
}

#[test]
#[should_panic(expected = "the README lists 2 programs, not 21")]
fn a_readme_with_another_number_of_members_panics() {
    let root = laid_out(&["first"]);
    assert_layout(root.path(), 21);
}

#[test]
#[should_panic(expected = "there is no program in programs/")]
fn a_collection_without_programs_panics() {
    let root = laid_out(&[]);
    assert_layout(root.path(), 2);
}

#[test]
#[should_panic(expected = "third is not in the README table")]
fn a_program_that_the_readme_does_not_list_panics() {
    let root = laid_out(&["first", "third"]);
    assert_layout(root.path(), 2);
}

#[test]
#[should_panic(expected = "the README lists second, which has no program")]
fn a_listed_member_without_a_program_panics() {
    let root = laid_out(&["first"]);
    assert_layout(root.path(), 2);
}

#[test]
fn a_test_file_without_a_test_is_a_problem() {
    let root = laid_out(&["first", "second"]);
    let tests = root.path().join("tests/first.rs");
    for source in [
        "",
        "#![cfg(feature = \"io\")]\n",
        "// #[test]\nfn helper() {}\n",
    ] {
        fs::write(&tests, source).unwrap();
        assert!(layout_problems(root.path(), 2).contains("tests/first.rs has no test"));
    }
    fs::write(&tests, "proptest! {\n    #[test]\n}\n").unwrap();
    assert_layout(root.path(), 2);
}

#[test]
#[should_panic(expected = "tests/first.rs is missing")]
fn a_program_without_a_test_file_panics() {
    let root = laid_out(&["first"]);
    fs::remove_file(root.path().join("tests/first.rs")).unwrap();
    assert_layout(root.path(), 2);
}

#[test]
#[should_panic(expected = "docs/first.md is missing")]
fn a_program_without_documentation_panics() {
    let root = laid_out(&["first"]);
    fs::remove_file(root.path().join("docs/first.md")).unwrap();
    assert_layout(root.path(), 2);
}

#[test]
#[should_panic(expected = "programs/second.instance has no program")]
fn an_instance_pointer_without_a_program_panics() {
    let root = laid_out(&["first"]);
    fs::create_dir_all(root.path().join("shared/rows")).unwrap();
    fs::write(root.path().join("programs/second.instance"), "shared/rows").unwrap();
    assert_layout(root.path(), 2);
}

#[test]
#[should_panic(expected = "programs/first.instance and programs/first/ both exist")]
fn a_layout_with_a_pointer_beside_an_instance_directory_panics() {
    let root = laid_out(&["first"]);
    fs::create_dir_all(root.path().join("shared/rows")).unwrap();
    fs::create_dir(root.path().join("programs/first")).unwrap();
    fs::write(root.path().join("programs/first.instance"), "shared/rows").unwrap();
    assert_layout(root.path(), 2);
}

#[test]
fn a_pointer_that_names_no_directory_of_the_crate_is_a_problem() {
    let root = laid_out(&["first"]);
    let pointer = root.path().join("programs/first.instance");
    let elsewhere = tempfile::tempdir().unwrap();
    for target in ["", "shared/missing", elsewhere.path().to_str().unwrap()] {
        fs::write(&pointer, target).unwrap();
        assert!(layout_problems(root.path(), 2).contains(
            "programs/first.instance does not name a directory relative to the crate root"
        ));
    }
}

#[test]
fn every_layout_problem_is_reported_at_once() {
    let root = laid_out(&["first", "third"]);
    fs::remove_file(root.path().join("docs/third.md")).unwrap();
    let problems = layout_problems(root.path(), 3);
    for expected in [
        "the README lists 2 programs, not 3",
        "third is not in the README table",
        "docs/third.md is missing",
    ] {
        assert!(
            problems.contains(expected),
            "{expected} is not in {problems}"
        );
    }
    assert!(!problems.contains("first"));
}

#[test]
#[should_panic(expected = "the README lists 1 programs, not 2")]
fn a_program_listed_twice_counts_once() {
    let root = laid_out(&["first"]);
    let twice = README.replace("`second`", "`first` ");
    fs::write(root.path().join("README.md"), twice).unwrap();
    assert_layout(root.path(), 2);
}

const SORTED: &str = "fn sorted(order: [i32; 3]) -> bool { order[0] < order[1] }\n\
                      fn order(a: &[i32; 3], b: &[i32; 3]) -> std::cmp::Ordering { a.cmp(b) }\n";

#[test]
fn the_item_type_of_a_stream_typed_only_by_a_filter_is_the_parameter_of_its_function() {
    let (programs, _) = generate(&[(
        "sorted.marigold",
        &format!("{SORTED}range(0, 3).permutations(3).filter(sorted).return\n"),
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<[i32; 3]> {"));
}

#[test]
fn keep_first_n_may_follow_the_filter_that_types_a_stream() {
    let (programs, _) = generate(&[(
        "kept.marigold",
        &format!(
            "{SORTED}fn any(order: [i64; 3]) -> bool {{ true }}\n\
             range(0, 3).combinations(3).filter(any).filter( sorted ).keep_first_n(1, order).return\n"
        ),
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<[i32; 3]> {"));
}

#[test]
fn a_typed_stage_before_a_filter_still_gives_the_item_type() {
    let (programs, _) = generate(&[(
        "mapped.marigold",
        &format!(
            "{SORTED}fn widen(x: i32) -> std::primitive::i64 {{ x as i64 }}\n\
             fn keep(x: i64) -> bool {{ true }}\n\
             range(0, 3).map(widen).filter(keep).return\n"
        ),
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<std::primitive::i64> {"));
}

#[test]
#[should_panic(expected = "To any other stream, add a `map` whose function returns the item type")]
fn permutations_followed_only_by_keep_first_n_panic() {
    generate(&[(
        "unfiltered.marigold",
        &format!("{SORTED}range(0, 3).permutations(3).keep_first_n(1, order).return\n"),
    )]);
}

#[test]
#[should_panic(expected = "To any other stream, add a `map` whose function returns the item type")]
fn a_filter_before_an_ok_on_a_range_does_not_type_the_stream() {
    generate(&[(
        "results.marigold",
        "fn keep(result: Result<i32, i32>) -> bool { true }\n\
         range(0, 3).filter(keep).ok().return\n",
    )]);
}

#[test]
fn a_filter_before_an_ok_on_read_file_leaves_the_struct_as_item_type() {
    let (programs, _) = generate(&[(
        "rows.marigold",
        "struct Row { n: u32 }\nfn keep(row: Result<Row, i32>) -> bool { true }\n\
         read_file(\"rows.csv\", csv, struct=Row).filter(keep).ok_or_panic().return\n",
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<Row> {"));
}

#[test]
fn a_filter_types_a_read_file_stream_that_keeps_its_results() {
    let (programs, _) = generate(&[(
        "kept.marigold",
        "struct Row { n: u32 }\nfn keep(row: Result<Row, MarigoldError>) -> bool { true }\n\
         read_file(\"rows.csv\", csv, struct=Row).filter(keep).return\n",
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<Result<Row, MarigoldError>> {"));
}

#[test]
fn a_filter_after_an_ok_types_a_mapped_stream() {
    let (programs, _) = generate(&[(
        "checked.marigold",
        "fn check(x: i32) -> Result<i64, i32> { Ok(x as i64) }\nfn keep(x: i64) -> bool { true }\n\
         range(0, 3).map(check).ok_or_panic().filter(keep).return\n",
    )]);
    assert!(programs.contains("pub async fn run() -> Vec<i64> {"));
}

#[test]
fn modules_and_benches_are_in_order_of_program_name() {
    let names: Vec<String> = (0..26).map(|i| format!("p_{:02}", i * 7 % 26)).collect();
    let files: Vec<String> = names
        .iter()
        .map(|name| format!("{name}.marigold"))
        .collect();
    let sources: Vec<(&str, &str)> = files
        .iter()
        .map(|file| {
            (
                file.as_str(),
                "fn same(x: i32) -> i32 { x }\nrange(0, 3).map(same).return\n",
            )
        })
        .collect();
    let (programs, benches) = generate(&sources);
    let mut in_order = names.clone();
    in_order.sort();
    for generated in [&programs, &benches] {
        let positions: Vec<usize> = in_order
            .iter()
            .map(|name| generated.find(name.as_str()).unwrap())
            .collect();
        assert!(positions.is_sorted());
    }
}

#[test]
#[should_panic(
    expected = "`nothing` takes no parameter, so its `filter` does not give an item type"
)]
fn a_filter_function_without_a_parameter_panics() {
    generate(&[(
        "nothing.marigold",
        "fn nothing() -> bool { true }\nrange(0, 3).filter(nothing).return\n",
    )]);
}
