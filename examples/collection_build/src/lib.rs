//! Build helper shared by Marigold's example collections.
//!
//! A collection is a crate with a `programs/` directory of standalone
//! `.marigold` files. Its `build.rs` is one call:
//!
//! ```no_run
//! collection_build::Collection::from_env().generate();
//! ```
//!
//! [`Collection::generate`] writes two files to the out directory:
//!
//! - `discovered_programs.rs`: one module per program, with the program's
//!   `struct`s, `enum`s and `fn`s as public items, `run()`, `run_in(dir)`,
//!   `SOURCE` and `INSTANCE_DIR`.
//! - `discovered_benches.rs`: `bench_discovered_programs`, one Criterion
//!   benchmark per program.
//!
//! The collection includes the first from `src/lib.rs` and the second from its
//! bench file, and provides `runtime()` for the benches.
//!
//! [`assert_layout`] and [`assert_prelude_in_sync`] are checks for the
//! collection's `tests/layout.rs`.

use std::collections::BTreeSet;
use std::env;
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};

use marigold_grammar::source_map::{GeneratedProgram, Segment, SegmentKind};

const IO_ONLY: &str = "#[cfg(feature = \"io\")]";
const RUN_LINTS: &str = "unused_mut, unused_variables, clippy::let_and_return, \
                         clippy::clone_on_copy, clippy::manual_swap";
const IMPL_IMPORT: &str = "#[allow(unused_imports)]\nuse ::marigold::marigold_impl::*;\n\n";
const IMPL_EXPORTS: &[&str] = &[
    "AsyncWriteExt",
    "CollectAndAppliable",
    "Combinable",
    "KeepFirstN",
    "Marifold",
    "Ordering",
    "Permutable",
    "StreamExt",
    "TokioAsyncReadCompatExt",
    "TokioAsyncWriteCompatExt",
    "arrayvec",
    "async_compression",
    "blocking_fs",
    "collect_and_apply",
    "combinations",
    "csv_async",
    "flate2",
    "futures",
    "gen_nested_iter_yield",
    "genawaiter",
    "keep_first_n",
    "marifold",
    "multi_consumer_stream",
    "num_cpus",
    "once_cell",
    "permutations",
    "run_stream",
    "serde",
    "telemetry",
    "tokio",
    "tokio_util",
    "writer",
];

/// One example collection: the crate directory that holds `programs/`, the
/// directory generated code is written to, and the crate's name.
///
/// ```
/// use collection_build::Collection;
///
/// let root = tempfile::tempdir().unwrap();
/// let out = tempfile::tempdir().unwrap();
/// std::fs::create_dir(root.path().join("programs")).unwrap();
/// std::fs::write(
///     root.path().join("programs/doubles.marigold"),
///     "fn double(x: i32) -> i32 { x * 2 }\nrange(0, 3).map(double).return\n",
/// )
/// .unwrap();
///
/// Collection::new(root.path(), out.path(), "my_collection").generate();
///
/// let programs = std::fs::read_to_string(out.path().join("discovered_programs.rs")).unwrap();
/// assert!(programs.starts_with("pub mod doubles {"));
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Collection {
    root: PathBuf,
    out: PathBuf,
    crate_name: String,
}

impl Collection {
    /// A collection rooted at `root`, generating into `out`, for the crate
    /// `crate_name`. A `-` in the name becomes `_`, as in the crate's Rust
    /// path.
    ///
    /// ```
    /// use collection_build::Collection;
    ///
    /// let a = Collection::new("crate_dir", "out_dir", "my-collection");
    /// let b = Collection::new("crate_dir", "out_dir", "my_collection");
    /// assert_eq!(a, b);
    /// ```
    pub fn new(
        root: impl Into<PathBuf>,
        out: impl Into<PathBuf>,
        crate_name: impl Into<String>,
    ) -> Collection {
        Collection {
            root: root.into(),
            out: out.into(),
            crate_name: crate_name.into().replace('-', "_"),
        }
    }

    /// The collection a build script is running for, from `CARGO_MANIFEST_DIR`,
    /// `OUT_DIR` and `CARGO_PKG_NAME`.
    ///
    /// # Panics
    ///
    /// If one of the three variables is not set, which is the case outside a
    /// build script.
    ///
    /// ```
    /// use collection_build::Collection;
    ///
    /// std::env::set_var("CARGO_MANIFEST_DIR", "crate_dir");
    /// std::env::set_var("OUT_DIR", "out_dir");
    /// std::env::set_var("CARGO_PKG_NAME", "my_collection");
    /// assert_eq!(
    ///     Collection::from_env(),
    ///     Collection::new("crate_dir", "out_dir", "my_collection")
    /// );
    /// ```
    pub fn from_env() -> Collection {
        Collection::new(
            env::var("CARGO_MANIFEST_DIR").unwrap(),
            env::var("OUT_DIR").unwrap(),
            env::var("CARGO_PKG_NAME").unwrap(),
        )
    }

    /// Find every `programs/*.marigold`, write `discovered_programs.rs` and
    /// `discovered_benches.rs` to the out directory, and tell Cargo to run the
    /// build script again when `programs` or `build.rs` changes.
    ///
    /// A program that uses `read_file` is generated behind
    /// `#[cfg(feature = "io")]`, and its paths are relative to its instance
    /// directory, `programs/<name>/`.
    ///
    /// Programs that read the same data share one instance directory: a
    /// one-line file `programs/<name>.instance` names a directory relative to
    /// the crate root, such as `shared/auction`, and that directory is the
    /// program's `INSTANCE_DIR` in place of `programs/<name>/`. Cargo is told
    /// to run the build script again when it changes.
    ///
    /// Inside a Marigold program the names `marigold_impl` exports, such as
    /// `Ordering`, are in scope. A module whose functions or struct fields
    /// use one of them without a path imports `marigold_impl::*`, so a
    /// program that passes `marigold check` also compiles here.
    ///
    /// # Panics
    ///
    /// If a program does not parse, does not have exactly one stream that ends
    /// in `.return`, or has a stream whose item type cannot be read from it.
    /// The item type is the return type of the last `map`, `fold` or
    /// `filter_map` function, after which only `filter` and `keep_first_n` may
    /// follow. A stream that is `read_file(..., struct=T)` followed by `ok` or
    /// `ok_or_panic`, with only `filter` and `keep_first_n` before or after
    /// it, has item type `T`. Any other stream has the parameter type of
    /// its last `filter` function, which takes the item by value: that types
    /// `range(0, 8).permutations(8).filter(f)`.
    ///
    /// The helper cannot type, and panics on:
    ///
    /// - a stream of a `range` alone, or of `permutations`,
    ///   `permutations_with_replacement` or `combinations` followed by no
    ///   `filter`, `map`, `fold` or `filter_map`, as in
    ///   `range(0, 8).permutations(8).keep_first_n(1, f)`;
    /// - `read_file` with neither an `ok` or `ok_or_panic` nor a `filter` after
    ///   it;
    /// - `ok` or `ok_or_panic` after a `map`, `fold` or `filter_map`, or after
    ///   a `filter` on a source other than `read_file`, unless a `filter`
    ///   comes after the `ok` or `ok_or_panic`;
    /// - a stream read from a stream variable or `select_all` with no
    ///   `filter`, `map`, `fold` or `filter_map` after it.
    ///
    /// To each of these, add a `map` whose function returns the item type.
    ///
    /// If a program has both `programs/<name>.instance` and `programs/<name>/`,
    /// or its `.instance` file does not name a directory relative to the crate
    /// root.
    ///
    /// ```
    /// use collection_build::Collection;
    ///
    /// let root = tempfile::tempdir().unwrap();
    /// let out = tempfile::tempdir().unwrap();
    /// std::fs::create_dir(root.path().join("programs")).unwrap();
    /// std::fs::write(
    ///     root.path().join("programs/doubles.marigold"),
    ///     "fn double(x: i32) -> i32 { x * 2 }\nrange(0, 3).map(double).return\n",
    /// )
    /// .unwrap();
    ///
    /// Collection::new(root.path(), out.path(), "my_collection").generate();
    ///
    /// let programs = std::fs::read_to_string(out.path().join("discovered_programs.rs")).unwrap();
    /// assert!(programs.contains("pub fn double(x: i32) -> i32"));
    /// assert!(programs.contains("pub async fn run() -> Vec<i32>"));
    /// let benches = std::fs::read_to_string(out.path().join("discovered_benches.rs")).unwrap();
    /// assert!(benches.contains("b.to_async(&rt).iter(my_collection::doubles::run);"));
    /// ```
    pub fn generate(&self) {
        let generated = self.build();
        for path in &generated.watched {
            println!("cargo:rerun-if-changed={path}");
        }
        fs::write(self.out.join("discovered_programs.rs"), generated.modules).unwrap();
        fs::write(self.out.join("discovered_benches.rs"), generated.benches).unwrap();
    }

    fn build(&self) -> Generated {
        let crate_name = &self.crate_name;
        let mut watched = vec!["programs".to_string(), "build.rs".to_string()];

        let mut modules = String::new();
        let mut benches = format!(
            "fn bench_discovered_programs(c: &mut Criterion) {{\n    let rt = {crate_name}::runtime();\n"
        );
        for path in files(&self.root, "marigold") {
            let name = path.file_stem().unwrap().to_str().unwrap().to_string();
            let source = fs::read_to_string(&path).unwrap();
            let program = marigold_grammar::marigold_generate(&source)
                .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
            if reads_files(&program) {
                writeln!(modules, "{IO_ONLY}").unwrap();
                writeln!(benches, "    {IO_ONLY}").unwrap();
            }
            let instance = match shared_instance(&self.root, &name) {
                Some(shared) => {
                    watched.push(shared.clone());
                    shared
                }
                None => format!("programs/{name}"),
            };
            modules.push_str(&module(&path, &name, &instance, &source, &program));
            writeln!(
                benches,
                "    c.bench_function({name:?}, |b| {{\n        \
                 b.to_async(&rt).iter({crate_name}::{name}::run);\n    }});"
            )
            .unwrap();
        }
        benches.push_str("}\n");
        Generated {
            modules,
            benches,
            watched,
        }
    }
}

/// Check that the declarations a collection's programs share have not
/// drifted apart.
///
/// Marigold has no import, so each program is a complete file and repeats the
/// `struct`s, `enum`s and `fn`s it shares with others. A collection may keep
/// the canonical text of those in `shared/prelude.marigold`. This function
/// compares every declaration in `programs/*.marigold` whose name is in the
/// prelude with the prelude's declaration of that name. Leading and trailing
/// whitespace is ignored and nothing else is, so a program may not reuse a
/// prelude name for a different declaration.
///
/// A collection without `shared/prelude.marigold` passes. Call this from the
/// collection's `tests/layout.rs` with `env!("CARGO_MANIFEST_DIR")`.
///
/// # Panics
///
/// If a declaration differs from the prelude's, naming each one and its file,
/// or if the prelude or a program does not parse.
///
/// ```
/// use collection_build::assert_prelude_in_sync;
///
/// let root = tempfile::tempdir().unwrap();
/// std::fs::create_dir(root.path().join("programs")).unwrap();
/// std::fs::create_dir(root.path().join("shared")).unwrap();
/// let mix = "fn mix(x: u64) -> u64 { x ^ (x >> 33) }\n";
/// std::fs::write(root.path().join("shared/prelude.marigold"), mix).unwrap();
/// let program = root.path().join("programs/sketch.marigold");
///
/// std::fs::write(&program, format!("{mix}\nrange(0, 3).return\n")).unwrap();
/// assert_prelude_in_sync(root.path());
///
/// let drifted = "fn mix(x: u64) -> u64 { x ^ (x >> 31) }\nrange(0, 3).return\n";
/// std::fs::write(&program, drifted).unwrap();
/// let root = root.path().to_path_buf();
/// assert!(std::panic::catch_unwind(|| assert_prelude_in_sync(root)).is_err());
/// ```
pub fn assert_prelude_in_sync(root: impl AsRef<Path>) {
    let root = root.as_ref();
    let prelude = root.join("shared/prelude.marigold");
    if !prelude.is_file() {
        return;
    }
    let canonical = declarations(&prelude);
    let mut drifted = Vec::new();
    for path in files(root, "marigold") {
        for (name, text) in declarations(&path) {
            let shared = canonical.iter().find(|(shared, _)| *shared == name);
            if shared.is_some_and(|(_, shared)| *shared != text) {
                drifted.push(format!("`{name}` in {}", path.display()));
            }
        }
    }
    assert!(
        drifted.is_empty(),
        "these declarations differ from the ones in shared/prelude.marigold: {}",
        drifted.join(", ")
    );
}

/// Check that a collection has the layout its README promises: the README
/// lists `expected_members` programs, those are the programs there are, and
/// every program is tested and documented.
///
/// The members are the distinct names that are the first text in backticks
/// in a row of any table of the README, except names that hold `/` or `<`.
/// So a table of file patterns such as `programs/<name>.marigold` does not
/// count, but any other table whose rows start their backticks with a plain
/// name does: keep backticks out of the columns before the program. The names
/// must be those of the files `programs/<name>.marigold`, and each needs a
/// `docs/<name>.md` and a `tests/<name>.rs` with a line that is exactly
/// `#[test]`, indentation aside. A program may have
/// `programs/<name>.instance` in place of `programs/<name>/`, see
/// [`Collection::generate`]: the file must belong to a program, name a
/// directory relative to the crate root, and not sit beside
/// `programs/<name>/`.
///
/// Call this from the collection's `tests/layout.rs` with
/// `env!("CARGO_MANIFEST_DIR")`.
///
/// # Panics
///
/// With every broken rule, if any is broken, or if there is no program.
///
/// ```
/// use collection_build::assert_layout;
///
/// let root = tempfile::tempdir().unwrap();
/// for directory in ["programs", "tests", "docs"] {
///     std::fs::create_dir(root.path().join(directory)).unwrap();
/// }
/// let readme = "| No. | Program |\n| --: | ------- |\n|   1 | `first` |\n";
/// std::fs::write(root.path().join("README.md"), readme).unwrap();
/// std::fs::write(root.path().join("programs/first.marigold"), "range(0, 3).return\n").unwrap();
/// std::fs::write(root.path().join("tests/first.rs"), "#[test]\nfn runs() {}\n").unwrap();
///
/// let missing = root.path().to_path_buf();
/// assert!(std::panic::catch_unwind(|| assert_layout(missing, 1)).is_err());
///
/// std::fs::write(root.path().join("docs/first.md"), "# First\n").unwrap();
/// assert_layout(root.path(), 1);
/// ```
pub fn assert_layout(root: impl AsRef<Path>, expected_members: usize) {
    let root = root.as_ref();
    let listed: BTreeSet<String> = fs::read_to_string(root.join("README.md"))
        .unwrap()
        .lines()
        .filter(|line| line.starts_with('|'))
        .filter_map(|line| line.split('`').nth(1).map(str::to_string))
        .filter(|name| !name.contains(['/', '<']))
        .collect();
    let stem = |path: &PathBuf| path.file_stem().unwrap().to_str().unwrap().to_string();
    let programs: Vec<String> = files(root, "marigold").iter().map(stem).collect();

    let mut problems = Vec::new();
    if listed.len() != expected_members {
        problems.push(format!(
            "the README lists {} programs, not {expected_members}",
            listed.len()
        ));
    }
    if programs.is_empty() {
        problems.push("there is no program in programs/".to_string());
    }
    for name in listed.iter().filter(|name| !programs.contains(name)) {
        problems.push(format!("the README lists {name}, which has no program"));
    }
    for name in &programs {
        if !listed.contains(name) {
            problems.push(format!("{name} is not in the README table"));
        }
        for file in [format!("tests/{name}.rs"), format!("docs/{name}.md")] {
            if !root.join(&file).is_file() {
                problems.push(format!("{file} is missing"));
            }
        }
        let tests = fs::read_to_string(root.join(format!("tests/{name}.rs")));
        if tests.is_ok_and(|source| !source.lines().any(|line| line.trim() == "#[test]")) {
            problems.push(format!("tests/{name}.rs has no test"));
        }
    }
    for name in files(root, "instance").iter().map(stem) {
        let shared = fs::read_to_string(root.join(format!("programs/{name}.instance"))).unwrap();
        let shared = shared.trim();
        if !programs.contains(&name) {
            problems.push(format!("programs/{name}.instance has no program"));
        }
        if root.join("programs").join(&name).exists() {
            problems.push(format!(
                "programs/{name}.instance and programs/{name}/ both exist"
            ));
        }
        if shared.is_empty() || !Path::new(shared).is_relative() || !root.join(shared).is_dir() {
            problems.push(format!(
                "programs/{name}.instance does not name a directory relative to the crate root"
            ));
        }
    }
    assert!(
        problems.is_empty(),
        "{}: {}",
        root.display(),
        problems.join("; ")
    );
}

fn declarations(path: &Path) -> Vec<(String, String)> {
    let source = fs::read_to_string(path).unwrap();
    let program = marigold_grammar::marigold_generate(&source)
        .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
    program
        .map
        .top_level()
        .filter(|segment| is_declaration(segment))
        .map(|segment| {
            (
                segment.name.clone().unwrap(),
                source[segment.source.start..segment.source.end]
                    .trim()
                    .to_string(),
            )
        })
        .collect()
}

fn files(root: &Path, extension: &str) -> Vec<PathBuf> {
    let mut paths: Vec<PathBuf> = fs::read_dir(root.join("programs"))
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().and_then(|e| e.to_str()) == Some(extension))
        .collect();
    paths.sort();
    paths
}

struct Generated {
    modules: String,
    benches: String,
    watched: Vec<String>,
}

fn shared_instance(root: &Path, name: &str) -> Option<String> {
    let pointer = root.join("programs").join(format!("{name}.instance"));
    if !pointer.is_file() {
        return None;
    }
    let shared = fs::read_to_string(&pointer).unwrap().trim().to_string();
    assert!(
        !root.join("programs").join(name).exists(),
        "{}: `programs/{name}/` exists too, and a program has either its own instance directory \
         or a pointer to a shared one",
        pointer.display()
    );
    assert!(
        !shared.is_empty() && Path::new(&shared).is_relative() && root.join(&shared).is_dir(),
        "{}: `{shared}` is not a directory relative to the crate root",
        pointer.display()
    );
    Some(shared)
}

fn reads_files(program: &GeneratedProgram) -> bool {
    program
        .map
        .segments()
        .iter()
        .any(|segment| segment.kind == SegmentKind::InputReadFile)
}

fn is_declaration(segment: &Segment) -> bool {
    matches!(
        segment.kind,
        SegmentKind::Struct | SegmentKind::Enum | SegmentKind::Function
    )
}

fn module(
    path: &Path,
    name: &str,
    instance: &str,
    source: &str,
    program: &GeneratedProgram,
) -> String {
    let rust = &program.rust;
    let declarations: Vec<&Segment> = program
        .map
        .top_level()
        .filter(|s| is_declaration(s))
        .collect();

    let mut public = String::new();
    for declaration in &declarations {
        let mut cursor = declaration.generated.start;
        for at in publish_points(path, program, declaration) {
            public.push_str(&rust[cursor..at]);
            public.push_str("pub ");
            cursor = at;
        }
        public.push_str(&rust[cursor..declaration.generated.end]);
        public.push_str("\n\n");
    }

    let mut edits: Vec<(usize, usize, &str)> = declarations
        .iter()
        .map(|d| (d.generated.start, d.generated.end, ""))
        .collect();
    for input in program
        .map
        .segments()
        .iter()
        .filter(|s| s.kind == SegmentKind::InputReadFile)
    {
        let open = "fs::File::open(";
        let text = &rust[input.generated.start..input.generated.end];
        let literal = input.generated.start
            + text
                .find(open)
                .unwrap_or_else(|| panic!("{}: read_file does not open a file", path.display()))
            + open.len();
        assert!(
            rust[literal..].starts_with('"'),
            "{}: read_file path is not a string literal",
            path.display()
        );
        let end = literal + 1 + rust[literal + 1..].find('"').unwrap() + 1;
        edits.push((literal, literal, "instance_dir.join("));
        edits.push((end, end, ")"));
    }
    edits.sort();
    let mut body = String::new();
    let mut cursor = 0;
    for (start, end, replacement) in edits {
        body.push_str(&rust[cursor..start]);
        body.push_str(replacement);
        cursor = end;
    }
    body.push_str(&rust[cursor..]);

    let import = if declarations
        .iter()
        .any(|declaration| uses_impl_export(program, declaration))
    {
        IMPL_IMPORT
    } else {
        ""
    };
    let item = item_type(path, source, program);
    format!(
        "pub mod {name} {{
pub const SOURCE: &str =
    include_str!(concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/programs/{name}.marigold\"));
pub const INSTANCE_DIR: &str = concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/{instance}\");

{import}{public}
pub async fn run() -> Vec<{item}> {{
    run_in(std::path::Path::new(INSTANCE_DIR)).await
}}

#[allow({RUN_LINTS})]
pub async fn run_in(instance_dir: &std::path::Path) -> Vec<{item}> {{
    use marigold::marigold_impl::StreamExt;
    let streams = {body};
    streams.await.collect::<Vec<_>>().await
}}
}}

"
    )
}

fn uses_impl_export(program: &GeneratedProgram, declaration: &Segment) -> bool {
    let segments = program.map.segments();
    let parts: Vec<&Segment> = match declaration.kind {
        SegmentKind::Function => vec![declaration],
        _ => program
            .map
            .children(program.map.index_of(declaration).unwrap())
            .into_iter()
            .map(|child| &segments[child])
            .filter(|child| child.kind == SegmentKind::StructField)
            .collect(),
    };
    parts
        .into_iter()
        .any(|part| names_impl_export(&program.rust[part.generated.start..part.generated.end]))
}

fn names_impl_export(text: &str) -> bool {
    let is_word = |c: char| c.is_alphanumeric() || c == '_';
    let mut end = 0;
    while let Some(offset) = text[end..].find(is_word) {
        let start = end + offset;
        end = text[start..]
            .find(|c| !is_word(c))
            .map_or(text.len(), |length| start + length);
        let before = text[..start].trim_end();
        let qualified =
            before.ends_with("::") || (before.ends_with('.') && !before.ends_with(".."));
        if !qualified && IMPL_EXPORTS.contains(&&text[start..end]) {
            return true;
        }
    }
    false
}

fn publish_points(path: &Path, program: &GeneratedProgram, declaration: &Segment) -> Vec<usize> {
    let text = &program.rust[declaration.generated.start..declaration.generated.end];
    let keyword = match declaration.kind {
        SegmentKind::Struct => "struct ",
        SegmentKind::Enum => "enum ",
        _ => "fn ",
    };
    let at = text
        .find(keyword)
        .unwrap_or_else(|| panic!("{}: no `{keyword}` in a declaration", path.display()));
    let mut points = vec![declaration.generated.start + at];
    let index = program.map.index_of(declaration).unwrap();
    for child in program.map.children(index) {
        let child = &program.map.segments()[child];
        if child.kind == SegmentKind::StructField {
            points.push(child.generated.start);
        }
    }
    points
}

fn item_type(path: &Path, source: &str, program: &GeneratedProgram) -> String {
    let segments = program.map.segments();
    let streams: Vec<usize> = (0..segments.len())
        .filter(|&i| segments[i].kind == SegmentKind::ReturningStream)
        .collect();
    assert_eq!(
        streams.len(),
        1,
        "{}: a discovered program has exactly one stream that ends in `.return`",
        path.display()
    );
    let mut unwrapped = false;
    let mut filter = None;
    for stage in program.map.children(streams[0]).into_iter().rev() {
        let stage = &segments[stage];
        let call = &source[stage.source.start..stage.source.end];
        let function = call
            .trim_end()
            .trim_end_matches(')')
            .rsplit(['(', ','])
            .next()
            .unwrap()
            .trim();
        match stage.kind {
            SegmentKind::StreamFilter if !unwrapped => filter = filter.or(Some(function)),
            SegmentKind::StreamFilter | SegmentKind::StreamKeepFirstN => continue,
            SegmentKind::StreamOk | SegmentKind::StreamOkOrPanic => unwrapped = true,
            SegmentKind::InputReadFile if unwrapped => return deserialized_struct(call),
            _ if unwrapped => break,
            SegmentKind::StreamMap | SegmentKind::StreamFold => {
                return return_type(path, program, function)
            }
            SegmentKind::StreamFilterMap => {
                let optional = return_type(path, program, function);
                return optional
                    .strip_prefix("Option<")
                    .and_then(|inner| inner.strip_suffix('>'))
                    .unwrap_or_else(|| {
                        panic!("{}: `{function}` does not return Option<T>", path.display())
                    })
                    .to_string();
            }
            _ => break,
        }
    }
    if let Some(function) = filter {
        return parameter_type(path, program, function);
    }
    panic!(
        "{}: the item type of a discovered program is the return type of its last `map`, `fold` \
         or `filter_map` function, and only `filter` and `keep_first_n` may follow that stage. A \
         stream that is `read_file(..., struct=T)` followed by `ok` or `ok_or_panic`, with only \
         `filter` and `keep_first_n` before or after it, has item type `T`. Any other stream has \
         the parameter type of its last `filter` function, so `permutations(n)` or \
         `combinations(n)` followed by a `filter` is typed and followed only by `keep_first_n` \
         is not. To any other stream, add a `map` whose function returns the item type",
        path.display()
    )
}

fn deserialized_struct(read_file: &str) -> String {
    let arguments = read_file.rsplit('"').next().unwrap();
    arguments
        .split_once("struct")
        .unwrap()
        .1
        .trim_start()
        .trim_start_matches('=')
        .split([',', ')'])
        .next()
        .unwrap()
        .trim()
        .to_string()
}

fn return_type(path: &Path, program: &GeneratedProgram, function: &str) -> String {
    signature(path, program, function)
        .split_once("->")
        .unwrap()
        .1
        .trim()
        .to_string()
}

fn parameter_type(path: &Path, program: &GeneratedProgram, function: &str) -> String {
    let signature = signature(path, program, function);
    let parameters = signature.split_once('(').unwrap().1;
    let parameters = parameters.rsplit_once("->").unwrap().0;
    parameters
        .trim_end()
        .trim_end_matches(')')
        .split_once(':')
        .unwrap_or_else(|| {
            panic!(
                "{}: `{function}` takes no parameter, so its `filter` does not give an item type",
                path.display()
            )
        })
        .1
        .trim()
        .to_string()
}

fn signature<'a>(path: &Path, program: &'a GeneratedProgram, function: &str) -> &'a str {
    let segments = program.map.segments();
    let declaration = program
        .map
        .top_level()
        .find(|s| s.kind == SegmentKind::Function && s.name.as_deref() == Some(function))
        .unwrap_or_else(|| panic!("{}: no function `{function}`", path.display()));
    let index = program.map.index_of(declaration).unwrap();
    let signature = program
        .map
        .children(index)
        .into_iter()
        .map(|i| &segments[i])
        .find(|s| s.kind == SegmentKind::FunctionSignature)
        .unwrap();
    &program.rust[signature.generated.start..signature.generated.end]
}

#[cfg(test)]
mod tests;
