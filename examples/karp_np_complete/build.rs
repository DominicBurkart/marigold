use std::env;
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};

use marigold_grammar::source_map::{GeneratedProgram, Segment, SegmentKind};

const IO_ONLY: &str = "#[cfg(feature = \"io\")]";
const RUN_LINTS: &str = "unused_mut, unused_variables, clippy::let_and_return, \
                         clippy::clone_on_copy, clippy::manual_swap";

fn main() {
    let root = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
    let out = PathBuf::from(env::var("OUT_DIR").unwrap());
    println!("cargo:rerun-if-changed=programs");
    println!("cargo:rerun-if-changed=build.rs");

    let mut paths: Vec<PathBuf> = fs::read_dir(root.join("programs"))
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().and_then(|e| e.to_str()) == Some("marigold"))
        .collect();
    paths.sort();

    let mut modules = String::new();
    let mut benches = String::from(
        "fn bench_discovered_programs(c: &mut Criterion) {\n    let rt = karp_np_complete::runtime();\n",
    );
    for path in paths {
        let name = path.file_stem().unwrap().to_str().unwrap().to_string();
        let source = fs::read_to_string(&path).unwrap();
        let program = marigold_grammar::marigold_generate(&source)
            .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        if reads_files(&program) {
            writeln!(modules, "{IO_ONLY}").unwrap();
            writeln!(benches, "    {IO_ONLY}").unwrap();
        }
        modules.push_str(&module(&path, &name, &source, &program));
        writeln!(
            benches,
            "    c.bench_function({name:?}, |b| {{\n        \
             b.to_async(&rt).iter(karp_np_complete::{name}::run);\n    }});"
        )
        .unwrap();
    }
    benches.push_str("}\n");
    fs::write(out.join("discovered_programs.rs"), modules).unwrap();
    fs::write(out.join("discovered_benches.rs"), benches).unwrap();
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

fn module(path: &Path, name: &str, source: &str, program: &GeneratedProgram) -> String {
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

    let item = item_type(path, source, program);
    format!(
        "pub mod {name} {{
pub const SOURCE: &str =
    include_str!(concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/programs/{name}.marigold\"));
pub const INSTANCE_DIR: &str = concat!(env!(\"CARGO_MANIFEST_DIR\"), \"/programs/{name}\");

{public}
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
            SegmentKind::StreamFilter
            | SegmentKind::StreamTakeWhile
            | SegmentKind::StreamKeepFirstN => continue,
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
    panic!(
        "{}: the item type of a discovered program is the return type of its last `map`, `fold` \
         or `filter_map` function, and only `filter`, `take_while` and `keep_first_n` may follow that stage",
        path.display()
    )
}

fn return_type(path: &Path, program: &GeneratedProgram, function: &str) -> String {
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
    program.rust[signature.generated.start..signature.generated.end]
        .split_once("->")
        .unwrap()
        .1
        .trim()
        .to_string()
}
