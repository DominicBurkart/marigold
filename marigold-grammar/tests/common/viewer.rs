//! Helpers shared by the viewer test targets (`viewer_html`, `viewer_js`, `viewer_e2e`).
#![allow(dead_code)]

use marigold_grammar::emit::EmitDocument;
use marigold_grammar::marigold_generate;
use marigold_grammar::source_map::SourceMap;
use std::path::{Path, PathBuf};

pub const DATA_OPEN: &str = "<script type=\"application/json\" id=\"marigold-document\">";

pub fn golden_programs() -> Vec<(String, String)> {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("../marigold/tests/golden/emit");
    let mut out = Vec::new();
    if let Ok(entries) = std::fs::read_dir(&dir) {
        for entry in entries.flatten() {
            let path = entry.path();
            if path.extension().is_some_and(|e| e == "marigold") {
                let name = path.file_stem().unwrap().to_string_lossy().into_owned();
                out.push((name, std::fs::read_to_string(&path).unwrap()));
            }
        }
    }
    out.sort();
    out
}

pub fn document_for(src: &str) -> EmitDocument {
    let g = marigold_generate(src).unwrap_or_else(|e| panic!("{src:?} should generate: {e}"));
    EmitDocument::new(src, &g.rust, &g.map)
}

pub fn text_document(source: &str, rust: &str) -> EmitDocument {
    EmitDocument::new(source, rust, &SourceMap::new(Vec::new()))
}

pub fn data_block(page: &str) -> &str {
    let start = page.find(DATA_OPEN).expect("data block") + DATA_OPEN.len();
    let end = start + page[start..].find("</script>").expect("end of data block");
    &page[start..end]
}

pub fn skeleton(page: &str) -> String {
    let data = data_block(page);
    page.replacen(data, "", 1)
}

pub fn block<'a>(page: &'a str, open: &str, close: &str) -> &'a str {
    let start = page.find(open).expect(open) + open.len();
    let end = start + page[start..].find(close).expect(close);
    &page[start..end]
}

pub fn scratch_dir(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("marigold-viewer-{name}-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

use marigold_grammar::marigold_generate as generate;
use marigold_grammar::viewer::render_html;
use serde_json::{json, Value};
use std::process::{Command, Stdio};
use std::time::{Duration, Instant};

pub fn char_boundaries(text: &str) -> Vec<usize> {
    let mut v: Vec<usize> = text.char_indices().map(|(i, _)| i).collect();
    v.push(text.len());
    v
}

fn sample(boundaries: &[usize], must: &[usize]) -> Vec<usize> {
    if boundaries.len() <= 48 {
        return boundaries.to_vec();
    }
    let mut interesting: Vec<usize> = must
        .iter()
        .copied()
        .filter(|b| boundaries.binary_search(b).is_ok())
        .collect();
    interesting.sort_unstable();
    interesting.dedup();
    let stride = interesting.len().div_ceil(34).max(1);
    let mut keep: std::collections::BTreeSet<usize> =
        interesting.iter().copied().step_by(stride).collect();
    keep.extend(
        boundaries
            .iter()
            .copied()
            .step_by((boundaries.len() / 12).max(1)),
    );
    keep.insert(0);
    keep.insert(*boundaries.last().unwrap());
    keep.into_iter().collect()
}

fn ancestors(parent: &[Option<usize>], mut i: usize) -> Vec<usize> {
    let mut out = Vec::new();
    while let Some(p) = parent[i] {
        out.push(p);
        i = p;
    }
    out
}

fn innermost(overlapping: &[usize], parent: &[Option<usize>]) -> Vec<usize> {
    overlapping
        .iter()
        .copied()
        .filter(|&i| {
            !overlapping
                .iter()
                .any(|&j| j != i && ancestors(parent, j).contains(&i))
        })
        .collect()
}

pub fn oracle_for(name: &str, src: &str) -> Value {
    let program = generate(src).unwrap();
    let doc = EmitDocument::new(src, &program.rust, &program.map);
    let map = &program.map;
    let n = map.segments().len();
    let parent: Vec<Option<usize>> = (0..n).map(|i| map.parent(i)).collect();
    let index_of = |s: &marigold_grammar::source_map::Segment| map.index_of(s).unwrap();
    let src_b = char_boundaries(src);
    let gen_b = char_boundaries(&program.rust);
    let must_src: Vec<usize> = map
        .segments()
        .iter()
        .flat_map(|s| [s.source.start, s.source.end])
        .collect();
    let must_gen: Vec<usize> = map
        .segments()
        .iter()
        .flat_map(|s| [s.generated.start, s.generated.end])
        .collect();
    let src_pts = sample(&src_b, &must_src);
    let gen_pts = sample(&gen_b, &must_gen);

    let mut src_points = serde_json::Map::new();
    for &b in &src_b {
        let hits: Vec<usize> = map
            .generated_for_source_innermost(marigold_grammar::diagnostics::ByteRange {
                start: b,
                end: b,
            })
            .into_iter()
            .map(index_of)
            .collect();
        src_points.insert(b.to_string(), json!(hits));
    }
    let mut src_ranges = Vec::new();
    for (k, &a) in src_pts.iter().enumerate() {
        for &b in &src_pts[k + 1..] {
            let hits: Vec<usize> = map
                .generated_for_source_innermost(marigold_grammar::diagnostics::ByteRange {
                    start: a,
                    end: b,
                })
                .into_iter()
                .map(index_of)
                .collect();
            src_ranges.push(json!([a, b, hits]));
        }
    }
    let mut gen_points = serde_json::Map::new();
    for &b in &gen_b {
        let hit = map.source_for_generated(b).map(index_of);
        gen_points.insert(b.to_string(), json!(hit));
    }
    let mut gen_ranges = Vec::new();
    for (k, &a) in gen_pts.iter().enumerate() {
        for &b in &gen_pts[k + 1..] {
            let overlapping: Vec<usize> = map
                .segments()
                .iter()
                .enumerate()
                .filter(|(_, s)| s.generated.start < b && s.generated.end > a)
                .map(|(i, _)| i)
                .collect();
            gen_ranges.push(json!([a, b, innermost(&overlapping, &parent)]));
        }
    }
    let twins: Vec<Vec<usize>> = (0..n)
        .map(|i| {
            let si = &map.segments()[i];
            (0..n)
                .filter(|&j| {
                    let sj = &map.segments()[j];
                    j != i
                        && sj.expr_index == si.expr_index
                        && sj.source == si.source
                        && !ancestors(&parent, i).contains(&j)
                        && !ancestors(&parent, j).contains(&i)
                })
                .collect()
        })
        .collect();
    let ancestor_lists: Vec<Vec<usize>> = (0..n)
        .map(|i| {
            let mut a = ancestors(&parent, i);
            a.sort_unstable();
            a
        })
        .collect();
    json!({
        "name": name,
        "doc": serde_json::to_value(&doc).unwrap(),
        "srcPoints": src_points,
        "srcRanges": src_ranges,
        "genPoints": gen_points,
        "genRanges": gen_ranges,
        "twins": twins,
        "ancestors": ancestor_lists,
    })
}

pub fn fixture_programs() -> Vec<(String, String)> {
    let mut v = golden_programs();
    v.push((
        "x_astral_fn_body".into(),
        "fn pick(x: &str) -> bool { x == \"\u{1f600}\u{e9}e\u{301}\" }\nrange(0, 2).filter(pick).return\n".into(),
    ));
    v.push((
        "x_crlf_multiline".into(),
        "x = range(0, 5)\r\n  .map(f)\r\ny = x\r\n  .filter(g)\r\ny.return".into(),
    ));
    v
}

pub fn big_program(statements: usize) -> String {
    (0..statements)
        .map(|i| format!("range(0, {i}).map(f).return\n"))
        .collect()
}

pub fn nested_program(statements: usize) -> String {
    (0..statements)
        .map(|i| format!("select_all(range(0, {i}).map(f), range(1, 3)).map(g).return\n"))
        .collect()
}

pub fn write_fixtures(dir: &Path, with_big: bool) {
    write_e2e_pages(dir);
    let mut generated = Vec::new();
    for (name, src) in fixture_programs() {
        generated.push((name.clone(), document_for(&src).rust));
    }
    write_rust_lexer_corpus(dir, &generated);
    for (name, src) in fixture_programs() {
        let oracle = oracle_for(&name, &src);
        std::fs::write(dir.join(format!("{name}.oracle.json")), oracle.to_string()).unwrap();
        let doc = document_for(&src);
        std::fs::write(dir.join(format!("{name}.html")), render_html(&doc)).unwrap();
    }
    if with_big {
        for statements in [500usize, 1000, 2000] {
            let doc = document_for(&big_program(statements));
            std::fs::write(
                dir.join(format!("big_{statements}.doc.json")),
                serde_json::to_string(&doc).unwrap(),
            )
            .unwrap();
        }
    }
}

pub fn tool_available(program: &str) -> bool {
    Command::new(program)
        .arg("--version")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .map(|s| s.success())
        .unwrap_or(false)
}

fn truthy(value: &str) -> bool {
    !matches!(
        value.trim().to_ascii_lowercase().as_str(),
        "" | "0" | "false" | "no" | "off"
    )
}

/// Whether a missing node is a failure. `MARIGOLD_REQUIRE_NODE` decides when it is set (a
/// falsy value such as `0`, `false` or the empty string turns the requirement off, even in
/// CI); otherwise `CI` or `GITHUB_ACTIONS` being truthy requires node.
pub fn node_required(get: impl Fn(&str) -> Option<String>) -> bool {
    if let Some(value) = get("MARIGOLD_REQUIRE_NODE") {
        return truthy(&value);
    }
    ["CI", "GITHUB_ACTIONS"]
        .iter()
        .any(|name| get(name).is_some_and(|v| truthy(&v)))
}

pub fn node_or_skip() -> Option<String> {
    use std::io::Write;
    let node = std::env::var("MARIGOLD_NODE").unwrap_or_else(|_| "node".to_string());
    if tool_available(&node) {
        return Some(node);
    }
    if node_required(|name| std::env::var(name).ok()) {
        panic!("node is required (MARIGOLD_REQUIRE_NODE, CI or GITHUB_ACTIONS is set) but `{node}` cannot be run");
    }
    let _ = writeln!(
        std::io::stderr(),
        "\n*** SKIPPED: node is not installed, so the viewer script was NOT tested. Set MARIGOLD_REQUIRE_NODE=1 to make this a failure. ***\n"
    );
    None
}

pub fn run_with_hang_guard(mut command: Command, seconds: u64) -> (bool, String) {
    let mut child = command
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let mut out = child.stdout.take().unwrap();
    let mut err = child.stderr.take().unwrap();
    let reader = std::thread::spawn(move || {
        use std::io::Read;
        let mut a = String::new();
        let mut b = String::new();
        let t = std::thread::spawn(move || {
            let _ = err.read_to_string(&mut b);
            b
        });
        let _ = out.read_to_string(&mut a);
        (a, t.join().unwrap())
    });
    let started = Instant::now();
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break Some(status);
        }
        if started.elapsed() > Duration::from_secs(seconds) {
            let _ = child.kill();
            let _ = child.wait();
            break None;
        }
        std::thread::sleep(Duration::from_millis(20));
    };
    let (stdout, stderr) = reader.join().unwrap();
    let text = format!("{stdout}\n{stderr}");
    match status {
        Some(s) => (s.success(), text),
        None => (
            false,
            format!("hang guard: killed after {seconds}s\n{text}"),
        ),
    }
}

pub fn hostile_documents() -> Vec<(&'static str, EmitDocument)> {
    let markers = "@@CSP@@ @@TITLE@@ @@STYLE@@ @@DATA@@ @@SCRIPT@@";
    let mut named = document_for("struct S { a: u8 }\nrange(0, 3).return");
    named.segments[0].ident = None;
    named.segments[0].name = Some("</script><img src=x onerror=window.__pwned=1>".to_string());
    named.segments[1].ident = Some("<!--".to_string());
    vec![
        (
            "script_end",
            text_document("</script><script>window.__pwned=1</script>", "</SCRIPT >"),
        ),
        (
            "comment_open",
            text_document("<!-- <script>", "--><!--<script>"),
        ),
        ("markers", text_document(markers, markers)),
        (
            "line_separators",
            text_document("a\u{2028}b\u{2029}c", "\u{2028}"),
        ),
        (
            "nul_and_controls",
            text_document("a\0b\u{1}\u{7f}\u{85}", "\0"),
        ),
        (
            "bidi",
            text_document("x\u{202e}y\u{2066}z\u{2069}\u{200f}", "\u{061c}"),
        ),
        (
            "astral_and_combining",
            text_document("\u{1f600}e\u{301}\u{200d}\u{1f468}", "\u{10ffff}"),
        ),
        (
            "crlf_and_bom",
            text_document("\u{feff}a\r\nb\rc\n", "\r\n\r\n"),
        ),
        (
            "amp_and_quotes",
            text_document("&amp; &lt; \" ' \\ \\u003c", "&#x3c;"),
        ),
        (
            "huge_line",
            text_document(&"x".repeat(1 << 20), &"</".repeat(1 << 18)),
        ),
        (
            "invisibles",
            text_document(
                "a\u{ad}b\u{34f}c\u{115f}\u{1160}d\u{17b4}\u{180b}e\u{2060}\u{2062}\u{2064}f\u{2800}g\u{3164}h\u{fe00}\u{fe0f}i\u{ffa0}j\u{fff9}\u{fffb}\u{fffc}k\u{1d173}l\u{e0001}\u{e0041}\u{e007f}m\u{e0100}n\u{85}o\u{200b}\u{200b}p\u{200d}q",
                "x\u{206a}\u{206f}y\u{200c}z\r\r\r",
            ),
        ),
        ("hostile_names", named),
        ("empty", text_document("", "")),
    ]
}

pub fn write_e2e_pages(dir: &Path) {
    use marigold_grammar::viewer::{render_html_with, AsmLine, ViewerOptions};
    for (name, doc) in hostile_documents() {
        std::fs::write(dir.join(format!("hostile_{name}.html")), render_html(&doc)).unwrap();
    }
    let page = |src: &str| render_html(&document_for(src));
    std::fs::write(dir.join("big.html"), page(&big_program(2000))).unwrap();
    std::fs::write(dir.join("nested.html"), page(&nested_program(120))).unwrap();
    let pipeline = format!("range(0, 3){}.return", ".map(f)".repeat(60));
    std::fs::write(dir.join("long_pipeline.html"), page(&pipeline)).unwrap();
    let base = page("range(0, 3).map(f).return");
    std::fs::write(
        dir.join("badversion.html"),
        base.replacen("\"version\":1", "\"version\":2", 1),
    )
    .unwrap();
    std::fs::write(
        dir.join("badjson.html"),
        base.replacen("{\"version\":1", "{\"version\":", 1),
    )
    .unwrap();
    std::fs::write(
        dir.join("anomaly.html"),
        base.replacen("\"parent\":0", "\"parent\":7", 1),
    )
    .unwrap();
    let doc =
        document_for("x = range(0, 5)\nx.map(f).return\nrange(0, 2).write_file(\"o.csv\", csv)");
    let rust = doc.rust.clone();
    let map = doc
        .segments
        .iter()
        .find(|s| serde_json::to_value(s.kind).unwrap().as_str() == Some("stream_map"))
        .expect("the program has a map");
    let asm: Vec<AsmLine> = doc
        .segments
        .iter()
        .enumerate()
        .map(|(i, s)| {
            AsmLine::new(
                format!(
                    "  instr_{i} ; {}",
                    serde_json::to_value(s.kind).unwrap().as_str().unwrap()
                ),
                Some(s.generated.start..s.generated.end),
            )
        })
        .chain([
            AsmLine::new("  glue_without_source", None),
            AsmLine::new(
                "  touches_the_map_from_before",
                Some(map.generated.start.saturating_sub(3)..map.generated.start),
            ),
            AsmLine::new(
                "  touches_the_map_from_after",
                Some(map.generated.end..map.generated.end + 3),
            ),
            AsmLine::new(
                "  glue_over_the_prelude",
                Some(0..rust.find('\n').unwrap_or(1)),
            ),
        ])
        .collect();
    std::fs::write(
        dir.join("asm.html"),
        render_html_with(&doc, &ViewerOptions::new().with_asm(asm)),
    )
    .unwrap();
}

fn undoc(text: &str) -> String {
    text.replace("///", "// /")
        .replace("//!", "// !")
        .replace("/**", "/* *")
        .replace("/*!", "/* !")
}

fn significant_tokens(text: &str) -> Option<Vec<String>> {
    use proc_macro2::{TokenStream, TokenTree};
    fn walk(stream: TokenStream, out: &mut Vec<String>) {
        for tree in stream {
            match tree {
                TokenTree::Group(g) => walk(g.stream(), out),
                TokenTree::Ident(i) => out.push(i.to_string()),
                TokenTree::Literal(l) => out.push(l.to_string()),
                TokenTree::Punct(_) => {}
            }
        }
    }
    let stream = text.parse::<TokenStream>().ok()?;
    let mut out = Vec::new();
    walk(stream, &mut out);
    Some(out)
}

pub const CORPUS_MAX_FILES: usize = 400;
pub const CORPUS_MAX_BYTES: u64 = 8 << 20;

/// The `.rs` files below `root` (sorted), never following symbolic links and never leaving
/// `root`, at most `max_files` files of `max_bytes` bytes in total.
pub fn rust_corpus_files(root: &Path, max_files: usize, max_bytes: u64) -> Vec<PathBuf> {
    let mut files = Vec::new();
    let mut total = 0u64;
    let mut stack = vec![root.to_path_buf()];
    while let Some(dir) = stack.pop() {
        let Ok(entries) = std::fs::read_dir(&dir) else {
            continue;
        };
        let mut entries: Vec<_> = entries.flatten().collect();
        entries.sort_by_key(|e| e.file_name());
        for entry in entries {
            let Ok(kind) = entry.file_type() else {
                continue;
            };
            let path = entry.path();
            if kind.is_symlink() {
                continue;
            }
            if kind.is_dir() {
                stack.push(path);
            } else if path.extension().is_some_and(|e| e == "rs") {
                let size = entry.metadata().map(|m| m.len()).unwrap_or(0);
                if files.len() >= max_files || total + size > max_bytes {
                    continue;
                }
                total += size;
                files.push(path);
            }
        }
    }
    files.sort();
    files
}

pub fn write_rust_lexer_corpus(dir: &Path, generated: &[(String, String)]) {
    let mut texts: Vec<(String, String)> = generated
        .iter()
        .map(|(n, r)| (format!("generated:{n}"), r.clone()))
        .collect();
    let crate_root = Path::new(env!("CARGO_MANIFEST_DIR"));
    for sub in ["src", "tests", "benches"] {
        for path in rust_corpus_files(&crate_root.join(sub), CORPUS_MAX_FILES, CORPUS_MAX_BYTES) {
            if let Ok(text) = std::fs::read_to_string(&path) {
                let name = path.strip_prefix(crate_root).unwrap_or(&path);
                texts.push((name.display().to_string(), text));
            }
        }
    }
    texts.sort();
    let corpus: Vec<Value> = texts
        .into_iter()
        .filter_map(|(name, text)| {
            let text = undoc(&text);
            let want = significant_tokens(&text)?;
            Some(json!({ "name": name, "text": text, "want": want }))
        })
        .collect();
    std::fs::write(dir.join("rustlex.json"), Value::Array(corpus).to_string()).unwrap();
}
