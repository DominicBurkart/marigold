use marigold_grammar::asm::{parse, AsmListing, Dialect, MAX_INPUT_BYTES};
use marigold_grammar::asm_map::{
    AsmDocument, AsmMapper, AsmReport, RowClass, SourceMatch, UnmappedCount,
};
use marigold_grammar::diagnostics::ByteRange;
use marigold_grammar::emit::EmitDocument;
use marigold_grammar::node_join::NodeJoin;
use marigold_grammar::remap::{Precision, Remapper, UnmappedReason};
use marigold_grammar::source_map::{GeneratedProgram, Segment, SegmentKind, SourceMap};
use marigold_grammar::viewer::{render_html_with, ViewerOptions};
use marigold_grammar::{marigold_generate, marigold_node_ids};
use proptest::prelude::*;
use serde_json::Value;
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};

const GENERATED: &str = "/work/proj/src/marigold_gen.rs";
const WRAPPER: &str = "/work/proj/src/main.rs";

fn dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/asm")
}

struct Fixture {
    name: String,
    asm: String,
    source: String,
    program: GeneratedProgram,
    oracle: Value,
}

fn range(v: &Value) -> ByteRange {
    ByteRange {
        start: v["start"].as_u64().unwrap() as usize,
        end: v["end"].as_u64().unwrap() as usize,
    }
}

fn frozen_program(prog: &str) -> (String, GeneratedProgram) {
    let emit: Value = serde_json::from_str(
        &std::fs::read_to_string(dir().join(format!(
            "programs/{}.emit.json",
            prog.trim_end_matches(".mg")
        )))
        .unwrap(),
    )
    .unwrap();
    let segments = emit["segments"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| {
            Segment::new(
                range(&s["generated"]),
                range(&s["source"]),
                serde_json::from_value::<SegmentKind>(s["kind"].clone()).unwrap(),
                s["expr_index"].as_u64().unwrap() as usize,
                s["name"].as_str().map(str::to_string),
            )
            .with_ident(s["ident"].as_str().map(str::to_string))
        })
        .collect();
    (
        emit["source"].as_str().unwrap().to_string(),
        GeneratedProgram::new(
            emit["rust"].as_str().unwrap().to_string(),
            SourceMap::new(segments),
        ),
    )
}

fn fixtures() -> Vec<Fixture> {
    let mut out = Vec::new();
    let mut names: Vec<String> = std::fs::read_dir(dir().join("compose"))
        .unwrap()
        .map(|e| {
            e.unwrap()
                .file_name()
                .into_string()
                .unwrap()
                .trim_end_matches(".json")
                .to_string()
        })
        .collect();
    names.sort();
    for name in names {
        let oracle: Value = serde_json::from_str(
            &std::fs::read_to_string(dir().join(format!("compose/{name}.json"))).unwrap(),
        )
        .unwrap();
        let prog = oracle["program"].as_str().unwrap().to_string();
        let (source, program) = frozen_program(&prog);
        out.push(Fixture {
            asm: std::fs::read_to_string(dir().join(format!("{name}.s"))).unwrap(),
            name,
            source,
            program,
            oracle,
        });
    }
    out
}

const DEPENDS_ON_IO: [&str; 1] = ["p06_struct_enum.mg"];
const DEPENDS_ON_THE_RUNTIME: [&str; 7] = [
    "p01_map.mg",
    "p02_filter_map_chain.mg",
    "p04_select_all.mg",
    "p05_stream_variable.mg",
    "p09_unicode.mg",
    "p10_crlf.mg",
    "p11_filter_map.mg",
];

fn runtime_feature() -> bool {
    cfg!(feature = "tokio") || cfg!(feature = "async-std")
}

#[test]
fn the_frozen_programs_are_what_this_build_generates() {
    let mut compared = Vec::new();
    for entry in std::fs::read_dir(dir().join("programs")).unwrap() {
        let path = entry.unwrap().path();
        if path.extension().is_none_or(|e| e != "mg") {
            continue;
        }
        let prog = path.file_name().unwrap().to_str().unwrap().to_string();
        let (source, frozen) = frozen_program(&prog);
        assert_eq!(
            source,
            std::fs::read_to_string(&path).unwrap(),
            "{prog}: the snapshot holds the program as it is on disk (CRLF included)"
        );
        let live = marigold_generate(&source).unwrap();
        if live.rust == frozen.rust {
            assert_eq!(live.map, frozen.map, "{prog}: same code, same map");
            compared.push(prog);
            continue;
        }
        let may_differ = (DEPENDS_ON_IO.contains(&prog.as_str()) && !cfg!(feature = "io"))
            || ((DEPENDS_ON_IO.contains(&prog.as_str())
                || DEPENDS_ON_THE_RUNTIME.contains(&prog.as_str()))
                && runtime_feature());
        assert!(
            may_differ,
            "the code generated for {prog} changed: the asm fixtures describe the old text. Re-record them with fixtures/build_fixtures.py"
        );
        eprintln!("SKIP {prog}: the code of this program depends on the features of the build (recorded with io only)");
    }
    compared.sort();
    let must = 13 - DEPENDS_ON_THE_RUNTIME.len() - DEPENDS_ON_IO.len();
    assert!(
        compared.len() >= must,
        "at least the {must} programs that do not depend on the features are compared under every feature set: {compared:?}"
    );
    if !runtime_feature() {
        assert!(
            compared.len() >= must + DEPENDS_ON_THE_RUNTIME.len(),
            "{compared:?}"
        );
    }
    if cfg!(feature = "io") && !runtime_feature() {
        assert_eq!(compared.len(), 13, "{compared:?}");
    }
}

fn report(f: &Fixture, listing: &AsmListing<'_>) -> AsmReport {
    let is_generated = |file: &str| file == GENERATED;
    let remapper = Remapper::new(&f.program, &f.source, &is_generated);
    AsmMapper::new(&remapper, &|file: &str| file == WRAPPER).map(listing)
}

#[test]
fn the_fixture_inventory_is_complete_and_every_fixture_parses_as_the_oracle_says() {
    let mut by_config: std::collections::BTreeMap<String, usize> = Default::default();
    for f in fixtures() {
        let config = f.name.split('.').nth(1).unwrap().to_string();
        *by_config.entry(config).or_default() += 1;
        let listing = parse(&f.asm);
        assert_eq!(listing.dialect, Dialect::Gas, "{}", f.name);
        assert_eq!(
            listing.rows.len(),
            f.oracle["classes"].as_str().unwrap().len(),
            "{}: one oracle class per instruction",
            f.name
        );
        assert!(
            !listing.stats.truncated && listing.stats.bad_locs == 0,
            "{}",
            f.name
        );
        assert!(!f.program.map.segments().is_empty(), "{}", f.name);
    }
    let want: Vec<(&str, usize)> = vec![
        ("aarch64", 2),
        ("armv7", 1),
        ("debug", 5),
        ("i686", 3),
        ("macho", 2),
        ("release", 13),
    ];
    let got: Vec<(&str, usize)> = by_config.iter().map(|(k, v)| (k.as_str(), *v)).collect();
    assert_eq!(got, want);
}

fn char_of(class: RowClass, column: u32) -> char {
    match class {
        RowClass::Mapped | RowClass::GeneratedUnmapped { .. } if column == 0 => 'l',
        RowClass::Mapped => 'm',
        RowClass::GeneratedUnmapped {
            reason: UnmappedReason::Glue,
        } => 'g',
        RowClass::GeneratedUnmapped {
            reason: UnmappedReason::OutsideGeneratedRegion,
        } => 'o',
        RowClass::GeneratedUnmapped {
            reason: UnmappedReason::InvalidSpan,
        } => 'i',
        RowClass::GeneratedUnmapped { .. } => '?',
        RowClass::Wrapper => 'w',
        RowClass::Library => 'f',
        RowClass::CompilerGenerated => 'c',
        RowClass::NoLocation => 'n',
        RowClass::UnknownFile => 'u',
        _ => '?',
    }
}

#[test]
fn every_row_lands_where_the_independent_composition_says() {
    let all = fixtures();
    assert!(all.len() >= 20);
    for f in &all {
        let listing = parse(&f.asm);
        let report = report(f, &listing);
        let want = f.oracle["classes"].as_str().unwrap();
        assert_eq!(report.rows.len(), want.len(), "{}", f.name);
        for (i, (row, w)) in report.rows.iter().zip(want.chars()).enumerate() {
            let column = listing.rows[i].loc.map_or(1, |l| l.column);
            let got = char_of(row.class, column);
            assert_eq!(
                got, w,
                "{}: row {i} (asm line {}) {:?}",
                f.name, listing.rows[i].line, row
            );
            if w == 'm' {
                let seg = row
                    .located
                    .as_ref()
                    .unwrap()
                    .segment
                    .as_ref()
                    .unwrap()
                    .index;
                assert_eq!(
                    Some(seg as u64),
                    f.oracle["segments"][i.to_string()].as_u64(),
                    "{}: row {i} segment",
                    f.name
                );
            }
        }
        let want_counts = &f.oracle["counts"];
        let c = &report.counts;
        let point_mapped = report
            .rows
            .iter()
            .zip(&listing.rows)
            .filter(|(m, r)| m.class == RowClass::Mapped && r.loc.is_some_and(|l| l.column != 0))
            .count();
        assert_eq!(
            point_mapped as u64,
            want_counts["mapped"].as_u64().unwrap(),
            "{}",
            f.name
        );
        assert_eq!(
            c.library as u64,
            want_counts["foreign"].as_u64().unwrap(),
            "{}",
            f.name
        );
        assert_eq!(
            c.wrapper as u64,
            want_counts["wrapper"].as_u64().unwrap(),
            "{}",
            f.name
        );
        assert_eq!(
            c.compiler_generated as u64,
            want_counts["compiler"].as_u64().unwrap(),
            "{}",
            f.name
        );
        assert_eq!(
            c.no_location as u64,
            want_counts["noloc"].as_u64().unwrap(),
            "{}",
            f.name
        );
        let mut point_exclusive = vec![0u64; report.segments.len()];
        for (m, r) in report.rows.iter().zip(&listing.rows) {
            if m.class == RowClass::Mapped && r.loc.is_some_and(|l| l.column != 0) {
                point_exclusive[m.located.as_ref().unwrap().segment.as_ref().unwrap().index] += 1;
            }
        }
        for (i, got) in point_exclusive.iter().enumerate() {
            assert_eq!(
                *got,
                f.oracle["exclusive"][i.to_string()].as_u64().unwrap_or(0),
                "{}: exclusive[{i}] from point locations",
                f.name
            );
            let inclusive: u64 = subtree(&f.program, i)
                .iter()
                .map(|&d| point_exclusive[d])
                .sum();
            assert_eq!(
                inclusive,
                f.oracle["inclusive"][i.to_string()].as_u64().unwrap_or(0),
                "{}: inclusive[{i}] from point locations",
                f.name
            );
        }
    }
}

#[test]
fn counts_conserve_and_nothing_is_dropped() {
    for f in fixtures() {
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let c = &report.counts;
        assert_eq!(c.total(), listing.rows.len(), "{}", f.name);
        assert_eq!(report.rows.len(), listing.rows.len(), "{}", f.name);
        let reasons: usize = report.unmapped_reasons.iter().map(|u| u.instructions).sum();
        assert_eq!(
            reasons, c.generated_unmapped,
            "{}: reasons add up to generated_unmapped",
            f.name
        );
        let exclusive: usize = report.segments.iter().map(|s| s.exclusive).sum();
        assert_eq!(
            exclusive, c.mapped,
            "{}: every mapped row is in exactly one segment",
            f.name
        );
        let by_class =
            |pred: fn(RowClass) -> bool| report.rows.iter().filter(|r| pred(r.class)).count();
        assert_eq!(by_class(|c| c == RowClass::Mapped), c.mapped);
        assert_eq!(
            by_class(|c| matches!(c, RowClass::GeneratedUnmapped { .. })),
            c.generated_unmapped
        );
        let wrapper = listing
            .rows
            .iter()
            .filter(|r| {
                r.loc.is_some_and(|l| {
                    l.line != 0 && listing.file(l.file).is_some_and(|x| x.path == WRAPPER)
                })
            })
            .count();
        assert_eq!(
            wrapper, c.wrapper,
            "{}: wrapper count computed from the file table",
            f.name
        );
        for r in &report.rows {
            assert_eq!(
                r.located.is_some(),
                matches!(
                    r.class,
                    RowClass::Mapped | RowClass::GeneratedUnmapped { .. }
                )
            );
            if r.class == RowClass::Mapped {
                let l = r.located.as_ref().unwrap();
                assert!(
                    !matches!(l.precision, Precision::Unmapped { .. })
                        && l.marigold.is_some()
                        && l.segment.is_some()
                );
            }
        }
    }
}

fn subtree(program: &GeneratedProgram, root: usize) -> BTreeSet<usize> {
    let mut out = BTreeSet::new();
    let mut stack = vec![root];
    while let Some(i) = stack.pop() {
        if out.insert(i) {
            stack.extend(program.map.children(i));
        }
    }
    out
}

#[test]
fn inclusive_counts_and_runs_are_consistent_with_the_tree() {
    for f in fixtures() {
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let segment_of: Vec<Option<usize>> = report
            .rows
            .iter()
            .map(|r| {
                (r.class == RowClass::Mapped)
                    .then(|| r.located.as_ref().unwrap().segment.as_ref().unwrap().index)
            })
            .collect();
        for (i, count) in report.segments.iter().enumerate() {
            let tree = subtree(&f.program, i);
            let inclusive = segment_of
                .iter()
                .flatten()
                .filter(|s| tree.contains(s))
                .count();
            assert_eq!(count.inclusive, inclusive, "{}: inclusive[{i}]", f.name);
            let children: usize = f
                .program
                .map
                .children(i)
                .iter()
                .map(|&c| report.segments[c].inclusive)
                .sum();
            assert_eq!(
                count.inclusive,
                count.exclusive + children,
                "{}: inclusive = exclusive + children [{i}]",
                f.name
            );

            for (inclusive_flag, expect) in [(false, count.exclusive), (true, count.inclusive)] {
                let runs = report.runs(&listing, &f.program, i, inclusive_flag);
                let total: usize = runs.iter().map(|r| r.instructions()).sum();
                assert_eq!(
                    total, expect,
                    "{}: runs of {i} (inclusive={inclusive_flag})",
                    f.name
                );
                let mut prev: Option<&marigold_grammar::asm_map::InstructionRun> = None;
                for run in &runs {
                    assert!(run.first_row <= run.last_row);
                    assert_eq!(run.first_line, listing.rows[run.first_row].line);
                    assert_eq!(run.last_line, listing.rows[run.last_row].line);
                    for r in run.first_row..=run.last_row {
                        assert_eq!(
                            listing.rows[r].symbol, run.symbol,
                            "{}: a run stays inside one symbol",
                            f.name
                        );
                        let s = segment_of[r]
                            .unwrap_or_else(|| panic!("{}: unmapped row {r} inside a run", f.name));
                        let belongs = if inclusive_flag {
                            tree.contains(&s)
                        } else {
                            s == i
                        };
                        assert!(
                            belongs,
                            "{}: row {r} does not belong to segment {i}",
                            f.name
                        );
                    }
                    if let Some(p) = prev {
                        let adjacent = p.last_row + 1 == run.first_row && p.symbol == run.symbol;
                        assert!(
                            p.last_row < run.first_row && !adjacent,
                            "{}: runs of {i} are ordered and maximal",
                            f.name
                        );
                    }
                    prev = Some(run);
                }
            }
        }
    }
}

#[test]
fn a_mapped_range_lies_inside_the_expression_of_its_segment() {
    for f in fixtures() {
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let segments = f.program.map.segments();
        for (row, mapped) in listing.rows.iter().zip(&report.rows) {
            if mapped.class != RowClass::Mapped {
                continue;
            }
            let located = mapped.located.as_ref().unwrap();
            let index = located.segment.as_ref().unwrap().index;
            let range = located.marigold.unwrap().range;
            let mut root = index;
            while let Some(p) = f.program.map.parent(root) {
                root = p;
            }
            let expr = segments[root].source;
            assert!(
                expr.start <= range.start && range.end <= expr.end,
                "{}: asm line {}",
                f.name,
                row.line
            );
            let own = segments[index].source;
            if matches!(located.precision, Precision::Exact | Precision::Segment) {
                assert!(
                    own.start <= range.start && range.end <= own.end,
                    "{}: asm line {}: {:?} not in {:?}",
                    f.name,
                    row.line,
                    range,
                    own
                );
            }
            let loc = row.loc.unwrap();
            if loc.column != 0 {
                let line_start = f
                    .program
                    .rust
                    .split_inclusive('\n')
                    .take(loc.line as usize - 1)
                    .map(str::len)
                    .sum::<usize>();
                let at = line_start + loc.column as usize - 1;
                let g = segments[index].generated;
                assert!(
                    g.start <= at && at <= g.end,
                    "{}: the point is in the segment's generated range",
                    f.name
                );
                for (k, s) in segments.iter().enumerate() {
                    if s.generated.start <= at && at < s.generated.end && k != index {
                        let (inner, outer) = (s.generated, g);
                        assert!(
                            inner.start <= outer.start && outer.end <= inner.end,
                            "{}: segment {k} is nested around the innermost one",
                            f.name
                        );
                    }
                }
            }
        }
    }
}

#[test]
fn line_only_locations_are_placed_by_the_whole_line() {
    let mut line_rows = 0;
    for f in fixtures() {
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let lines: Vec<&str> = f.program.rust.split('\n').collect();
        for (row, mapped) in listing.rows.iter().zip(&report.rows) {
            let Some(loc) = row.loc else { continue };
            if loc.column != 0 || loc.line == 0 {
                continue;
            }
            if !matches!(
                mapped.class,
                RowClass::Mapped | RowClass::GeneratedUnmapped { .. }
            ) {
                continue;
            }
            line_rows += 1;
            let text = lines.get(loc.line as usize - 1).copied().unwrap_or("");
            let line_start: usize = lines
                .iter()
                .take(loc.line as usize - 1)
                .map(|l| l.len() + 1)
                .sum();
            let end = line_start + text.trim_end_matches('\r').len();
            let overlapping = f.program.map.segments().iter().any(|s| {
                s.generated.start < end
                    && line_start < s.generated.end
                    && !text.trim_end_matches('\r').is_empty()
            });
            match mapped.class {
                RowClass::GeneratedUnmapped {
                    reason: UnmappedReason::Glue,
                } => assert!(!overlapping, "{}: glue on a line with a segment", f.name),
                RowClass::Mapped => {
                    assert!(overlapping, "{}: mapped line without a segment", f.name)
                }
                _ => {}
            }
        }
    }
    assert!(
        line_rows >= 30,
        "the fixtures must exercise column 0 ({line_rows})"
    );
}

#[test]
fn columns_are_bytes_not_characters() {
    let f = fixtures()
        .into_iter()
        .find(|f| f.name == "p09_unicode.debug")
        .unwrap();
    let listing = parse(&f.asm);
    let report = report(&f, &listing);
    let mut checked = BTreeSet::new();
    for (row, mapped) in listing.rows.iter().zip(&report.rows) {
        let (Some(loc), RowClass::Mapped) = (row.loc, mapped.class) else {
            continue;
        };
        let located = mapped.located.as_ref().unwrap();
        if loc.line != 3 || loc.column <= 60 || located.precision != Precision::Exact {
            continue;
        }
        let line_start = f
            .program
            .rust
            .split_inclusive('\n')
            .take(2)
            .map(str::len)
            .sum::<usize>();
        let at = line_start + loc.column as usize - 1;
        let range = located.marigold.unwrap().range;
        let segment_end = f.program.map.segments()[located.segment.as_ref().unwrap().index]
            .generated
            .end;
        if at >= segment_end {
            continue;
        }
        let generated = &f.program.rust[at..(at + 6).min(f.program.rust.len())];
        let source = &f.source[range.start..(range.start + 6).min(f.source.len())];
        assert_eq!(
            generated, source,
            "column {} must point at the same text in the source",
            loc.column
        );
        checked.insert(loc.column);
    }
    assert!(
        checked.len() >= 4,
        "need several columns after the multi-byte text: {checked:?}"
    );
    let line = f.program.rust.lines().nth(2).unwrap();
    assert!(
        line.len() > line.chars().count() + 5,
        "the line has multi-byte characters"
    );
}

fn share(c: &Value, keys: &[&str]) -> f64 {
    let part: u64 = keys.iter().map(|k| c[*k].as_u64().unwrap()).sum();
    100.0 * part as f64 / c["total"].as_u64().unwrap() as f64
}

#[test]
fn honest_coverage_numbers_come_from_the_untrimmed_files() {
    let coverage: Value =
        serde_json::from_str(&std::fs::read_to_string(dir().join("coverage.json")).unwrap())
            .unwrap();
    assert_eq!(coverage.as_object().unwrap().len(), 26);
    let (mut release, mut debug) = (0, 0);
    for f in fixtures() {
        let c = &coverage[&f.name];
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let total = c["total"].as_u64().unwrap();
        assert!(
            (listing.rows.len() as u64) < total,
            "{}: the committed file is a trimmed excerpt, the totals are of the full one",
            f.name
        );
        let point_mapped = report
            .rows
            .iter()
            .zip(&listing.rows)
            .filter(|(m, r)| m.class == RowClass::Mapped && r.loc.is_some_and(|l| l.column != 0))
            .count();
        assert_eq!(
            point_mapped as u64,
            c["mapped"].as_u64().unwrap(),
            "{}: trimming keeps every mapped instruction",
            f.name
        );
        let (mapped, in_generated) = (
            share(c, &["mapped"]),
            share(c, &["mapped", "glue", "line", "invalid"]),
        );
        let (library, line_zero, wrapper) = (
            share(c, &["library"]),
            share(c, &["compiler"]),
            share(c, &["wrapper"]),
        );
        let named = format!(
            "{}: mapped {mapped:.2} %, generated file {in_generated:.2} %, library {library:.2} %, line 0 {line_zero:.2} %, wrapper {wrapper:.2} %",
            f.name
        );
        assert!((0.9..=3.5).contains(&wrapper), "{named}");
        assert!((8.0..=16.5).contains(&line_zero), "{named}");
        assert!(
            mapped <= 2.0 && (0.4..=2.2).contains(&in_generated),
            "{named}"
        );
        assert!((79.0..=88.0).contains(&library), "{named}");
        if f.name.ends_with(".debug") {
            debug += 1;
            assert!(mapped <= 1.0 && in_generated <= 1.7, "{named}");
            assert!((15.0..=16.5).contains(&line_zero), "{named}");
            assert!((2.5..=3.5).contains(&wrapper), "{named}");
            assert!((78.0..=80.5).contains(&library), "{named}");
        }
        if f.name.ends_with(".release") {
            release += 1;
            assert!((10.0..=11.5).contains(&line_zero), "{named}");
            assert!((1.0..=3.2).contains(&wrapper), "{named}");
            assert!(library >= 85.0, "{named}");
        }
        assert!(
            c["glue"].as_u64().unwrap() > 0
                && c["wrapper"].as_u64().unwrap() > 0
                && c["compiler"].as_u64().unwrap() > 0
        );
    }
    assert_eq!((release, debug), (13, 5));
}

#[test]
fn inclusive_counts_climb_every_ancestor_of_a_deeply_nested_segment() {
    let src = "fn triple(x: i32) -> i32 { x * 3 }
select_all(range(0, 10).map(triple), range(10, 20)).return";
    let program = marigold_generate(src).unwrap();
    let depth = |mut i: usize| {
        let mut d = 0;
        while let Some(p) = program.map.parent(i) {
            i = p;
            d += 1;
        }
        d
    };
    let deepest = (0..program.map.segments().len())
        .max_by_key(|&i| (depth(i), i))
        .unwrap();
    assert!(depth(deepest) >= 2, "the program must nest at least 3 deep");
    let at = program.map.segments()[deepest].generated.start;
    let before = &program.rust[..at];
    let line = before.matches('\n').count() + 1;
    let column = at - before.rfind('\n').map_or(0, |n| n + 1) + 1;
    let asm = format!("f:\n\t.file 1 \"/g\" \"gen.rs\"\n\t.loc 1 {line} {column}\n\tnop\n\tnop\n");
    let listing = parse(&asm);
    let is_generated = |f: &str| f == "/g/gen.rs";
    let remapper = Remapper::new(&program, src, &is_generated);
    let report = AsmMapper::new(&remapper, &|_: &str| false).map(&listing);
    assert_eq!(report.counts.mapped, 2);
    let landed = report.rows[0]
        .located
        .as_ref()
        .unwrap()
        .segment
        .as_ref()
        .unwrap()
        .index;
    assert!(depth(landed) >= 2, "the row lands in a nested segment");
    let mut at = Some(landed);
    let mut climbed = 0;
    while let Some(i) = at {
        assert_eq!(report.segments[i].inclusive, 2, "inclusive of ancestor {i}");
        assert_eq!(
            report.segments[i].exclusive,
            if i == landed { 2 } else { 0 },
            "exclusive of {i}"
        );
        climbed += 1;
        at = program.map.parent(i);
    }
    assert!(climbed >= 3);
}

#[test]
fn unknown_files_and_lines_past_the_end_are_explicit_buckets() {
    let src = "range(0, 1).return";
    let program = marigold_generate(src).unwrap();
    let lines = program.rust.matches('\n').count() + 1;
    let asm = format!(
        "f:\n\t.file 1 \"/g\" \"gen.rs\"\n\t.loc 9 1 1\n\tnop\n\t.loc 1 {} 1\n\tnop\n\t.loc 1 1 999\n\tnop\n\t.loc 1 0 0\n\tnop\n\t.loc 9 0 0\n\tnop\n",
        lines + 5
    );
    let listing = parse(&asm);
    let is_generated = |f: &str| f == "/g/gen.rs";
    let remapper = Remapper::new(&program, src, &is_generated);
    let report = AsmMapper::new(&remapper, &|_: &str| false).map(&listing);
    let classes: Vec<RowClass> = report.rows.iter().map(|r| r.class).collect();
    assert_eq!(
        classes,
        [
            RowClass::UnknownFile,
            RowClass::GeneratedUnmapped {
                reason: UnmappedReason::OutsideGeneratedRegion
            },
            RowClass::GeneratedUnmapped {
                reason: UnmappedReason::InvalidSpan
            },
            RowClass::CompilerGenerated,
            RowClass::UnknownFile,
        ],
        "an unknown file number is reported as such even on line 0"
    );
    assert_eq!(report.counts.total(), 5);
}

#[test]
fn the_document_has_exactly_the_documented_keys_and_consistent_numbers() {
    let f = fixtures()
        .into_iter()
        .find(|f| f.name == "p12_write_file.release")
        .unwrap();
    let listing = parse(&f.asm);
    let report = report(&f, &listing);
    let demangle = |s: &str| Some(format!("demangled({})", &s[..s.len().min(8)]));
    let doc = AsmDocument::new(
        &listing,
        &report,
        &f.program,
        &f.source,
        Some("x86_64-unknown-linux-gnu"),
        Some("release"),
        &demangle,
    );
    let json = serde_json::to_value(&doc).unwrap();
    let keys = |v: &Value| -> Vec<String> { v.as_object().unwrap().keys().cloned().collect() };
    let mut top = keys(&json);
    top.sort();
    assert_eq!(
        top,
        [
            "dialect",
            "parse",
            "profile",
            "segments",
            "symbols",
            "target",
            "totals",
            "truncated",
            "unmapped_reasons",
            "version"
        ]
    );
    assert_eq!(json["version"], 1);
    assert_eq!(json["dialect"], "gas");
    assert_eq!(json["target"], "x86_64-unknown-linux-gnu");
    let mut seg_keys = keys(&json["segments"][0]);
    seg_keys.sort();
    assert_eq!(
        seg_keys,
        [
            "exclusive",
            "generated",
            "inclusive",
            "kind",
            "runs",
            "segment",
            "source"
        ]
    );
    let mut run_keys = keys(
        &json["segments"]
            .as_array()
            .unwrap()
            .iter()
            .find(|s| !s["runs"].as_array().unwrap().is_empty())
            .unwrap()["runs"][0],
    );
    run_keys.sort();
    assert_eq!(
        run_keys,
        [
            "demangled",
            "first_line",
            "instructions",
            "last_line",
            "precision",
            "symbol",
            "text"
        ]
    );
    let mut total_keys = keys(&json["totals"]);
    total_keys.sort();
    assert_eq!(
        total_keys,
        [
            "compiler_generated",
            "generated_unmapped",
            "library",
            "mapped",
            "no_location",
            "unknown_file",
            "wrapper"
        ]
    );
    let mut sym_keys = keys(&json["symbols"][0]);
    sym_keys.sort();
    assert_eq!(sym_keys, ["demangled", "instructions", "mapped", "name"]);

    let segments = json["segments"].as_array().unwrap();
    let mut last = None;
    for s in segments {
        let index = s["segment"].as_u64().unwrap() as usize;
        assert!(last.is_none_or(|l| l < index), "segments ascend");
        last = Some(index);
        assert_eq!(
            s["kind"],
            serde_json::to_value(f.program.map.segments()[index].kind).unwrap()
        );
        assert!(s["inclusive"].as_u64() > Some(0));
        let run_total: u64 = s["runs"]
            .as_array()
            .unwrap()
            .iter()
            .map(|r| r["instructions"].as_u64().unwrap())
            .sum();
        assert_eq!(run_total, s["exclusive"].as_u64().unwrap());
        for r in s["runs"].as_array().unwrap() {
            assert_eq!(
                r["text"].as_array().unwrap().len() as u64,
                r["instructions"].as_u64().unwrap()
            );
        }
        let source = s["source"]["start"].as_u64().unwrap() as usize;
        assert_eq!(source, f.program.map.segments()[index].source.start);
    }
    let mapped_total: u64 = segments
        .iter()
        .map(|s| s["exclusive"].as_u64().unwrap())
        .sum();
    assert_eq!(mapped_total, json["totals"]["mapped"].as_u64().unwrap());
    let symbol_mapped: u64 = json["symbols"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| s["mapped"].as_u64().unwrap())
        .sum();
    assert!(symbol_mapped <= mapped_total);
    assert_eq!(
        json["symbols"].as_array().unwrap().len(),
        listing.symbols.len()
    );
}

#[test]
fn from_a_marigold_range_to_instruction_runs_and_back() {
    let mut checked = 0;
    for f in fixtures()
        .into_iter()
        .filter(|f| f.name.ends_with(".debug") || f.name == "p12_write_file.release")
    {
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let ranges: Vec<Option<ByteRange>> = report
            .rows
            .iter()
            .map(|m| {
                (m.class == RowClass::Mapped)
                    .then(|| m.located.as_ref().unwrap().marigold.unwrap().range)
            })
            .collect();
        let rows_of = |runs: &[marigold_grammar::asm_map::InstructionRun]| -> BTreeSet<usize> {
            runs.iter().flat_map(|r| r.first_row..=r.last_row).collect()
        };
        let mut queries: BTreeSet<(usize, usize)> =
            ranges.iter().flatten().map(|r| (r.start, r.end)).collect();
        queries.insert((0, f.source.len()));
        queries.insert((3, 3));
        queries.insert((0, 0));
        queries.insert((f.source.len(), f.source.len()));
        for (start, end) in queries {
            let q = ByteRange { start, end };
            let within = rows_of(&report.rows_for_source(&listing, q, SourceMatch::Within));
            let overlapping =
                rows_of(&report.rows_for_source(&listing, q, SourceMatch::Overlapping));
            for (i, r) in ranges.iter().enumerate() {
                let Some(r) = r else {
                    assert!(
                        !within.contains(&i) && !overlapping.contains(&i),
                        "{}: unmapped row {i} must never be selected",
                        f.name
                    );
                    continue;
                };
                let inside = start <= r.start && r.end <= end;
                assert_eq!(
                    within.contains(&i),
                    inside,
                    "{}: row {i} {r:?} vs within {q:?}",
                    f.name
                );
                let touches = if start == end {
                    r.start <= start && (start < r.end || (r.start == r.end && r.start == start))
                } else if r.start == r.end {
                    start <= r.start && r.start < end
                } else {
                    r.start < end && start < r.end
                };
                assert_eq!(
                    overlapping.contains(&i),
                    touches,
                    "{}: row {i} {r:?} vs overlapping {q:?}",
                    f.name
                );
                if inside {
                    assert!(
                        overlapping.contains(&i) || r.start == r.end && (r.start == end),
                        "{}: within implies overlapping (row {i})",
                        f.name
                    );
                }
                checked += 1;
            }
        }
        let everything = rows_of(&report.rows_for_source(
            &listing,
            ByteRange {
                start: 0,
                end: f.source.len(),
            },
            SourceMatch::Within,
        ));
        assert_eq!(
            everything.len(),
            report.counts.mapped,
            "{}: the whole program selects every mapped row",
            f.name
        );
        for run in report.rows_for_source(
            &listing,
            ByteRange {
                start: 0,
                end: f.source.len(),
            },
            SourceMatch::Within,
        ) {
            assert!(run.first_row <= run.last_row);
            for row in &listing.rows[run.first_row..=run.last_row] {
                assert_eq!(row.symbol, run.symbol);
            }
        }
    }
    assert!(checked > 1000, "{checked}");
}

fn frozen_emit(prog: &str) -> Value {
    serde_json::from_str(
        &std::fs::read_to_string(dir().join(format!("programs/{prog}.emit.json"))).unwrap(),
    )
    .unwrap()
}

fn position(program: &GeneratedProgram, offset: usize) -> (usize, usize) {
    let before = &program.rust[..offset];
    let line = before.matches('\n').count() + 1;
    let column = offset - before.rfind('\n').map_or(0, |i| i + 1) + 1;
    (line, column)
}

fn listing_at(program: &GeneratedProgram, offsets: &[usize]) -> String {
    let mut text = String::from("f:\n\t.file 1 \"/g\" \"gen.rs\"\n");
    for &offset in offsets {
        let (line, column) = position(program, offset);
        text.push_str(&format!("\t.loc 1 {line} {column}\n\tnop\n"));
    }
    text
}

fn map_hand(program: &GeneratedProgram, src: &str, text: &str) -> (AsmReport, Vec<String>) {
    let listing = parse(text);
    let is_generated = |f: &str| f == "/g/gen.rs";
    let remapper = Remapper::new(program, src, &is_generated);
    let report = AsmMapper::new(&remapper, &|_: &str| false).map(&listing);
    (
        report,
        listing.rows.iter().map(|r| r.text.to_string()).collect(),
    )
}

#[test]
fn segment_kinds_read_back_what_they_write() {
    let mut seen = BTreeSet::new();
    for entry in std::fs::read_dir(dir().join("programs")).unwrap() {
        let path = entry.unwrap().path();
        if !path.to_str().unwrap().ends_with(".emit.json") {
            continue;
        }
        let emit: Value = serde_json::from_str(&std::fs::read_to_string(&path).unwrap()).unwrap();
        for segment in emit["segments"].as_array().unwrap() {
            let kind: SegmentKind = serde_json::from_value(segment["kind"].clone()).unwrap();
            assert_eq!(serde_json::to_value(kind).unwrap(), segment["kind"]);
            seen.insert(segment["kind"].as_str().unwrap().to_string());
        }
    }
    assert!(
        seen.len() >= 12,
        "the programs must use many kinds: {seen:?}"
    );
    assert!(serde_json::from_str::<SegmentKind>("\"no_such_kind\"").is_err());
    assert!(serde_json::from_str::<SegmentKind>("\"Struct\"").is_err());
}

#[test]
fn the_document_joins_the_emit_document_by_segment_index() {
    let mut joined = 0;
    for f in fixtures()
        .into_iter()
        .filter(|f| f.name.ends_with(".debug") || f.name.ends_with(".release"))
    {
        let emit = frozen_emit(
            f.oracle["program"]
                .as_str()
                .unwrap()
                .trim_end_matches(".mg"),
        );
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let doc = AsmDocument::new(
            &listing,
            &report,
            &f.program,
            &f.source,
            None,
            None,
            &|_| None,
        );
        let lines = report.viewer_lines(&listing, &f.program);
        for segment in &doc.segments {
            let entry = &emit["segments"][segment.segment];
            assert_eq!(serde_json::to_value(segment.kind).unwrap(), entry["kind"]);
            let generated = serde_json::to_value(&segment.generated).unwrap();
            assert_eq!(
                generated, entry["generated"],
                "{}: generated range of segment {}",
                f.name, segment.segment
            );
            let source = serde_json::to_value(&segment.source).unwrap();
            assert_eq!(
                source, entry["source"],
                "{}: segment {}",
                f.name, segment.segment
            );
            joined += 1;
        }
        for (i, line) in lines.iter().enumerate() {
            let Some(range) = &line.generated else {
                assert_ne!(
                    report.rows[i].class,
                    RowClass::Mapped,
                    "{}: row {i}",
                    f.name
                );
                continue;
            };
            let index = report.rows[i]
                .located
                .as_ref()
                .unwrap()
                .segment
                .as_ref()
                .unwrap()
                .index;
            let entry = &emit["segments"][index]["generated"];
            assert_eq!(
                range.start as u64,
                entry["start"].as_u64().unwrap(),
                "{}: row {i}",
                f.name
            );
            assert_eq!(
                range.end as u64,
                entry["end"].as_u64().unwrap(),
                "{}: row {i}",
                f.name
            );
        }
    }
    assert!(joined > 50, "{joined}");
}

#[test]
fn viewer_lines_follow_the_rows_and_feed_the_page() {
    let f = fixtures()
        .into_iter()
        .find(|f| f.name == "p12_write_file.release")
        .unwrap();
    let listing = parse(&f.asm);
    let report = report(&f, &listing);
    let lines = report.viewer_lines(&listing, &f.program);
    assert_eq!(lines.len(), listing.rows.len());
    for (i, line) in lines.iter().enumerate() {
        assert_eq!(line.text, listing.rows[i].text, "row {i}");
        assert_eq!(
            line.generated.is_some(),
            report.rows[i].class == RowClass::Mapped,
            "row {i}"
        );
    }
    let mapped = lines.iter().filter(|l| l.generated.is_some()).count();
    assert_eq!(mapped, report.counts.mapped);
    assert!(mapped > 0);
    let document = EmitDocument::new(&f.source, &f.program.rust, &f.program.map);
    let page = render_html_with(&document, &ViewerOptions::new().with_asm(lines.clone()));
    assert!(page.contains("\"asm\""));
    assert_ne!(page, marigold_grammar::viewer::render_html(&document));
}

#[test]
fn a_nodes_instructions_are_counted_through_the_node_join() {
    let src =
        "fn double(x: i32) -> i32 { x * 2 }\nrange(0, 5).map(double).write_file(\"o.csv\", csv)";
    let program = marigold_generate(src).unwrap();
    let nodes = marigold_node_ids(src, "t");
    let join = NodeJoin::new(&program.map, &nodes);
    let mut offsets = Vec::new();
    for node in &nodes {
        if let Some(entry) = join.segments(&node.id) {
            for &i in &entry.segments {
                offsets.push((program.map.segments()[i].generated.start, 2usize));
            }
        }
    }
    assert!(offsets.len() >= 4, "{offsets:?}");
    let mut text = String::from("f:\n\t.file 1 \"/g\" \"gen.rs\"\n");
    for &(offset, n) in &offsets {
        let (line, column) = position(&program, offset);
        text.push_str(&format!("\t.loc 1 {line} {column}\n"));
        for _ in 0..n {
            text.push_str("\tnop\n");
        }
    }
    let (report, _) = map_hand(&program, src, &text);
    let mut total = 0;
    for node in &nodes {
        let Some(entry) = join.segments(&node.id) else {
            continue;
        };
        let count = report.for_segments(&program, &entry.segments);
        let by_hand: usize = entry
            .segments
            .iter()
            .map(|&i| report.segments[i].inclusive)
            .sum();
        assert_eq!(count.inclusive, by_hand, "{:?}", node.id);
        assert!(count.inclusive >= 2 * entry.segments.len(), "{:?}", node.id);
        total += count.exclusive;
    }
    assert!(total >= 8);
}

#[test]
fn for_segments_counts_each_instruction_once() {
    let src = "fn triple(x: i32) -> i32 { x * 3 }\nselect_all(range(0, 10).map(triple), range(10, 20)).return";
    let program = marigold_generate(src).unwrap();
    let depth = |mut i: usize| {
        let mut d = 0;
        while let Some(p) = program.map.parent(i) {
            i = p;
            d += 1;
        }
        d
    };
    let deepest = (0..program.map.segments().len())
        .max_by_key(|&i| (depth(i), i))
        .unwrap();
    let text = listing_at(
        &program,
        &[program.map.segments()[deepest].generated.start; 3],
    );
    let (report, _) = map_hand(&program, src, &text);
    let mut root = deepest;
    while let Some(p) = program.map.parent(root) {
        root = p;
    }
    let one = report.for_segments(&program, &[deepest]);
    assert_eq!((one.exclusive, one.inclusive), (3, 3));
    let both = report.for_segments(&program, &[root, deepest]);
    assert_eq!(
        both.inclusive, 3,
        "a listed segment inside another adds nothing"
    );
    assert_eq!(both.exclusive, 3);
    let noisy = report.for_segments(&program, &[deepest, deepest, 1_000_000]);
    assert_eq!((noisy.exclusive, noisy.inclusive), (3, 3));
    assert_eq!(report.for_segments(&program, &[]), Default::default());
    assert_eq!(report.for_segments(&program, &[root]).inclusive, 3);
}

#[test]
fn a_report_of_another_listing_never_panics() {
    let src = "range(0, 5).map(double).return";
    let program = marigold_generate(src).unwrap();
    let starts: Vec<usize> = program
        .map
        .segments()
        .iter()
        .map(|s| s.generated.start)
        .collect();
    let big = listing_at(&program, &starts);
    let (report, _) = map_hand(&program, src, &big);
    let short = parse("g:\n\tnop\n");
    let listing = parse(&big);
    let document = AsmDocument::new(&short, &report, &program, src, None, None, &|_| None);
    assert_eq!(document.symbols.len(), short.symbols.len());
    let _ = report.viewer_lines(&short, &program);
    let _ = report.runs(&short, &program, 0, true);
    let _ = report.rows_for_source(&short, ByteRange { start: 0, end: 5 }, SourceMatch::Within);
    let other = marigold_generate("range(0, 1).return").unwrap();
    let _ = AsmDocument::new(&listing, &report, &other, src, None, None, &|_| None);
    let _ = report.viewer_lines(&listing, &other);
    let _ = report.for_segments(&other, &[0, 1, 2, 3, 99]);
    let _ = report.runs(&listing, &other, 99, true);
}

#[test]
fn the_report_serializes_with_the_documented_tags_and_keys() {
    assert_eq!(
        serde_json::to_string(&RowClass::Mapped).unwrap(),
        r#"{"class":"mapped"}"#
    );
    assert_eq!(
        serde_json::to_string(&RowClass::GeneratedUnmapped {
            reason: UnmappedReason::Glue
        })
        .unwrap(),
        r#"{"class":"generated_unmapped","reason":"glue"}"#
    );
    for (class, tag) in [
        (RowClass::Wrapper, "wrapper"),
        (RowClass::Library, "library"),
        (RowClass::CompilerGenerated, "compiler_generated"),
        (RowClass::NoLocation, "no_location"),
        (RowClass::UnknownFile, "unknown_file"),
    ] {
        assert_eq!(serde_json::to_value(class).unwrap()["class"], tag);
    }
    let src = "range(0, 1).return";
    let program = marigold_generate(src).unwrap();
    let (report, _) = map_hand(&program, src, "f:\n\tnop\n");
    let json = serde_json::to_value(&report).unwrap();
    let mut keys: Vec<&str> = json
        .as_object()
        .unwrap()
        .keys()
        .map(String::as_str)
        .collect();
    keys.sort();
    assert_eq!(
        keys,
        [
            "counts",
            "rows",
            "segments",
            "truncated",
            "unmapped_reasons"
        ]
    );
    assert_eq!(json["truncated"], false);
    let mut row: Vec<&str> = json["rows"][0]
        .as_object()
        .unwrap()
        .keys()
        .map(String::as_str)
        .collect();
    row.sort();
    assert_eq!(row, ["class", "located"]);
    assert_eq!(json["rows"][0]["class"]["class"], "no_location");
    let mut seg: Vec<&str> = json["segments"][0]
        .as_object()
        .unwrap()
        .keys()
        .map(String::as_str)
        .collect();
    seg.sort();
    assert_eq!(seg, ["exclusive", "inclusive"]);
}

const PROP_SRC: &str = "struct P { a: i32 }\nfn triple(x: i32) -> i32 { x * 3 }\nxs = range(0, 3)\nxs.return\nselect_all(range(0, 10).map(triple), range(10, 20)).return";

fn prop_program() -> GeneratedProgram {
    marigold_generate(PROP_SRC).unwrap()
}

fn arb_listing() -> impl Strategy<Value = String> {
    let lines = prop_program().rust.matches('\n').count() + 3;
    let step = prop_oneof![
        4 => Just("\tnop\n".to_string()),
        6 => (1u32..5, 0..lines, 0u32..90).prop_map(|(f, l, c)| format!("\t.loc {f} {l} {c}\n")),
        1 => Just("sym:\n".to_string()),
    ];
    proptest::collection::vec(step, 0..80).prop_map(|steps| {
        let mut text = String::from("\t.file 1 \"/g\" \"gen.rs\"\n\t.file 2 \"/g\" \"main.rs\"\n\t.file 3 \"/r\" \"lib.rs\"\n");
        for s in steps {
            text.push_str(&s);
        }
        text
    })
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(256))]

    #[test]
    fn any_listing_is_conserved_and_consistent(text in arb_listing()) {
        let program = prop_program();
        let listing = parse(&text);
        let is_generated = |f: &str| f == "/g/gen.rs";
        let remapper = Remapper::new(&program, PROP_SRC, &is_generated);
        let report = AsmMapper::new(&remapper, &|f: &str| f == "/g/main.rs").map(&listing);
        prop_assert_eq!(report.rows.len(), listing.rows.len());
        prop_assert_eq!(report.counts.total(), listing.rows.len());
        let reasons: usize = report.unmapped_reasons.iter().map(|u| u.instructions).sum();
        prop_assert_eq!(reasons, report.counts.generated_unmapped);
        let exclusive: usize = report.segments.iter().map(|s| s.exclusive).sum();
        prop_assert_eq!(exclusive, report.counts.mapped);
        for (i, count) in report.segments.iter().enumerate() {
            let children: usize = program.map.children(i).iter().map(|&c| report.segments[c].inclusive).sum();
            prop_assert_eq!(count.inclusive, count.exclusive + children);
            let one = report.for_segments(&program, &[i]);
            prop_assert_eq!((one.exclusive, one.inclusive), (count.exclusive, count.inclusive));
            let runs: usize = report.runs(&listing, &program, i, true).iter().map(|r| r.instructions()).sum();
            prop_assert_eq!(runs, count.inclusive);
        }
        let doc = AsmDocument::new(&listing, &report, &program, PROP_SRC, None, None, &|_| None);
        prop_assert_eq!(doc.totals.total(), listing.rows.len());
        let shown: usize = doc.segments.iter().map(|s| s.exclusive).sum();
        prop_assert_eq!(shown, report.counts.mapped);
        let lines = report.viewer_lines(&listing, &program);
        prop_assert_eq!(lines.iter().filter(|l| l.generated.is_some()).count(), report.counts.mapped);
    }
}

#[test]
fn a_run_ends_where_the_symbol_does_even_when_the_segment_goes_on() {
    let src = "range(0, 5).map(double).return";
    let program = marigold_generate(src).unwrap();
    let at = program.map.segments()[1].generated.start;
    let (line, column) = position(&program, at);
    let text = format!(
        "f:\n\t.file 1 \"/g\" \"gen.rs\"\n\t.loc 1 {line} {column}\n\tnop\n\tnop\ng:\n\tnop\n\tnop\n\tnop\n"
    );
    let listing = parse(&text);
    let (report, _) = map_hand(&program, src, &text);
    assert_eq!(report.counts.mapped, 5);
    let segment = (0..report.segments.len())
        .find(|&i| report.segments[i].exclusive == 5)
        .unwrap();
    let runs = report.runs(&listing, &program, segment, false);
    let sizes: Vec<usize> = runs.iter().map(|r| r.instructions()).collect();
    assert_eq!(sizes, [2, 3]);
    let document = AsmDocument::new(&listing, &report, &program, src, None, None, &|_| None);
    let shown = document
        .segments
        .iter()
        .find(|s| s.segment == segment)
        .unwrap();
    let names: Vec<(Option<&str>, usize)> = shown
        .runs
        .iter()
        .map(|r| (r.symbol.as_deref(), r.instructions))
        .collect();
    assert_eq!(names, [(Some("f"), 2), (Some("g"), 3)]);
}

#[test]
fn the_document_lists_why_generated_rows_are_unmapped() {
    let mut reasons = 0;
    for f in fixtures() {
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let doc = AsmDocument::new(
            &listing,
            &report,
            &f.program,
            &f.source,
            None,
            None,
            &|_| None,
        );
        let from_doc: Vec<UnmappedCount> = doc.unmapped_reasons.clone();
        assert_eq!(from_doc, report.unmapped_reasons, "{}", f.name);
        assert_eq!(
            from_doc.iter().map(|u| u.instructions).sum::<usize>(),
            doc.totals.generated_unmapped,
            "{}",
            f.name
        );
        reasons += from_doc.len();
    }
    assert!(reasons > 10, "{reasons}");
}

const NEST_SRC: &str = "fn triple(x: i32) -> i32 { x * 3 }\nselect_all(range(0, 10).map(triple), range(10, 20)).return";

fn map_listing(
    program: &GeneratedProgram,
    src: &str,
    text: &str,
) -> (AsmListing<'static>, AsmReport) {
    let text: &'static str = Box::leak(text.to_string().into_boxed_str());
    let listing = parse(text);
    let is_generated = |f: &str| f == "/g/gen.rs";
    let remapper = Remapper::new(program, src, &is_generated);
    let report = AsmMapper::new(&remapper, &|f: &str| f == "/g/main.rs").map(&listing);
    (listing, report)
}

fn depth(program: &GeneratedProgram, mut i: usize) -> usize {
    let mut d = 0;
    while let Some(p) = program.map.parent(i) {
        i = p;
        d += 1;
    }
    d
}

fn deepest(program: &GeneratedProgram) -> usize {
    (0..program.map.segments().len())
        .max_by_key(|&i| (depth(program, i), i))
        .unwrap()
}

fn innermost_at(program: &GeneratedProgram, byte: usize) -> Option<usize> {
    let segments = program.map.segments();
    (0..segments.len())
        .filter(|&i| segments[i].generated.start <= byte && byte < segments[i].generated.end)
        .min_by_key(|&i| {
            (
                segments[i].generated.end - segments[i].generated.start,
                std::cmp::Reverse(i),
            )
        })
}

#[test]
fn the_document_contents_are_exact_for_a_hand_written_listing() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let deepest = deepest(&program);
    let parent = program.map.parent(deepest).unwrap();
    let (l, c) = position(&program, program.map.segments()[deepest].generated.start);
    let text = format!(
        "\t.file 1 \"/g\" \"gen.rs\"\nfirst:\n\t.loc 1 {l} {c}\n\tmovl $1, %eax\n\taddl $2, %eax\nsecond:\n\tretq\n\t.loc 1 {l} {c}\n\tnop\n"
    );
    let (listing, report) = map_listing(&program, NEST_SRC, &text);
    assert_eq!(report.counts.mapped, 4);
    let doc = AsmDocument::new(
        &listing,
        &report,
        &program,
        NEST_SRC,
        Some("tgt"),
        Some("debug"),
        &|s| Some(format!("<{s}>")),
    );
    assert_eq!(doc.profile.as_deref(), Some("debug"));
    assert_eq!(doc.target.as_deref(), Some("tgt"));
    assert!(!doc.truncated);
    let listed: Vec<usize> = doc.segments.iter().map(|s| s.segment).collect();
    assert!(
        listed.contains(&parent),
        "a segment whose instructions are all in descendants is listed: {listed:?}"
    );
    let shown_parent = doc.segments.iter().find(|s| s.segment == parent).unwrap();
    assert_eq!((shown_parent.exclusive, shown_parent.inclusive), (0, 4));
    assert!(shown_parent.runs.is_empty());
    let seg = doc.segments.iter().find(|s| s.segment == deepest).unwrap();
    assert_eq!(seg.runs.len(), 2);
    let r0 = &seg.runs[0];
    assert_eq!(r0.symbol.as_deref(), Some("first"));
    assert_eq!(r0.demangled.as_deref(), Some("<first>"));
    assert_eq!((r0.first_line, r0.last_line), (4, 5));
    assert_eq!(r0.text, ["movl $1, %eax", "addl $2, %eax"]);
    assert_eq!(r0.precision, Precision::Segment);
    let r1 = &seg.runs[1];
    assert_eq!(r1.symbol.as_deref(), Some("second"));
    assert_eq!((r1.first_line, r1.last_line, r1.instructions), (7, 9, 2));
    assert_eq!(r1.text, ["retq", "nop"]);
    let names: Vec<(&str, Option<&str>, usize, usize)> = doc
        .symbols
        .iter()
        .map(|s| {
            (
                s.name.as_str(),
                s.demangled.as_deref(),
                s.instructions,
                s.mapped,
            )
        })
        .collect();
    assert_eq!(
        names,
        [
            ("first", Some("<first>"), 2, 2),
            ("second", Some("<second>"), 2, 2)
        ]
    );
}

#[test]
fn a_codeview_listing_is_mapped_and_says_so() {
    let src = "range(0, 1).return";
    let program = marigold_generate(src).unwrap();
    let (l, c) = position(&program, program.map.segments()[1].generated.start);
    let text = format!("\t.cv_file 1 \"/g/gen.rs\"\nf:\n\t.cv_loc 0 1 {l} {c}\n\tnop\n");
    let (listing, report) = map_listing(&program, src, &text);
    assert_eq!(listing.dialect, Dialect::CodeView);
    assert_eq!(report.counts.mapped, 1, "{report:?}");
    let doc = AsmDocument::new(&listing, &report, &program, src, None, None, &|_| None);
    let json = serde_json::to_value(&doc).unwrap();
    assert_eq!(json["dialect"], "code_view");
    assert_eq!(json["totals"]["mapped"], 1);
    assert_eq!(json["profile"], Value::Null);
    assert_eq!(json["target"], Value::Null);
}

#[test]
fn reasons_are_counted_per_reason_in_first_seen_order() {
    let src = "range(0, 1).return";
    let program = marigold_generate(src).unwrap();
    let lines = program.rust.matches('\n').count() + 1;
    let text = format!(
        "\t.file 1 \"/g\" \"gen.rs\"\nf:\n\t.loc 1 1 999\n\tnop\n\t.loc 1 {} 1\n\tnop\n\tnop\n\t.loc 1 1 999\n\tnop\n\tnop\n\tnop\n\t.loc 1 {} 1\n\tnop\n",
        lines + 4,
        lines + 4
    );
    let (listing, report) = map_listing(&program, src, &text);
    assert_eq!(
        report.unmapped_reasons,
        [
            UnmappedCount::new(UnmappedReason::InvalidSpan, 4),
            UnmappedCount::new(UnmappedReason::OutsideGeneratedRegion, 3)
        ]
    );
    assert_eq!(report.counts.generated_unmapped, 7);
    let doc = AsmDocument::new(&listing, &report, &program, src, None, None, &|_| None);
    assert_eq!(
        doc.unmapped_reasons, report.unmapped_reasons,
        "same order in the document"
    );
    let json = serde_json::to_value(&report).unwrap();
    assert_eq!(
        json["unmapped_reasons"][0],
        serde_json::json!({"reason": "invalid_span", "instructions": 4}),
        "objects, like the document's"
    );
}

#[test]
fn every_non_mapped_class_is_counted_in_its_own_field() {
    let src = "range(0, 1).return";
    let program = marigold_generate(src).unwrap();
    let text = "\t.file 1 \"/g\" \"gen.rs\"\n\t.file 2 \"/g\" \"main.rs\"\n\t.file 3 \"/r\" \"lib.rs\"\nf:\n\tnop\n\tnop\n\t.loc 9 1 1\n\tnop\n\tnop\n\tnop\n\t.loc 2 5 5\n\tnop\n\tnop\n\tnop\n\tnop\n\t.loc 3 5 5\n\tnop\n\t.loc 3 0 0\n\tnop\n\tnop\n";
    let (_, report) = map_listing(&program, src, text);
    let c = &report.counts;
    assert_eq!(
        (
            c.no_location,
            c.unknown_file,
            c.wrapper,
            c.library,
            c.compiler_generated,
            c.mapped,
            c.generated_unmapped
        ),
        (2, 3, 4, 1, 2, 0, 0)
    );
}

#[test]
fn column_one_is_a_byte_and_file_zero_is_a_file() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let segments = program.map.segments();
    let mut checked = 0;
    for (k, s) in segments.iter().enumerate() {
        let (l, c) = position(&program, s.generated.start);
        if c != 1 {
            continue;
        }
        let text = format!("\t.file 0 \"/g\" \"gen.rs\"\nf:\n\t.loc 0 {l} 1\n\tnop\n");
        let (listing, report) = map_listing(&program, NEST_SRC, &text);
        assert_eq!(listing.rows.len(), 1);
        assert_eq!(
            report.rows[0].class,
            RowClass::Mapped,
            "segment {k} starts at column 1 of line {l}"
        );
        let got = report.rows[0]
            .located
            .as_ref()
            .unwrap()
            .segment
            .as_ref()
            .unwrap()
            .index;
        assert_eq!(
            Some(got),
            innermost_at(&program, s.generated.start),
            "the byte at column 1 belongs to the innermost segment, not to the whole line"
        );
        checked += 1;
    }
    assert!(checked >= 1);
}

#[test]
fn for_segments_takes_any_order_and_ignores_what_is_not_there() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let n = program.map.segments().len();
    let deepest = deepest(&program);
    let mut root = deepest;
    while let Some(p) = program.map.parent(root) {
        root = p;
    }
    let (l, c) = position(&program, program.map.segments()[deepest].generated.start);
    let text = format!("\t.file 1 \"/g\" \"gen.rs\"\nf:\n\t.loc 1 {l} {c}\n\tnop\n\tnop\n\tnop\n");
    let (_, report) = map_listing(&program, NEST_SRC, &text);
    assert_eq!(report.for_segments(&program, &[deepest, root]).inclusive, 3);
    let unsorted = report.for_segments(&program, &[deepest, root, deepest]);
    assert_eq!((unsorted.exclusive, unsorted.inclusive), (3, 3));
    assert_eq!(report.for_segments(&program, &[n]), Default::default());
    assert_eq!(report.for_segments(&program, &[deepest, n]).inclusive, 3);
}

#[test]
fn extreme_query_ranges_do_not_overflow() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let (l, c) = position(&program, program.map.segments()[1].generated.start);
    let text = format!("\t.file 1 \"/g\" \"gen.rs\"\nf:\n\t.loc 1 {l} {c}\n\tnop\n");
    let (listing, report) = map_listing(&program, NEST_SRC, &text);
    let q = ByteRange {
        start: usize::MAX,
        end: usize::MAX,
    };
    assert!(report
        .rows_for_source(&listing, q, SourceMatch::Overlapping)
        .is_empty());
    assert!(report
        .rows_for_source(&listing, q, SourceMatch::Within)
        .is_empty());
    let inverted = ByteRange { start: 10, end: 2 };
    assert!(report
        .rows_for_source(&listing, inverted, SourceMatch::Within)
        .is_empty());
}

#[test]
fn a_run_does_not_cross_from_a_symbol_into_an_unnamed_section() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let (l, c) = position(&program, program.map.segments()[1].generated.start);
    let text = format!(
        "\t.file 1 \"/g\" \"gen.rs\"\n\t.section .text.a,\"ax\",@progbits\nf:\n\t.loc 1 {l} {c}\n\tnop\n\t.section .text.b,\"ax\",@progbits\n\t.loc 1 {l} {c}\n\tnop\n"
    );
    let (listing, report) = map_listing(&program, NEST_SRC, &text);
    assert_eq!(report.counts.mapped, 2);
    assert_eq!(listing.rows[0].symbol, Some(0));
    assert_eq!(listing.rows[1].symbol, None);
    let segment = (0..report.segments.len())
        .find(|&i| report.segments[i].exclusive == 2)
        .unwrap();
    let runs = report.runs(&listing, &program, segment, false);
    assert_eq!(
        runs.iter().map(|r| r.instructions()).collect::<Vec<_>>(),
        [1, 1]
    );
    let doc = AsmDocument::new(&listing, &report, &program, NEST_SRC, None, None, &|_| None);
    let shown = doc.segments.iter().find(|s| s.segment == segment).unwrap();
    assert_eq!(
        shown
            .runs
            .iter()
            .map(|r| (r.symbol.as_deref(), r.instructions))
            .collect::<Vec<_>>(),
        [(Some("f"), 1), (None, 1)]
    );
}

#[test]
fn a_cut_listing_says_so_in_the_report_and_the_document() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let (l, c) = position(&program, program.map.segments()[1].generated.start);
    let short = format!("\t.file 1 \"/g\" \"gen.rs\"\nf:\n\t.loc 1 {l} {c}\n\tnop\n");
    let (listing, report) = map_listing(&program, NEST_SRC, &short);
    assert!(!listing.stats.truncated && !report.truncated);
    let doc = AsmDocument::new(&listing, &report, &program, NEST_SRC, None, None, &|_| None);
    assert!(!doc.truncated);
    assert_eq!(serde_json::to_value(&doc).unwrap()["truncated"], false);

    let long = format!("{short}{}", "#".repeat(MAX_INPUT_BYTES));
    let (listing, report) = map_listing(&program, NEST_SRC, &long);
    assert!(listing.stats.truncated);
    assert_eq!(report.counts.mapped, 1, "what was read is mapped");
    assert_eq!(report.rows.len(), listing.rows.len());
    assert!(report.truncated);
    let doc = AsmDocument::new(&listing, &report, &program, NEST_SRC, None, None, &|_| None);
    assert!(doc.truncated);
    let json = serde_json::to_value(&doc).unwrap();
    assert_eq!(json["truncated"], true);
    assert_eq!(serde_json::to_value(&report).unwrap()["truncated"], true);
}

#[test]
fn the_document_says_what_the_parser_did_not_understand() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let text = "\t.file 1 \"/g\" \"gen.rs\"\nf:\n\t.loc 1 zz 1\n\tnop\n\t.loc 1 2 3\n\tnop\n";
    let (listing, report) = map_listing(&program, NEST_SRC, text);
    assert_eq!(listing.stats.bad_locs, 1);
    let doc = AsmDocument::new(&listing, &report, &program, NEST_SRC, None, None, &|_| None);
    let json = serde_json::to_value(&doc).unwrap();
    let mut keys: Vec<&str> = json["parse"]
        .as_object()
        .unwrap()
        .keys()
        .map(String::as_str)
        .collect();
    keys.sort();
    assert_eq!(
        keys,
        [
            "bad_files",
            "bad_locs",
            "conflicting_files",
            "lines",
            "locs",
            "unrecognized_lines"
        ]
    );
    assert_eq!(json["parse"]["bad_locs"], 1);
    assert_eq!(json["parse"]["locs"], listing.stats.locs);
    assert_eq!(json["parse"]["lines"], listing.stats.lines);
    assert_eq!(json["parse"]["bad_files"], 0);
}

#[test]
fn every_parse_counter_is_its_own_value_and_problems_are_not_a_cut() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let text = "\t.file 1 \"/g\" \"gen.rs\"\n\t.file 1 \"/g\" \"other.rs\"\n\t.file zz \"a\" \"b\"\n\t.file qq \"a\" \"b\"\nf:\n\t.loc 1 zz 1\n\t.loc 1 yy 1\n\t.loc 1 xx 1\n\tnop\n\t.loc 1 5 5\n\tnop\n%%\n!!\n%%\n%%\n";
    let (listing, report) = map_listing(&program, NEST_SRC, text);
    let doc = AsmDocument::new(&listing, &report, &program, NEST_SRC, None, None, &|_| None);
    let json = serde_json::to_value(&doc).unwrap();
    assert_eq!(json["parse"]["bad_locs"], 3);
    assert_eq!(json["parse"]["bad_files"], 2);
    assert_eq!(json["parse"]["conflicting_files"], 1);
    assert_eq!(json["parse"]["unrecognized_lines"], 4);
    assert_eq!(json["parse"]["locs"], 1);
    assert_eq!(json["parse"]["lines"], text.lines().count());
    assert_eq!(
        json["truncated"], false,
        "problems in the text are not a cut"
    );
    assert!(!report.truncated);
    assert!(!listing.stats.truncated);
}

#[test]
fn a_module_name_file_directive_does_not_touch_the_file_table() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let (l, c) = position(&program, program.map.segments()[1].generated.start);
    let plain = format!("\t.file 1 \"/g\" \"gen.rs\"\nf:\n\t.loc 1 {l} {c}\n\tnop\n");
    let named =
        format!("\t.file 1 \"/g\" \"gen.rs\"\n\t.file \"module\"\nf:\n\t.loc 1 {l} {c}\n\tnop\n");
    let (plain_listing, plain_report) = map_listing(&program, NEST_SRC, &plain);
    let (named_listing, named_report) = map_listing(&program, NEST_SRC, &named);
    assert_eq!(named_listing.files.len(), 1);
    assert_eq!(named_listing.stats.bad_files, 0);
    assert_eq!(named_listing.stats.conflicting_files, 0);
    assert_eq!(plain_listing.rows.len(), 1);
    assert_eq!(named_listing.rows.len(), 1);
    assert_eq!(named_report.rows[0].class, plain_report.rows[0].class);
    assert_eq!(named_report.counts, plain_report.counts);
    assert!(named_listing.rows[0].loc.is_some());
    assert_eq!(named_report.rows[0].class, RowClass::Mapped);

    let between =
        format!("\t.file 1 \"/g\" \"gen.rs\"\nf:\n\t.loc 1 {l} {c}\n\t.file \"module\"\n\tnop\n");
    let (between_listing, between_report) = map_listing(&program, NEST_SRC, &between);
    assert_eq!(between_listing.rows.len(), 1);
    assert_eq!(
        between_listing.rows[0].loc, plain_listing.rows[0].loc,
        "a module directive between a .loc and its instruction keeps the .loc"
    );
    assert_eq!(between_report.rows[0].class, RowClass::Mapped);
}

#[test]
fn a_cut_listing_without_a_mapped_row_is_still_a_cut_document() {
    let program = marigold_generate(NEST_SRC).unwrap();
    let long = format!(
        "\t.file 1 \"/g\" \"gen.rs\"\nf:\n\tnop\n{}",
        "#".repeat(MAX_INPUT_BYTES)
    );
    let (listing, report) = map_listing(&program, NEST_SRC, &long);
    assert!(listing.stats.truncated);
    assert_eq!(report.counts.mapped, 0);
    assert!(report.truncated);
    let doc = AsmDocument::new(&listing, &report, &program, NEST_SRC, None, None, &|_| None);
    assert!(doc.truncated);
    assert_eq!(serde_json::to_value(&doc).unwrap()["truncated"], true);
}

fn rank(p: Precision) -> u8 {
    match p {
        Precision::Exact => 0,
        Precision::Segment => 1,
        _ => 2,
    }
}

#[test]
fn the_document_of_a_real_listing_says_what_its_rows_say() {
    let mut runs_seen = 0;
    for f in fixtures()
        .into_iter()
        .filter(|f| f.name.ends_with(".debug") || f.name.ends_with(".release"))
    {
        let profile = f.name.rsplit('.').next().unwrap();
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let doc = AsmDocument::new(
            &listing,
            &report,
            &f.program,
            &f.source,
            Some("x86_64-unknown-linux-gnu"),
            Some(profile),
            &|s| Some(format!("d:{s}")),
        );
        assert_eq!(doc.dialect, Dialect::Gas);
        assert_eq!(doc.profile.as_deref(), Some(profile));
        assert_eq!(doc.totals, report.counts);
        assert_eq!(doc.symbols.len(), listing.symbols.len());
        for (i, summary) in doc.symbols.iter().enumerate() {
            let sym = &listing.symbols[i];
            let mapped = listing
                .rows
                .iter()
                .zip(&report.rows)
                .filter(|(r, m)| r.symbol == Some(i) && m.class == RowClass::Mapped)
                .count();
            assert_eq!(summary.name, sym.name, "{}", f.name);
            assert_eq!(summary.demangled, Some(format!("d:{}", sym.name)));
            assert_eq!(summary.instructions, sym.instructions);
            assert_eq!(summary.mapped, mapped, "{}: {}", f.name, sym.name);
        }
        let want_listed: Vec<usize> = (0..report.segments.len())
            .filter(|&i| report.segments[i].inclusive > 0)
            .collect();
        let listed: Vec<usize> = doc.segments.iter().map(|s| s.segment).collect();
        assert_eq!(listed, want_listed, "{}", f.name);
        for shown in &doc.segments {
            let rows: Vec<usize> = (0..listing.rows.len())
                .filter(|&i| {
                    report.rows[i].class == RowClass::Mapped
                        && report.rows[i]
                            .located
                            .as_ref()
                            .unwrap()
                            .segment
                            .as_ref()
                            .unwrap()
                            .index
                            == shown.segment
                })
                .collect();
            let mut want: Vec<Vec<usize>> = Vec::new();
            for &r in &rows {
                match want.last_mut() {
                    Some(run)
                        if *run.last().unwrap() + 1 == r
                            && listing.rows[r].symbol == listing.rows[run[0]].symbol =>
                    {
                        run.push(r)
                    }
                    _ => want.push(vec![r]),
                }
            }
            assert_eq!(
                shown.runs.len(),
                want.len(),
                "{}: segment {}",
                f.name,
                shown.segment
            );
            for (run, rows) in shown.runs.iter().zip(&want) {
                runs_seen += 1;
                let first = &listing.rows[rows[0]];
                let last = &listing.rows[*rows.last().unwrap()];
                assert_eq!((run.first_line, run.last_line), (first.line, last.line));
                assert_eq!(run.instructions, rows.len());
                let name = first.symbol.map(|s| listing.symbols[s].name.clone());
                assert_eq!(run.symbol, name);
                assert_eq!(run.demangled, name.map(|n| format!("d:{n}")));
                let texts: Vec<&str> = rows.iter().map(|&r| listing.rows[r].text).collect();
                assert_eq!(run.text, texts);
                let worst = rows
                    .iter()
                    .map(|&r| rank(report.rows[r].located.as_ref().unwrap().precision))
                    .max()
                    .unwrap();
                assert_eq!(rank(run.precision), worst);
            }
        }
    }
    assert!(runs_seen > 100, "{runs_seen}");
}

#[test]
fn a_crlf_program_is_mapped_through_its_own_bytes() {
    let (source, program) = frozen_program("p10_crlf.mg");
    assert!(source.contains("\r\n"));
    let segments = program.map.segments();
    let mut text = String::from("\t.file 1 \"/g\" \"gen.rs\"\nf:\n");
    let mut wanted = Vec::new();
    for (k, s) in segments.iter().enumerate() {
        let Some(inner) = innermost_at(&program, s.generated.start) else {
            continue;
        };
        let (l, c) = position(&program, s.generated.start);
        text.push_str(&format!("\t.loc 1 {l} {c}\n\tnop\n"));
        wanted.push((k, inner));
    }
    let (listing, report) = map_listing(&program, &source, &text);
    assert_eq!(listing.rows.len(), wanted.len());
    assert!(wanted.len() >= 3);
    for (row, (k, inner)) in report.rows.iter().zip(&wanted) {
        assert_eq!(row.class, RowClass::Mapped, "segment {k}");
        let located = row.located.as_ref().unwrap();
        assert_eq!(
            located.segment.as_ref().unwrap().index,
            *inner,
            "segment {k}"
        );
        let range = located.marigold.unwrap().range;
        let own = segments[*inner].source;
        assert!(
            own.start <= range.start && range.end <= own.end,
            "segment {k}"
        );
        assert!(source.is_char_boundary(range.start) && source.is_char_boundary(range.end));
    }
}

#[test]
fn a_statement_node_counts_its_statement_not_itself() {
    let src = "range(0, 5).map(double).return";
    let program = marigold_generate(src).unwrap();
    let nodes = marigold_node_ids(src, "t");
    let join = NodeJoin::new(&program.map, &nodes);
    let output = nodes.last().unwrap();
    let entry = join.segments(&output.id).unwrap();
    assert_eq!(
        entry.precision,
        marigold_grammar::node_join::Precision::Statement
    );
    let map_node = join.segments(&nodes[1].id).unwrap();
    assert_eq!(
        map_node.precision,
        marigold_grammar::node_join::Precision::Exact
    );
    let (l, c) = position(
        &program,
        program.map.segments()[map_node.segments[0]].generated.start,
    );
    let text = format!("\t.file 1 \"/g\" \"gen.rs\"\nf:\n\t.loc 1 {l} {c}\n\tnop\n\tnop\n\tnop\n");
    let (_, report) = map_listing(&program, src, &text);
    let own = report.for_segments(&program, &map_node.segments);
    assert_eq!((own.exclusive, own.inclusive), (3, 3));
    let statement = report.for_segments(&program, &entry.segments);
    assert_eq!(
        statement.inclusive, 3,
        "the output node has no code of its own: its count is its statement's, which holds the map"
    );
    assert_eq!(statement.exclusive, 0);
}

fn overlaps(line: &std::ops::Range<usize>, focus: &std::ops::Range<usize>) -> bool {
    line.start < focus.end && line.end > focus.start
}

#[test]
fn the_page_marks_the_segment_its_descendants_and_the_segments_around_it() {
    let (mut extra_total, mut compared) = (0, 0);
    for f in fixtures()
        .into_iter()
        .filter(|f| f.name.ends_with(".debug") || f.name.ends_with(".release"))
    {
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let lines = report.viewer_lines(&listing, &f.program);
        let ranges: Vec<Option<std::ops::Range<usize>>> = lines
            .iter()
            .map(|l| l.generated.as_ref().map(|g| g.start..g.end))
            .collect();
        for (s, segment) in f.program.map.segments().iter().enumerate() {
            let focus = segment.generated.start..segment.generated.end;
            let marked: BTreeSet<usize> = (0..lines.len())
                .filter(|&i| ranges[i].as_ref().is_some_and(|r| overlaps(r, &focus)))
                .collect();
            let exact: BTreeSet<usize> = report
                .runs(&listing, &f.program, s, true)
                .iter()
                .flat_map(|r| r.first_row..=r.last_row)
                .collect();
            assert_eq!(exact.len(), report.segments[s].inclusive);
            assert!(
                exact.is_subset(&marked),
                "{}: segment {s}: every instruction of the segment and its descendants is marked",
                f.name
            );
            let inside = subtree(&f.program, s);
            for &row in marked.difference(&exact) {
                let owner = report.rows[row]
                    .located
                    .as_ref()
                    .unwrap()
                    .segment
                    .as_ref()
                    .unwrap()
                    .index;
                assert!(
                    !inside.contains(&owner) && {
                        let mut at = Some(s);
                        let mut found = false;
                        while let Some(a) = at {
                            found |= a == owner;
                            at = f.program.map.parent(a);
                        }
                        found
                    },
                    "{}: segment {s}: row {row} is marked but belongs to segment {owner}, which is neither inside nor around it",
                    f.name
                );
                extra_total += 1;
            }
            compared += 1;
        }
    }
    assert!(compared > 100);
    assert!(
        extra_total > 0,
        "the documented superset exists: enclosing segments' instructions are marked too"
    );
}

#[test]
fn a_line_only_location_is_placed_by_the_text_of_the_line() {
    let (mut mapped, mut glue, mut several) = (0, 0, 0);
    for f in fixtures() {
        let listing = parse(&f.asm);
        let report = report(&f, &listing);
        let rust = &f.program.rust;
        let segments = f.program.map.segments();
        let mut starts = vec![0usize];
        starts.extend(rust.match_indices('\n').map(|(i, _)| i + 1));
        for (row, m) in listing.rows.iter().zip(&report.rows) {
            let Some(loc) = row.loc else { continue };
            let in_generated = listing.file(loc.file).is_some_and(|x| x.path == GENERATED);
            if !in_generated || loc.column != 0 || loc.line == 0 {
                continue;
            }
            let Some(&start) = starts.get(loc.line as usize - 1) else {
                continue;
            };
            let line = rust[start..].split('\n').next().unwrap();
            let end = start + line.strip_suffix('\r').unwrap_or(line).len();
            let overlapping: Vec<usize> = (0..segments.len())
                .filter(|&i| {
                    start < end
                        && segments[i].generated.start < end
                        && segments[i].generated.end > start
                })
                .collect();
            let expressions: BTreeSet<usize> = overlapping
                .iter()
                .map(|&i| segments[i].expr_index)
                .collect();
            let width = |i: usize| segments[i].source.end - segments[i].source.start;
            if overlapping.is_empty() {
                assert_eq!(
                    m.class,
                    RowClass::GeneratedUnmapped {
                        reason: UnmappedReason::Glue
                    },
                    "{}: line {}",
                    f.name,
                    loc.line
                );
                glue += 1;
            } else if expressions.len() > 1 {
                assert_eq!(
                    m.class,
                    RowClass::GeneratedUnmapped {
                        reason: UnmappedReason::MultipleExpressions
                    },
                    "{}: line {}",
                    f.name,
                    loc.line
                );
                several += 1;
            } else {
                assert_eq!(m.class, RowClass::Mapped, "{}: line {}", f.name, loc.line);
                let got = m.located.as_ref().unwrap().segment.as_ref().unwrap().index;
                let holder = (0..segments.len())
                    .filter(|&i| {
                        segments[i].generated.start <= start && end <= segments[i].generated.end
                    })
                    .min_by_key(|&i| {
                        (
                            segments[i].generated.end - segments[i].generated.start,
                            std::cmp::Reverse(i),
                        )
                    });
                match holder {
                    Some(h) => assert_eq!(got, h, "{}: line {}", f.name, loc.line),
                    None => {
                        let widest = overlapping.iter().map(|&i| width(i)).max().unwrap();
                        assert_eq!(
                            width(got),
                            widest,
                            "{}: line {}: no segment holds the line, so the widest one is used",
                            f.name,
                            loc.line
                        );
                    }
                }
                mapped += 1;
            }
        }
    }
    assert!(
        mapped >= 15 && glue >= 15,
        "{mapped} mapped, {glue} glue, {several} several"
    );
}
