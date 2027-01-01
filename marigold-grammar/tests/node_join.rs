//! `NodeJoin`: node ids to the segments of a source map and back.
//!
//! The expected join is derived from the pest parse tree (`common::expected_nested`), never
//! from the join or the map under test. Without the `otel` feature the plain map is joined;
//! with it, the instrumented map is joined too and checked against the node ids that the
//! generated code itself names after each part.

mod common;

use common::programs::{Opts, PROGRAMS};
use common::shape::{depth, is_input};
use common::strategies::{arb_program2, WHITESPACE_VARIANTS};
use common::{corpus, expected_nested, Exp};
use marigold_grammar::diagnostics::ByteRange;
use marigold_grammar::node_ids::{NodeId, NodeInfo, NodeKind};
use marigold_grammar::node_join::{NodeJoin, Precision};
use marigold_grammar::source_map::{GeneratedProgram, Segment, SegmentKind as K, SourceMap};
use marigold_grammar::{marigold_generate, marigold_node_ids};
use proptest::prelude::*;

const PROGRAM: &str = "demo";

struct Case {
    label: String,
    src: String,
    nodes: Vec<NodeInfo>,
    g: GeneratedProgram,
    join: NodeJoin,
}

fn case(label: &str, src: &str, nodes: Vec<NodeInfo>, g: GeneratedProgram) -> Case {
    let join = NodeJoin::new(&g.map, &nodes);
    Case {
        label: label.to_string(),
        src: src.to_string(),
        nodes,
        g,
        join,
    }
}

fn plain_case(label: &str, src: &str) -> Option<Case> {
    let g = marigold_generate(src).ok()?;
    Some(case(label, src, marigold_node_ids(src, PROGRAM), g))
}

#[cfg(feature = "otel")]
fn instrumented_case(label: &str, src: &str, opts: Opts) -> Option<Case> {
    let options = opts.options();
    let g = marigold_grammar::marigold_generate_instrumented(src, &options).ok()?;
    Some(case(
        &format!("{label} (instrumented)"),
        src,
        marigold_node_ids(src, &options.id_namespace()),
        g,
    ))
}

fn all_sources() -> Vec<(String, String, Opts)> {
    let mut all: Vec<(String, String, Opts)> = PROGRAMS
        .iter()
        .map(|(n, s, o)| (n.to_string(), s.to_string(), *o))
        .collect();
    for (i, src) in WHITESPACE_VARIANTS.iter().enumerate() {
        all.push((format!("whitespace_{i}"), src.to_string(), Opts::Plain));
    }
    for path in corpus() {
        let text = std::fs::read_to_string(&path).unwrap();
        all.push((path.display().to_string(), text, Opts::Plain));
    }
    all
}

fn cases(src: &str, label: &str, opts: Opts) -> Vec<Case> {
    let mut v = Vec::new();
    v.extend(plain_case(label, src));
    #[cfg(feature = "otel")]
    v.extend(instrumented_case(label, src, opts));
    let _ = opts;
    v
}

fn trim_blanks(text: &str) -> &str {
    text.trim_end_matches([' ', '\t', '\r', '\n'])
}

struct Expected {
    precision: Precision,
    parts: Vec<(K, ByteRange)>,
    statement: Option<K>,
}

fn stream_statement_kind(exps: &[Exp], expr_index: usize) -> Option<K> {
    exps.iter()
        .filter(|e| e.expr_index == expr_index)
        .filter_map(|e| e.path.first().copied())
        .find(|k| {
            matches!(
                k,
                K::StreamVariable | K::ReturningStream | K::NonReturningStream
            )
        })
}

fn expected_for(src: &str, exps: &[Exp], node: &NodeInfo) -> Option<Expected> {
    let statement = stream_statement_kind(exps, node.expr_index)?;
    let direct: Vec<&Exp> = exps
        .iter()
        .filter(|e| e.expr_index == node.expr_index && e.path == [statement])
        .collect();
    let mut chain: Vec<&Exp> = direct
        .iter()
        .copied()
        .filter(|e| e.kind != K::OutputWriteFile)
        .collect();
    chain.sort_by_key(|e| e.source.start);
    let writes: Vec<&Exp> = direct
        .iter()
        .copied()
        .filter(|e| e.kind == K::OutputWriteFile)
        .collect();
    Some(match node.kind {
        NodeKind::Input | NodeKind::StreamFunction => {
            let part = chain[node.ordinal];
            assert_eq!(is_input(part.kind), node.kind == NodeKind::Input);
            assert_eq!(
                node.range, part.source,
                "an input or stream function node and its part cover the same source: {:?} {src:?}",
                node
            );
            Expected {
                precision: Precision::Exact,
                parts: vec![(part.kind, part.source)],
                statement: Some(statement),
            }
        }
        NodeKind::Output if writes.len() == 2 => {
            assert_eq!(node.ordinal, chain.len());
            for w in &writes {
                assert_eq!(node.range, w.source, "{src:?}");
            }
            Expected {
                precision: Precision::Exact,
                parts: writes.iter().map(|w| (w.kind, w.source)).collect(),
                statement: Some(statement),
            }
        }
        NodeKind::Output => {
            assert_eq!(node.ordinal, chain.len());
            assert_eq!(&src[node.range.start..node.range.end], "return");
            Expected {
                precision: Precision::Statement,
                parts: Vec::new(),
                statement: Some(statement),
            }
        }
        NodeKind::VariableDeclaration => {
            assert_eq!(statement, K::StreamVariable);
            Expected {
                precision: Precision::Exact,
                parts: Vec::new(),
                statement: Some(statement),
            }
        }
        _ => return None,
    })
}

fn statement_index(map: &SourceMap, expr_index: usize, kinds: &[K]) -> Option<usize> {
    let found: Vec<usize> = (0..map.segments().len())
        .filter(|&i| {
            let s = &map.segments()[i];
            map.parent(i).is_none() && s.expr_index == expr_index && kinds.contains(&s.kind)
        })
        .collect();
    assert!(
        found.len() <= 1,
        "one statement of these kinds per expression"
    );
    found.first().copied()
}

fn check_forward(c: &Case) {
    let segs = c.g.map.segments();
    let exps = expected_nested(&c.src).unwrap();
    let ctx = || format!("{} {:?}", c.label, c.src);
    let mut exact_nodes = 0;
    for node in &c.nodes {
        let got = c.join.segments(&node.id);
        let Some(want) = expected_for(&c.src, &exps, node) else {
            assert!(got.is_none(), "{:?} {}", node, ctx());
            continue;
        };
        let got = got.unwrap_or_else(|| panic!("no entry for {node:?} {}", ctx()));
        assert_eq!(got.precision, want.precision, "{node:?} {}", ctx());
        assert!(
            got.segments.windows(2).all(|w| w[0] < w[1]),
            "ascending {}",
            ctx()
        );
        let statement = statement_index(
            &c.g.map,
            node.expr_index,
            &[K::StreamVariable, K::ReturningStream, K::NonReturningStream],
        )
        .unwrap();
        assert_eq!(segs[statement].kind, want.statement.unwrap());
        match want.precision {
            Precision::Statement => assert_eq!(got.segments, vec![statement], "{node:?} {}", ctx()),
            _ if node.kind == NodeKind::VariableDeclaration => {
                assert_eq!(got.segments, vec![statement], "{}", ctx());
                let s = &segs[statement];
                assert_eq!(s.source.start, node.range.start);
                assert_eq!(
                    trim_blanks(&c.src[node.range.start..node.range.end]).len(),
                    s.source.end - s.source.start,
                    "a declaration node differs from its segment only by trailing blanks {}",
                    ctx()
                );
            }
            _ => {
                exact_nodes += 1;
                let parts: Vec<(K, ByteRange)> = got
                    .segments
                    .iter()
                    .map(|&i| (segs[i].kind, segs[i].source))
                    .collect();
                assert_eq!(parts, want.parts, "{node:?} {}", ctx());
                for &i in &got.segments {
                    assert_eq!(c.g.map.parent(i), Some(statement), "{}", ctx());
                    assert_eq!(segs[i].expr_index, node.expr_index);
                }
            }
        }
    }
    let leaves = segs
        .iter()
        .enumerate()
        .filter(|(i, s)| {
            c.g.map.parent(*i).is_some_and(|p| {
                matches!(
                    segs[p].kind,
                    K::StreamVariable | K::ReturningStream | K::NonReturningStream
                )
            }) && s.kind != K::OutputWriteFile
        })
        .count();
    let writes = segs.iter().filter(|s| s.kind == K::OutputWriteFile).count() / 2;
    assert_eq!(
        exact_nodes,
        leaves + writes,
        "every part of a stream is joined to one node {}",
        ctx()
    );
}

fn naive_enclosing(c: &Case, i: usize) -> Option<usize> {
    let segs = c.g.map.segments();
    let owned = |j: usize| -> Option<usize> {
        c.nodes.iter().position(|n| {
            c.join
                .segments(&n.id)
                .is_some_and(|s| s.precision == Precision::Exact && s.segments.contains(&j))
        })
    };
    let mut at = Some(i);
    while let Some(j) = at {
        if let Some(n) = owned(j) {
            return Some(n);
        }
        if segs[j].kind == K::StreamVariableRunner {
            return c.nodes.iter().position(|n| {
                n.kind == NodeKind::VariableDeclaration && n.expr_index == segs[j].expr_index
            });
        }
        let (a, b) = (segs[j].generated.start, segs[j].generated.end);
        at = (0..segs.len())
            .filter(|&k| k != j && segs[k].generated.start <= a && b <= segs[k].generated.end)
            .min_by_key(|&k| segs[k].generated.end - segs[k].generated.start);
    }
    None
}

fn check_reverse(c: &Case) {
    let segs = c.g.map.segments();
    let ctx = || format!("{} {:?}", c.label, c.src);
    for node in c.nodes.iter() {
        if let Some(entry) = c.join.segments(&node.id) {
            for &i in &entry.segments {
                match entry.precision {
                    Precision::Exact => {
                        assert_eq!(c.join.node_for_segment(i), Some(node), "{}", ctx())
                    }
                    _ => assert_ne!(c.join.node_for_segment(i), Some(node), "{}", ctx()),
                }
            }
        }
    }
    for (i, segment) in segs.iter().enumerate() {
        let want = naive_enclosing(c, i).map(|n| &c.nodes[n]);
        assert_eq!(
            c.join.enclosing_node(i),
            want,
            "enclosing node of {i}: {segment:?} {}",
            ctx()
        );
        if let Some(owner) = c.join.node_for_segment(i) {
            assert_eq!(c.join.enclosing_node(i), Some(owner));
            let entry = c.join.segments(&owner.id).unwrap();
            assert_eq!(entry.precision, Precision::Exact);
            assert!(entry.segments.contains(&i));
        }
    }
    assert_eq!(c.join.node_for_segment(segs.len()), None);
    assert_eq!(c.join.node_for_segment(usize::MAX), None);
    assert_eq!(c.join.enclosing_node(usize::MAX), None);

    let limit = c.g.rust.len();
    let offsets: Vec<usize> = if limit <= 4_000 {
        (0..=limit).collect()
    } else {
        let mut v: Vec<usize> = segs
            .iter()
            .flat_map(|s| [s.generated.start, s.generated.end])
            .flat_map(|e| [e.wrapping_sub(1), e, e + 1])
            .filter(|o| *o <= limit)
            .collect();
        v.sort_unstable();
        v.dedup();
        v
    };
    for off in offsets {
        let innermost = segs
            .iter()
            .enumerate()
            .filter(|(_, s)| s.generated.start <= off && off < s.generated.end)
            .min_by_key(|(_, s)| s.generated.end - s.generated.start)
            .map(|(i, _)| i);
        let want = innermost
            .and_then(|i| naive_enclosing(c, i))
            .map(|n| &c.nodes[n]);
        assert_eq!(
            c.join.node_for_generated(off),
            want,
            "offset {off} {}",
            ctx()
        );
    }
    assert_eq!(c.join.node_for_generated(usize::MAX), None);
}

fn check_ids(c: &Case) {
    let mut seen = std::collections::HashSet::new();
    for node in &c.nodes {
        assert!(
            seen.insert(node.id.clone()),
            "node ids are unique {}",
            c.label
        );
    }
    assert_eq!(c.join.nodes(), c.nodes.as_slice());
    let foreign = marigold_node_ids(&c.src, "another_program");
    for node in foreign {
        assert!(c.join.segments(&node.id).is_none(), "{}", c.label);
    }
}

fn check_all(c: &Case) {
    check_ids(c);
    check_forward(c);
    check_reverse(c);
    #[cfg(feature = "otel")]
    if c.label.ends_with("(instrumented)") {
        check_embedded(c);
    }
}

#[cfg(feature = "otel")]
fn check_embedded(c: &Case) {
    use common::otel_programs::metas_in;
    let segs = c.g.map.segments();
    let ctx = || format!("{} {:?}", c.label, c.src);
    for node in &c.nodes {
        let Some(entry) = c.join.segments(&node.id) else {
            continue;
        };
        let tail = |from: usize, statement: usize| &c.g.rust[from..segs[statement].generated.end];
        match (node.kind, entry.precision) {
            (NodeKind::VariableDeclaration, _) => {
                let text = &c.g.rust[segs[entry.segments[0]].generated.start
                    ..segs[entry.segments[0]].generated.end];
                assert!(
                    !text.contains(node.id.as_str()),
                    "a declaration is not instrumented {}",
                    ctx()
                );
            }
            (NodeKind::Input | NodeKind::StreamFunction, Precision::Exact) => {
                let leaf = &segs[entry.segments[0]];
                let statement = c.g.map.parent(entry.segments[0]).unwrap();
                let first = metas_in(tail(leaf.generated.end, statement))
                    .into_iter()
                    .next()
                    .unwrap();
                assert_eq!(
                    first.id,
                    node.id.as_str(),
                    "the adapter that closes this part names its node {}",
                    ctx()
                );
                assert_eq!((first.start, first.end), (node.range.start, node.range.end));
            }
            (NodeKind::Output, Precision::Exact) => {
                let (_, postfix) = (entry.segments[0], entry.segments[1]);
                let statement = c.g.map.parent(postfix).unwrap();
                let after = metas_in(tail(segs[postfix].generated.end, statement));
                assert_eq!(after.len(), 1, "{}", ctx());
                assert_eq!(after[0].id, node.id.as_str(), "{}", ctx());
            }
            (NodeKind::Output, Precision::Statement) => {
                let statement = entry.segments[0];
                let all = metas_in(
                    &c.g.rust[segs[statement].generated.start..segs[statement].generated.end],
                );
                assert_eq!(
                    all.last().unwrap().id,
                    node.id.as_str(),
                    "a return is the last node named {}",
                    ctx()
                );
            }
            other => panic!("unexpected join {other:?} {}", ctx()),
        }
    }
}

#[test]
fn the_join_matches_the_parse_tree_oracle_for_every_corpus_program() {
    let mut checked = 0;
    let mut instrumented = 0;
    for (label, src, opts) in all_sources() {
        for c in cases(&src, &label, opts) {
            std::panic::catch_unwind(|| check_all(&c))
                .unwrap_or_else(|_| panic!("join check failed for {}: {:?}", c.label, c.src));
            checked += 1;
            instrumented += usize::from(c.label.ends_with("(instrumented)"));
        }
    }
    assert!(checked >= 80, "only {checked} cases checked");
    assert_eq!(instrumented > 0, cfg!(feature = "otel"));
}

#[test]
fn j01_unnamed_chain() {
    let src = "range(0, 5).map(double).filter(is_even).return";
    let c = plain_case("j01", src).unwrap();
    let id = |n: usize| c.nodes[n].id.clone();
    let part = |n: usize| {
        let e = c.join.segments(&id(n)).unwrap();
        assert_eq!(e.precision, Precision::Exact);
        let s = &c.g.map.segments()[e.segments[0]];
        (s.kind, &src[s.source.start..s.source.end])
    };
    assert_eq!(part(0), (K::InputRange, "range(0, 5)"));
    assert_eq!(part(1), (K::StreamMap, "map(double)"));
    assert_eq!(part(2), (K::StreamFilter, "filter(is_even)"));
    let out = c.join.segments(&id(3)).unwrap();
    assert_eq!(out.precision, Precision::Statement);
    assert_eq!(c.g.map.segments()[out.segments[0]].kind, K::ReturningStream);
    assert_eq!(c.nodes.len(), 4);
}

#[test]
fn j02_write_file_output_has_two_exact_segments_prefix_first() {
    let src = "range(0, 3).map(f).write_file(\"o.csv\", csv)";
    let c = plain_case("j02", src).unwrap();
    let out = c.join.segments(&c.nodes[2].id).unwrap();
    assert_eq!(out.precision, Precision::Exact);
    assert_eq!(out.segments.len(), 2);
    let segs = c.g.map.segments();
    assert!(segs[out.segments[0]].generated.end <= segs[out.segments[1]].generated.start);
    assert!(
        c.g.rust[segs[out.segments[0]].generated.start..segs[out.segments[0]].generated.end]
            .contains("File::create")
    );
    for &i in &out.segments {
        assert_eq!(
            &src[segs[i].source.start..segs[i].source.end],
            "write_file(\"o.csv\", csv)"
        );
        assert_eq!(c.join.node_for_segment(i), Some(&c.nodes[2]));
    }
}

#[test]
fn j03_named_streams_join_the_variable_read_and_the_declaration() {
    let src = "x = range(0, 3).map(f)\ny = x.permutations(2)\nx.filter(g).return";
    let c = plain_case("j03", src).unwrap();
    let segs = c.g.map.segments();
    let kind_of = |node: &NodeInfo| {
        let e = c.join.segments(&node.id).unwrap();
        (e.precision, segs[e.segments[0]].kind)
    };
    let by = |kind: NodeKind, expr: usize, ordinal: usize| {
        c.nodes
            .iter()
            .find(|n| n.kind == kind && n.expr_index == expr && n.ordinal == ordinal)
            .unwrap()
    };
    assert_eq!(
        kind_of(by(NodeKind::VariableDeclaration, 0, 0)),
        (Precision::Exact, K::StreamVariable)
    );
    assert_eq!(
        kind_of(by(NodeKind::Input, 1, 0)),
        (Precision::Exact, K::InputVariable)
    );
    assert_eq!(
        kind_of(by(NodeKind::StreamFunction, 1, 1)),
        (Precision::Exact, K::StreamPermutations)
    );
    assert_eq!(
        kind_of(by(NodeKind::Input, 2, 0)),
        (Precision::Exact, K::InputVariable)
    );
    assert_eq!(
        kind_of(by(NodeKind::Output, 2, 2)),
        (Precision::Statement, K::ReturningStream)
    );
}

#[test]
fn j04_a_stream_variable_runner_belongs_to_the_declaration_node() {
    let src = "x = range(0, 3)\nx.return";
    let c = plain_case("j04", src).unwrap();
    let runner =
        c.g.map
            .segments()
            .iter()
            .position(|s| s.kind == K::StreamVariableRunner)
            .unwrap();
    let declaration = c
        .nodes
        .iter()
        .find(|n| n.kind == NodeKind::VariableDeclaration)
        .unwrap();
    assert_eq!(c.join.enclosing_node(runner), Some(declaration));
    assert_eq!(c.join.node_for_segment(runner), None);
    let entry = c.join.segments(&declaration.id).unwrap();
    assert!(
        !entry.segments.contains(&runner),
        "the declaration is the declaration segment, not the runner"
    );
}

#[test]
fn j05_select_all_node_is_the_whole_input_and_branches_resolve_to_it() {
    let src = "select_all(range(0, 3).map(f), range(5, 8)).filter(g).return";
    let c = plain_case("j05", src).unwrap();
    assert_eq!(
        c.nodes.len(),
        3,
        "the inner streams of select_all have no node of their own"
    );
    let input = c.join.segments(&c.nodes[0].id).unwrap();
    assert_eq!(input.precision, Precision::Exact);
    let segs = c.g.map.segments();
    assert_eq!(segs[input.segments[0]].kind, K::InputSelectAll);
    let inside: Vec<usize> = (0..segs.len())
        .filter(|&i| c.g.map.parent(i).is_some() && depth(&c.g.map, i) >= 2)
        .collect();
    assert_eq!(inside.len(), 5, "two branches with three leaves");
    for i in inside {
        assert_eq!(c.join.node_for_segment(i), None, "{:?}", segs[i]);
        assert_eq!(c.join.enclosing_node(i), Some(&c.nodes[0]), "{:?}", segs[i]);
    }
}

#[test]
fn j06_declarations_without_a_stream_have_no_nodes_and_no_entries() {
    let src = "struct S { a: u8 }\nenum E { A }\nfn f(x: i32) -> i32 { x }\nrange(0, 1).return";
    let c = plain_case("j06", src).unwrap();
    assert_eq!(c.nodes.len(), 2);
    for i in 0..c.g.map.segments().len() {
        let owner = c.join.enclosing_node(i);
        let k = c.g.map.segments()[i].kind;
        if matches!(
            k,
            K::Struct
                | K::Enum
                | K::Function
                | K::StructField
                | K::EnumVariant
                | K::FunctionSignature
                | K::FunctionBody
        ) {
            assert_eq!(owner, None, "{k:?}");
        }
    }
}

#[test]
fn j07_a_declaration_node_may_include_blank_lines_its_segment_does_not() {
    let src = "x = range(0, 1)   \n\n\ny = x.map(f)  \ny . return   ";
    let c = plain_case("j07", src).unwrap();
    let declaration = c
        .nodes
        .iter()
        .find(|n| n.kind == NodeKind::VariableDeclaration && n.expr_index == 0)
        .unwrap();
    assert_eq!(
        &src[declaration.range.start..declaration.range.end],
        "x = range(0, 1)   \n\n\n"
    );
    let e = c.join.segments(&declaration.id).unwrap();
    assert_eq!(e.precision, Precision::Exact);
    let s = &c.g.map.segments()[e.segments[0]];
    assert_eq!(&src[s.source.start..s.source.end], "x = range(0, 1)");
}

#[test]
fn j08_a_map_without_nested_segments_degrades_to_the_statement() {
    for (label, src) in [
        ("a", "range(0, 5).map(f).return"),
        ("b", "x = range(0, 1)\nx.write_file(\"o.csv\", csv)"),
    ] {
        let full = marigold_generate(src).unwrap();
        let statements: Vec<Segment> = full.map.top_level().cloned().collect();
        let flat = GeneratedProgram::new(full.rust.clone(), SourceMap::new(statements));
        let nodes = marigold_node_ids(src, PROGRAM);
        let join = NodeJoin::new(&flat.map, &nodes);
        for node in &nodes {
            let entry = join
                .segments(&node.id)
                .unwrap_or_else(|| panic!("{label}: {node:?}"));
            let segs = flat.map.segments();
            match node.kind {
                NodeKind::VariableDeclaration => assert_eq!(entry.precision, Precision::Exact),
                _ => {
                    assert_eq!(entry.precision, Precision::Statement, "{label}: {node:?}");
                    assert_eq!(entry.segments.len(), 1);
                    assert!(segs[entry.segments[0]].source.start <= node.range.start);
                    assert!(node.range.end <= segs[entry.segments[0]].source.end);
                }
            }
        }
        for i in 0..flat.map.segments().len() {
            assert!(
                join.node_for_segment(i).is_none()
                    || nodes
                        .iter()
                        .any(|n| n.kind == NodeKind::VariableDeclaration)
            );
        }
    }
}

#[test]
fn j09_garbage_never_panics_and_never_claims_exactness() {
    let src = "range(0, 5).map(f).return\nx = range(0, 1)\nx.write_file(\"o.csv\", csv)";
    let g = marigold_generate(src).unwrap();
    let other_src = "struct S { a: u8 }\nrange(0, 1).return\nrange(0, 2).map(g).filter(h).return";
    let others = [
        marigold_node_ids(other_src, PROGRAM),
        marigold_node_ids("", PROGRAM),
        marigold_node_ids("range(0,", PROGRAM),
        marigold_node_ids("x = range(0, 1)\nrange(", PROGRAM),
    ];
    for nodes in &others {
        let join = NodeJoin::new(&g.map, nodes);
        for node in nodes {
            if let Some(entry) = join.segments(&node.id) {
                for &i in &entry.segments {
                    assert!(i < g.map.segments().len());
                    let s = &g.map.segments()[i];
                    if entry.precision == Precision::Exact {
                        assert_eq!(s.expr_index, node.expr_index);
                        assert!(
                            s.source == node.range || node.kind == NodeKind::VariableDeclaration,
                            "{node:?} {s:?}"
                        );
                    }
                }
            }
        }
    }
    let empty = NodeJoin::new(&SourceMap::new(Vec::new()), &others[0]);
    assert!(others[0].iter().all(|n| empty.segments(&n.id).is_none()));
    let no_nodes = NodeJoin::new(&g.map, &[]);
    assert!(no_nodes.nodes().is_empty());
    for i in 0..=g.map.segments().len() {
        assert_eq!(no_nodes.enclosing_node(i), None);
    }
    assert!(no_nodes
        .segments(&marigold_node_ids("range(0, 1).return", PROGRAM)[0].id)
        .is_none());
}

#[test]
fn j10_nodes_of_a_changed_program_are_not_joined_exactly_to_a_stale_map() {
    let old = "range(0, 5).map(f).return";
    let new = "range(0, 5).map(g).return";
    let g = marigold_generate(old).unwrap();
    let nodes = marigold_node_ids(new, PROGRAM);
    let join = NodeJoin::new(&g.map, &nodes);
    for node in &nodes {
        if let Some(entry) = join.segments(&node.id) {
            if entry.precision == Precision::Exact {
                let s = &g.map.segments()[entry.segments[0]];
                assert_eq!(s.source, node.range, "an exact join needs equal sources");
            }
        }
    }
}

#[test]
fn j11_ids_are_the_stable_handle_idents_are_positional() {
    let tail = "x = range(0, 3).map(f)\nx.filter(g).return\nrange(0, 9).write_file(\"o.csv\", csv)";
    let head = "range(7, 8).return\n";
    let before = plain_case("before", tail).unwrap();
    let after = plain_case("after", &format!("{head}{tail}")).unwrap();
    let ids = |c: &Case| -> Vec<(NodeId, String)> {
        c.nodes
            .iter()
            .map(|n| {
                (
                    n.id.clone(),
                    c.src[n.range.start..n.range.end].trim_end().to_string(),
                )
            })
            .collect()
    };
    let (a, b) = (ids(&before), ids(&after));
    for entry in &a {
        assert!(
            b.contains(entry),
            "{entry:?}: ids and texts survive a prepended statement"
        );
    }
    assert_eq!(b.len(), a.len() + 2);
    let idents = |c: &Case| -> Vec<String> {
        c.g.map
            .segments()
            .iter()
            .filter_map(|s| s.ident.clone())
            .filter(|i| i.starts_with("returning_stream_"))
            .collect()
    };
    assert_eq!(idents(&before), ["returning_stream_0"]);
    assert_eq!(idents(&after), ["returning_stream_0", "returning_stream_1"]);
    let text_of = |c: &Case, id: &NodeId| -> String {
        let e = c.join.segments(id).unwrap();
        let s = &c.g.map.segments()[e.segments[0]];
        format!("{:?}:{}", s.kind, &c.src[s.source.start..s.source.end])
    };
    for node in before.nodes.iter().filter(|n| n.kind != NodeKind::Output) {
        assert_eq!(
            text_of(&before, &node.id),
            text_of(&after, &node.id),
            "the join follows the id, not the position"
        );
    }
    let out = before
        .nodes
        .iter()
        .find(|n| n.kind == NodeKind::Output && n.expr_index == 1)
        .unwrap();
    let (e0, e1) = (
        before.join.segments(&out.id).unwrap(),
        after.join.segments(&out.id).unwrap(),
    );
    let ident = |c: &Case, e: &marigold_grammar::node_join::NodeSegments| {
        c.g.map.segments()[e.segments[0]].ident.clone()
    };
    assert_eq!(ident(&before, e0).as_deref(), Some("returning_stream_0"));
    assert_eq!(
        ident(&after, e1).as_deref(),
        Some("returning_stream_1"),
        "the positional identifier renumbered"
    );
}

#[test]
fn j12_duplicate_expressions_have_distinct_ids_and_distinct_segments() {
    let src = "range(0, 3).return\nrange(0, 3).return";
    let c = plain_case("j12", src).unwrap();
    assert_eq!(c.nodes.len(), 4);
    let first = c.join.segments(&c.nodes[0].id).unwrap();
    let second = c.join.segments(&c.nodes[2].id).unwrap();
    assert_ne!(first.segments, second.segments);
    assert_eq!(c.g.map.segments()[first.segments[0]].expr_index, 0);
    assert_eq!(c.g.map.segments()[second.segments[0]].expr_index, 1);
}

#[test]
fn j13_generated_order_differs_from_source_order_and_the_join_follows_expr_index() {
    let src = "range(0, 2).return\nfn f(x: i32) -> i32 { x }\nx = range(0, 3).map(f)\nstruct S { a: u8 }\nx.write_file(\"o.csv\", csv)\nrange(1, 2).return";
    let c = plain_case("j13", src).unwrap();
    check_all(&c);
    let segs = c.g.map.segments();
    for node in c.nodes.iter().filter(|n| n.kind == NodeKind::Input) {
        let e = c.join.segments(&node.id).unwrap();
        assert_eq!(segs[e.segments[0]].expr_index, node.expr_index);
    }
}

#[test]
fn j14_hostile_text_in_sources_and_paths() {
    assert!(marigold_generate("\u{feff}range(0, 1).return").is_err());
    for src in [
        "range(0, 1).write_file(\"mg1-0123456789abcdef\", csv)",
        "read_file(\"\u{1F600}\u{65e5}.csv\", csv, struct=S).ok().return\nstruct S { a: u8 }",
        "x = range(0, 1)\r\nx\r\n\t.\r\nmap(f)\r\n.return",
        "range(0, 1).write_file(\"a\u{202e}b\u{7f}.csv\", csv)",
        "range(0, 1).write_file(\"//\", csv)",
    ] {
        let found = cases(src, "hostile", Opts::Plain);
        assert!(
            !found.is_empty(),
            "{src:?} must generate, or the test checks nothing"
        );
        for c in found {
            check_all(&c);
        }
    }
}

#[test]
fn j16_a_part_of_the_wrong_kind_class_is_not_an_exact_match() {
    let src = "range(0, 5).map(f).return";
    let g = marigold_generate(src).unwrap();
    let nodes = marigold_node_ids(src, PROGRAM);
    let retyped = |index: usize, kind: K| {
        let mut segments: Vec<Segment> = g.map.segments().to_vec();
        segments[index].kind = kind;
        NodeJoin::new(&SourceMap::new(segments), &nodes)
    };
    let join = retyped(1, K::StreamMap);
    assert_eq!(
        join.segments(&nodes[0].id).unwrap().precision,
        Precision::Statement
    );
    assert_eq!(
        join.segments(&nodes[1].id).unwrap().precision,
        Precision::Exact
    );
    let join = retyped(2, K::InputRange);
    assert_eq!(
        join.segments(&nodes[1].id).unwrap().precision,
        Precision::Statement
    );
    assert_eq!(
        join.segments(&nodes[0].id).unwrap().precision,
        Precision::Exact
    );
    for (index, node) in [(1, 0), (2, 1)] {
        let mut segments: Vec<Segment> = g.map.segments().to_vec();
        segments[index].source = ByteRange { start: 0, end: 1 };
        let join = NodeJoin::new(&SourceMap::new(segments), &nodes);
        assert_eq!(
            join.segments(&nodes[node].id).unwrap().precision,
            Precision::Statement,
            "a part with another source is not exact"
        );
    }
}

#[test]
fn j17_a_statement_fallback_needs_an_overlapping_statement() {
    let src = "range(0, 5).return\nrange(0, 6).map(f).return";
    let g = marigold_generate(src).unwrap();
    let mut nodes = marigold_node_ids(src, PROGRAM);
    let far = ByteRange {
        start: src.len() + 40,
        end: src.len() + 50,
    };
    for node in nodes.iter_mut().filter(|n| n.expr_index == 0) {
        node.range = far;
    }
    let join = NodeJoin::new(&g.map, &nodes);
    for node in &nodes {
        let entry = join.segments(&node.id);
        if node.expr_index == 0 {
            assert!(entry.is_none(), "{node:?}");
        } else {
            assert!(entry.is_some(), "{node:?}");
        }
    }
}

proptest! {
    #[test]
    fn the_join_matches_the_oracle_for_random_programs(src in arb_program2()) {
        for c in cases(&src, "random", Opts::Plain) {
            check_all(&c);
        }
    }

    #[test]
    fn the_join_survives_one_character_mutations(
        base in arb_program2(),
        at in any::<prop::sample::Index>(),
        insert in prop::option::of("[\\PC]"),
    ) {
        let boundaries: Vec<usize> = (0..=base.len()).filter(|i| base.is_char_boundary(*i)).collect();
        let pos = boundaries[at.index(boundaries.len())];
        let mut src = base.clone();
        match insert {
            Some(s) => src.insert_str(pos, &s),
            None => if pos < src.len() { src.remove(pos); },
        }
        for c in cases(&src, "mutated", Opts::Plain) {
            check_all(&c);
        }
    }

    #[test]
    fn a_stale_map_never_yields_a_false_exact_join(a in arb_program2(), b in arb_program2()) {
        let Ok(g) = marigold_generate(&a) else { return Ok(()); };
        let nodes = marigold_node_ids(&b, PROGRAM);
        let join = NodeJoin::new(&g.map, &nodes);
        for node in &nodes {
            if let Some(entry) = join.segments(&node.id) {
                for &i in &entry.segments {
                    prop_assert!(i < g.map.segments().len());
                    let segment = &g.map.segments()[i];
                    if entry.precision == Precision::Exact && node.kind != NodeKind::VariableDeclaration {
                        prop_assert_eq!(segment.source, node.range);
                    }
                    if entry.precision == Precision::Exact && node.kind == NodeKind::VariableDeclaration {
                        prop_assert_eq!(segment.kind, K::StreamVariable);
                        prop_assert_eq!(segment.source.start, node.range.start);
                        prop_assert!(segment.source.end <= node.range.end);
                    }
                    if entry.precision == Precision::Statement {
                        prop_assert!(segment.source.start < node.range.end && node.range.start < segment.source.end || segment.source.start == node.range.start);
                    }
                }
            }
        }
    }
}

#[test]
fn a_join_between_programs_with_equal_text_but_different_names_uses_the_given_names() {
    let src = "range(0, 3).map(f).return";
    let g = marigold_generate(src).unwrap();
    let demo = NodeJoin::new(&g.map, &marigold_node_ids(src, "demo"));
    let other = NodeJoin::new(&g.map, &marigold_node_ids(src, "other"));
    for node in marigold_node_ids(src, "demo") {
        assert!(demo.segments(&node.id).is_some());
        assert!(other.segments(&node.id).is_none());
    }
}

#[test]
fn k01_return_has_no_segment_and_write_file_has_two_with_the_same_source() {
    let src = "range(0, 3).return\nrange(0, 3).write_file(\"o.csv\", csv)";
    let c = plain_case("k01", src).unwrap();
    let segs = c.g.map.segments();
    let returned = c
        .nodes
        .iter()
        .find(|n| n.kind == NodeKind::Output && n.expr_index == 0)
        .unwrap();
    assert_eq!(&src[returned.range.start..returned.range.end], "return");
    assert!(
        segs.iter().all(|s| s.source != returned.range),
        "return generates no code, so no segment has its source"
    );
    let entry = c.join.segments(&returned.id).unwrap();
    assert_eq!(entry.precision, Precision::Statement);
    assert_eq!(entry.segments.len(), 1);
    assert_eq!(segs[entry.segments[0]].kind, K::ReturningStream);
    assert_eq!(c.join.node_for_segment(entry.segments[0]), None);

    let written = c
        .nodes
        .iter()
        .find(|n| n.kind == NodeKind::Output && n.expr_index == 1)
        .unwrap();
    let pair: Vec<usize> = (0..segs.len())
        .filter(|&i| segs[i].kind == K::OutputWriteFile)
        .collect();
    assert_eq!(pair.len(), 2);
    assert_eq!(segs[pair[0]].source, segs[pair[1]].source);
    assert_eq!(segs[pair[0]].source, written.range);
    let entry = c.join.segments(&written.id).unwrap();
    assert_eq!(entry.precision, Precision::Exact);
    assert_eq!(entry.segments, pair);
}

#[cfg(feature = "otel")]
#[test]
fn k02_a_declaration_range_includes_trailing_blanks_and_the_code_names_no_node_for_it() {
    let src = "x = range(0, 1)  \n\nx.map(f).return";
    let c = instrumented_case("k02", src, Opts::Plain).unwrap();
    let declaration = c
        .nodes
        .iter()
        .find(|n| n.kind == NodeKind::VariableDeclaration)
        .unwrap();
    assert_eq!(
        &src[declaration.range.start..declaration.range.end],
        "x = range(0, 1)  \n\n"
    );
    let entry = c.join.segments(&declaration.id).unwrap();
    assert_eq!(entry.precision, Precision::Exact);
    let segment = &c.g.map.segments()[entry.segments[0]];
    assert_eq!(
        &src[segment.source.start..segment.source.end],
        "x = range(0, 1)"
    );
    assert!(
        !c.g.rust.contains(declaration.id.as_str()),
        "no adapter names a declaration, so no span carries its id"
    );
    for other in c.nodes.iter().filter(|n| n.id != declaration.id) {
        assert!(c.g.rust.contains(other.id.as_str()), "{other:?}");
    }
}

#[cfg(feature = "otel")]
#[test]
fn k03_select_all_branches_have_no_nodes_and_the_code_names_none() {
    use common::otel_programs::metas_in;
    let src = "select_all(range(0, 3).map(f), range(5, 8)).filter(g).return";
    let c = instrumented_case("k03", src, Opts::Plain).unwrap();
    assert_eq!(c.nodes.len(), 3);
    let mut named: Vec<String> = metas_in(&c.g.rust).into_iter().map(|m| m.id).collect();
    named.sort();
    named.dedup();
    let mut expected: Vec<String> = c.nodes.iter().map(|n| n.id.to_string()).collect();
    expected.sort();
    assert_eq!(
        named, expected,
        "only the three nodes are named in the code"
    );
    let input = c.join.segments(&c.nodes[0].id).unwrap();
    assert_eq!(
        c.g.map.segments()[input.segments[0]].kind,
        K::InputSelectAll
    );
}

#[cfg(feature = "otel")]
#[test]
fn k04_a_deferred_named_stream_joins_by_ordinal_and_range_not_by_adjacency() {
    use common::otel_programs::metas_in;
    let src = "digits = range(0, 5)\ndigits.permutations(2).return";
    let c = instrumented_case("k04", src, Opts::Plain).unwrap();
    let segs = c.g.map.segments();
    let node = |kind: NodeKind, ordinal: usize| {
        c.nodes
            .iter()
            .find(|n| n.kind == kind && n.expr_index == 1 && n.ordinal == ordinal)
            .unwrap()
    };
    let (input, function) = (node(NodeKind::Input, 0), node(NodeKind::StreamFunction, 1));
    let (ei, ef) = (
        c.join.segments(&input.id).unwrap(),
        c.join.segments(&function.id).unwrap(),
    );
    assert_eq!(ei.precision, Precision::Exact);
    assert_eq!(ef.precision, Precision::Exact);
    let (leaf, permutations) = (&segs[ei.segments[0]], &segs[ef.segments[0]]);
    assert_eq!(leaf.kind, K::InputVariable);
    assert_eq!(permutations.kind, K::StreamPermutations);
    assert_eq!(
        &c.g.rust[leaf.generated.start..leaf.generated.end],
        "digits.get()"
    );
    let gap = &c.g.rust[leaf.generated.end..permutations.generated.start];
    assert!(
        gap.contains("async move"),
        "the read precedes the deferred block, the adapters are inside it: {gap}"
    );
    let named: Vec<String> = metas_in(gap).into_iter().map(|m| m.id).collect();
    assert_eq!(named, [input.id.to_string(), function.id.to_string()]);
    assert!(
        !gap.starts_with(", "),
        "the input leaf is not followed by its own adapter: {gap}"
    );
}

#[cfg(feature = "otel")]
#[test]
fn k05_the_ids_in_the_code_belong_to_the_namespace_of_the_options_not_to_the_program_name() {
    use common::otel_programs::metas_in;
    let src = "range(0, 5).map(double).return";
    let options = Opts::Discriminated.options();
    let c = instrumented_case("k05", src, Opts::Discriminated).unwrap();
    assert_ne!(options.id_namespace(), PROGRAM);
    assert!(options.id_namespace().starts_with("demo#"));
    let embedded: Vec<String> = metas_in(&c.g.rust).into_iter().map(|m| m.id).collect();
    for node in &c.nodes {
        assert!(embedded.contains(&node.id.to_string()), "{node:?}");
        assert!(c.join.segments(&node.id).is_some());
    }
    let by_name = marigold_node_ids(src, options.program());
    assert_eq!(by_name.len(), c.nodes.len());
    for (named, with_discriminator) in by_name.iter().zip(&c.nodes) {
        assert_ne!(named.id, with_discriminator.id);
        assert!(!embedded.contains(&named.id.to_string()));
        assert!(
            c.join.segments(&named.id).is_none(),
            "ids of the bare program name do not join"
        );
    }
}

#[cfg(feature = "otel")]
#[test]
fn k06_adapter_bytes_resolve_to_the_enclosing_statement_the_id_in_them_finds_the_node() {
    use common::otel_programs::metas_in;
    let src = "range(0, 5).map(double).return";
    let c = instrumented_case("k06", src, Opts::Plain).unwrap();
    let segs = c.g.map.segments();
    let function = &c.nodes[1];
    let at = c.g.rust.find(function.id.as_str()).unwrap();
    let hit = c.g.map.source_for_generated(at).unwrap();
    let statement = c.g.map.index_of(hit).unwrap();
    assert_eq!(segs[statement].kind, K::ReturningStream);
    assert_eq!(c.join.node_for_generated(at), None);
    let entry = c.join.segments(&function.id).unwrap();
    let leaf = &segs[entry.segments[0]];
    assert_eq!(
        c.join.node_for_generated(leaf.generated.start),
        Some(function)
    );
    let after = &c.g.rust[leaf.generated.end..segs[statement].generated.end];
    let first = metas_in(after).into_iter().next().unwrap();
    assert_eq!(first.id, function.id.as_str());
}

fn retarget_write(second: bool) -> Precision {
    let src = "range(0, 3).write_file(\"o.csv\", csv)";
    let g = marigold_generate(src).unwrap();
    let nodes = marigold_node_ids(src, PROGRAM);
    let mut segs: Vec<Segment> = g.map.segments().to_vec();
    let writes: Vec<usize> = (0..segs.len())
        .filter(|&i| segs[i].kind == K::OutputWriteFile)
        .collect();
    assert_eq!(writes.len(), 2);
    segs[writes[second as usize]].source = ByteRange { start: 0, end: 1 };
    let join = NodeJoin::new(&SourceMap::new(segs), &nodes);
    let output = nodes.iter().find(|n| n.kind == NodeKind::Output).unwrap();
    join.segments(&output.id).unwrap().precision
}

#[test]
fn m01_a_write_file_output_needs_both_of_its_parts_to_have_the_nodes_range() {
    assert_eq!(retarget_write(false), Precision::Statement);
    assert_eq!(retarget_write(true), Precision::Statement);
}

fn declaration_precision(map_src: &str, node_src: &str) -> Precision {
    let g = marigold_generate(map_src).unwrap();
    let nodes = marigold_node_ids(node_src, PROGRAM);
    let join = NodeJoin::new(&g.map, &nodes);
    let declaration = &nodes[0];
    assert_eq!(declaration.kind, NodeKind::VariableDeclaration);
    join.segments(&declaration.id).unwrap().precision
}

#[test]
fn m02_a_declaration_is_exact_only_for_the_statement_of_a_stream_variable() {
    assert_eq!(
        declaration_precision(
            "x = range(0, 1)\n\n\n\nx.return",
            "x = range(0, 1)\n\n\n\nx.return"
        ),
        Precision::Exact
    );
    assert_eq!(
        declaration_precision("range(0, 1).return", "x = range(0, 1)\n\n\n\nx.return"),
        Precision::Statement
    );
}

#[test]
fn m03_a_declaration_must_start_where_its_statement_does_and_reach_its_end() {
    assert_eq!(
        declaration_precision("  x = range(0, 1)", "x = range(0, 1)  "),
        Precision::Statement
    );
    assert_eq!(
        declaration_precision("x = range(0, 1000000)", "x = range(0, 1)"),
        Precision::Statement
    );
}

#[test]
fn m04_a_declaration_does_not_reach_past_the_next_statement() {
    let map_src = "x = range(0, 3)\nx.return";
    let longer = "x = range(0, 3).map(f).filter(g).map(h)\nx.return";
    assert_eq!(declaration_precision(map_src, longer), Precision::Statement);
    assert_eq!(
        declaration_precision(map_src, "x = range(0, 3)\n\n\nx.return"),
        Precision::Statement
    );
    assert_eq!(
        declaration_precision(
            "x = range(0, 3)\n\n\nx.return",
            "x = range(0, 3)\n\n\nx.return"
        ),
        Precision::Exact
    );
}

#[test]
fn m05_a_declaration_without_overlap_has_no_segments() {
    let src = "x = range(0, 1)";
    let g = marigold_generate(src).unwrap();
    let mut nodes = marigold_node_ids(src, PROGRAM);
    nodes[0].range = ByteRange { start: 20, end: 30 };
    let join = NodeJoin::new(&g.map, &nodes);
    assert!(join.segments(&nodes[0].id).is_none());
    assert!(join.node_by_str(nodes[0].id.as_str()).is_some());
}

#[test]
fn m06_a_zero_width_node_belongs_to_the_statement_it_starts_but_not_the_one_it_ends() {
    let src = "range(0, 5).map(f).return";
    let g = marigold_generate(src).unwrap();
    let mut nodes = marigold_node_ids(src, PROGRAM);
    nodes[1].range = ByteRange { start: 0, end: 0 };
    nodes[2].range = ByteRange {
        start: src.len(),
        end: src.len(),
    };
    let join = NodeJoin::new(&g.map, &nodes);
    assert_eq!(
        join.segments(&nodes[1].id).unwrap().precision,
        Precision::Statement
    );
    assert!(join.segments(&nodes[2].id).is_none());
}

#[test]
fn m07_the_join_answers_from_its_own_map() {
    let a_src = "range(0, 5).map(double).filter(keep).return";
    let b_src = "x = range(0, 3)\nrange(0, 5).map(double).return\nx.return";
    let a = marigold_generate(a_src).unwrap();
    let b = marigold_generate(b_src).unwrap();
    let join = NodeJoin::new(&a.map, &marigold_node_ids(a_src, PROGRAM));
    assert!(b.rust.len() > a.rust.len());
    for offset in 0..=b.rust.len() {
        let want = a
            .map
            .source_for_generated(offset)
            .and_then(|s| a.map.index_of(s))
            .and_then(|i| join.enclosing_node(i));
        assert_eq!(join.node_for_generated(offset), want, "{offset}");
    }
    assert_eq!(join.node_for_generated(a.rust.len()), None);
}

#[test]
fn m08_the_statement_of_a_stream_variable_belongs_to_its_declaration() {
    let src = "x = range(0, 5).map(f)\nx.return";
    for c in cases(src, "m08", Opts::Plain) {
        check_all(&c);
        let declaration = &c.nodes[0];
        assert_eq!(declaration.kind, NodeKind::VariableDeclaration);
        let statement =
            c.g.map
                .segments()
                .iter()
                .position(|s| s.kind == K::StreamVariable)
                .unwrap();
        assert_eq!(c.join.node_for_segment(statement), Some(declaration));
        assert_eq!(c.join.enclosing_node(statement), Some(declaration));
        let map_fn = c
            .nodes
            .iter()
            .find(|n| n.kind == NodeKind::StreamFunction)
            .unwrap();
        let named = c.g.rust.find(map_fn.id.as_str());
        assert_eq!(named.is_some(), c.label.ends_with("(instrumented)"));
        if let Some(at) = named {
            assert_eq!(c.join.node_for_generated(at), Some(declaration));
        }
    }
}

#[test]
fn m09_a_join_finds_nodes_by_the_text_of_their_id() {
    let src = "range(0, 5).map(f).return";
    let c = plain_case("m09", src).unwrap();
    for node in &c.nodes {
        assert_eq!(c.join.node_by_str(node.id.as_str()), Some(node));
        assert_eq!(
            c.join.segments_by_str(node.id.as_str()),
            c.join.segments(&node.id)
        );
    }
    assert_eq!(c.join.node_by_str("mg1-0000000000000000"), None);
    assert_eq!(c.join.segments_by_str(""), None);
}

#[test]
fn m10_precision_and_node_segments_serialize_in_snake_case() {
    let c = plain_case("m10", "range(0, 5).return").unwrap();
    let input = c.join.segments(&c.nodes[0].id).unwrap();
    assert_eq!(
        serde_json::to_string(input).unwrap(),
        r#"{"segments":[1],"precision":"exact"}"#
    );
    assert_eq!(
        serde_json::to_string(&Precision::Statement).unwrap(),
        r#""statement""#
    );
}

fn declaration_with_end(src: &str, end: usize) -> Precision {
    let g = marigold_generate(src).unwrap();
    let mut nodes = marigold_node_ids(src, PROGRAM);
    let declaration = nodes
        .iter_mut()
        .rev()
        .find(|n| n.kind == NodeKind::VariableDeclaration)
        .unwrap();
    declaration.range.end = end;
    let id = declaration.id.clone();
    NodeJoin::new(&g.map, &nodes)
        .segments(&id)
        .unwrap()
        .precision
}

#[test]
fn m11_the_next_statement_is_found_when_generated_order_differs_from_source_order() {
    let src =
        "range(0, 3).return  \r\n  v0=range(3, 9) . map(f)\n\t\nv1 = range(2, 7)\tenum E3 { A, B }";
    let g = marigold_generate(src).unwrap();
    let starts: Vec<usize> = g
        .map
        .segments()
        .iter()
        .enumerate()
        .filter(|(i, _)| g.map.parent(*i).is_none())
        .map(|(_, s)| s.source.start)
        .collect();
    assert!(
        starts.windows(2).any(|w| w[0] > w[1]),
        "the generated order of {starts:?} must differ from the source order"
    );
    let next = src.find("enum").unwrap();
    let declaration = marigold_node_ids(src, PROGRAM)
        .into_iter()
        .rev()
        .find(|n| n.kind == NodeKind::VariableDeclaration)
        .unwrap();
    assert_eq!(declaration.range.end, next);
    assert_eq!(declaration_with_end(src, next), Precision::Exact);
    assert_eq!(declaration_with_end(src, next + 1), Precision::Statement);
}

#[test]
fn m12_an_item_after_a_declaration_bounds_it_like_a_statement() {
    assert_eq!(
        declaration_precision(
            "x = range(0, 3)\nstruct S { a: u8 }\nx.return",
            "x = range(0, 3).map(f)\nstruct S { a: u8 }\nx.return"
        ),
        Precision::Statement
    );
}

#[test]
fn m13_a_statement_that_starts_where_the_declaration_ends_bounds_it() {
    assert_eq!(
        declaration_precision("x = range(0, 3)x.return", "x = range(0, 3)x.return"),
        Precision::Exact
    );
    assert_eq!(
        declaration_precision("x = range(0, 3)x.return", "x = range(0, 3).map(f)x.return"),
        Precision::Statement
    );
}

#[test]
fn m14_the_end_of_a_declaration_is_bounded_by_the_next_statement_to_the_byte() {
    let src = "x = range(0, 3)\n\nx.return";
    let next = src.find("x.return").unwrap();
    assert_eq!(declaration_with_end(src, next), Precision::Exact);
    assert_eq!(declaration_with_end(src, next + 1), Precision::Statement);
    assert_eq!(declaration_with_end(src, 15), Precision::Exact);
    assert_eq!(declaration_with_end(src, 14), Precision::Statement);
}

#[test]
fn m15_precision_can_be_hashed() {
    let mut set = std::collections::HashSet::new();
    set.insert(Precision::Exact);
    set.insert(Precision::Statement);
    set.insert(Precision::Exact);
    assert_eq!(set.len(), 2);
}

#[test]
fn m16_a_longer_declaration_ending_in_the_blank_gap_of_the_map_joins_exactly() {
    assert_eq!(
        declaration_precision(
            "x = range(0, 3)                \nx.return",
            "x = range(0, 3).map(f)\nx.return"
        ),
        Precision::Exact
    );
}
