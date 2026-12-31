//! Structural checks of a [`SourceMap`] that hold for the map of `marigold_generate` and for the
//! map of `marigold_generate_instrumented` alike.
//!
//! What is deliberately not here: how the code between two sibling parts looks. In plain code
//! two chain elements are joined by exactly `.`; in instrumented code adapter calls sit between
//! them. Each map's own test pins its gaps.
#![allow(dead_code)]

use super::{expected_nested, Exp};
use marigold_grammar::diagnostics::ByteRange;
use marigold_grammar::source_map::{Segment, SegmentKind as K, SourceMap};

pub fn is_stmt_kind(k: K) -> bool {
    matches!(
        k,
        K::Struct
            | K::Enum
            | K::Function
            | K::StreamVariable
            | K::StreamVariableRunner
            | K::ReturningStream
            | K::NonReturningStream
    )
}

pub fn is_input(k: K) -> bool {
    matches!(
        k,
        K::InputRange | K::InputReadFile | K::InputSelectAll | K::InputVariable
    )
}

pub fn is_stream_fn(k: K) -> bool {
    matches!(
        k,
        K::StreamMap
            | K::StreamFilter
            | K::StreamFilterMap
            | K::StreamPermutations
            | K::StreamPermutationsWithReplacement
            | K::StreamCombinations
            | K::StreamKeepFirstN
            | K::StreamFold
            | K::StreamOk
            | K::StreamOkOrPanic
    )
}

pub fn points(limit: usize, from: impl Iterator<Item = usize>) -> Vec<usize> {
    let mut v: Vec<usize> = from.filter(|p| *p <= limit).collect();
    v.sort_unstable();
    v.dedup();
    v
}

pub fn depth(map: &SourceMap, mut i: usize) -> usize {
    let mut d = 0;
    while let Some(p) = map.parent(i) {
        d += 1;
        i = p;
    }
    d
}

pub fn path_of(map: &SourceMap, i: usize) -> Vec<K> {
    let segs = map.segments();
    let mut path = Vec::new();
    let mut c = map.parent(i);
    while let Some(p) = c {
        path.push(segs[p].kind);
        c = map.parent(p);
    }
    path.reverse();
    path
}

pub fn nested_exps(map: &SourceMap) -> Vec<Exp> {
    let segs = map.segments();
    let mut got: Vec<Exp> = (0..segs.len())
        .filter(|&i| map.parent(i).is_some())
        .map(|i| Exp {
            expr_index: segs[i].expr_index,
            kind: segs[i].kind,
            source: segs[i].source,
            path: path_of(map, i),
        })
        .collect();
    got.sort_by_key(Exp::key);
    got
}

pub fn assert_map_shape(src: &str, rust: &str, map: &SourceMap) {
    let ctx = || format!("program {src:?}");
    let segs = map.segments();

    for (i, s) in segs.iter().enumerate() {
        assert!(
            s.generated.start < s.generated.end && s.generated.end <= rust.len(),
            "{s:?}"
        );
        assert!(
            s.source.start < s.source.end && s.source.end <= src.len(),
            "{s:?}"
        );
        assert!(rust.is_char_boundary(s.generated.start) && rust.is_char_boundary(s.generated.end));
        assert!(src.is_char_boundary(s.source.start) && src.is_char_boundary(s.source.end));
        let mut best: Option<usize> = None;
        for (j, t) in segs.iter().enumerate() {
            if i == j {
                continue;
            }
            let (a, b) = (s.generated, t.generated);
            let disjoint = a.end <= b.start || b.end <= a.start;
            let a_in_b = b.start <= a.start && a.end <= b.end;
            let b_in_a = a.start <= b.start && b.end <= a.end;
            assert!(
                disjoint || a_in_b || b_in_a,
                "partial overlap {s:?} / {t:?} {}",
                ctx()
            );
            assert_ne!(
                a, b,
                "two segments with the same generated range: {s:?} / {t:?}"
            );
            if a_in_b
                && best.is_none_or(|k| {
                    (b.end - b.start) < (segs[k].generated.end - segs[k].generated.start)
                })
            {
                best = Some(j);
            }
        }
        assert_eq!(map.parent(i), best, "parent of {i}: {s:?} {}", ctx());
    }
    assert_eq!(map.parent(segs.len()), None);
    assert_eq!(map.parent(usize::MAX), None);
    assert!(map.children(usize::MAX).is_empty());
    assert_eq!(
        map.top_level().count(),
        (0..segs.len()).filter(|&i| map.parent(i).is_none()).count()
    );

    for (i, s) in segs.iter().enumerate() {
        let kids = map.children(i);
        for w in kids.windows(2) {
            assert!(
                segs[w[0]].generated.end <= segs[w[1]].generated.start,
                "siblings are ordered and disjoint: {:?} {:?}",
                segs[w[0]],
                segs[w[1]]
            );
        }
        for &k in &kids {
            let c = &segs[k];
            assert_eq!(map.parent(k), Some(i));
            assert_eq!(c.expr_index, s.expr_index, "children share the expr_index");
            assert!(
                s.source.start <= c.source.start && c.source.end <= s.source.end,
                "child source inside parent source: {c:?} in {s:?}"
            );
            if c.source == s.source {
                assert!(
                    s.kind == K::SelectAllBranch && is_input(c.kind) && kids.len() == 1,
                    "child source is a proper sub-range: {c:?} in {s:?}"
                );
            }
            assert!(
                !is_stmt_kind(c.kind),
                "statement kinds are never nested: {c:?}"
            );
            let ok = match s.kind {
                K::ReturningStream | K::StreamVariable | K::SelectAllBranch => {
                    is_input(c.kind) || is_stream_fn(c.kind)
                }
                K::NonReturningStream => {
                    is_input(c.kind) || is_stream_fn(c.kind) || c.kind == K::OutputWriteFile
                }
                K::InputSelectAll => c.kind == K::SelectAllBranch,
                K::Function => matches!(c.kind, K::FunctionSignature | K::FunctionBody),
                K::Struct => c.kind == K::StructField,
                K::Enum => c.kind == K::EnumVariant,
                _ => false,
            };
            assert!(ok, "{:?} may not contain {:?} {}", s.kind, c.kind, ctx());
        }
        if is_stmt_kind(s.kind) {
            assert_eq!(map.parent(i), None, "statement-level segments are roots");
        } else {
            assert!(map.parent(i).is_some(), "{s:?} must be nested");
        }
    }

    let got = nested_exps(map);
    let mut want = expected_nested(src).expect("accepted program parses with pest");
    want.sort_by_key(Exp::key);
    assert_eq!(got, want, "{}", ctx());

    let (mut ret, mut non_ret, mut runner) = (0, 0, 0);
    for (i, s) in segs.iter().enumerate() {
        if map.parent(i).is_some() {
            assert_eq!(s.ident, None, "{s:?}");
            assert_eq!(
                s.name.is_some(),
                matches!(s.kind, K::StructField | K::EnumVariant),
                "{s:?}"
            );
            continue;
        }
        let text = &rust[s.generated.start..s.generated.end];
        match s.kind {
            K::Struct | K::Enum | K::Function => assert_eq!(s.ident, s.name),
            K::StreamVariable => {
                assert_eq!(s.ident, s.name);
                assert!(text.starts_with(&format!("let mut {} = ", s.ident.as_deref().unwrap())));
            }
            K::StreamVariableRunner => {
                assert_eq!(
                    s.ident.as_deref(),
                    Some(format!("stream_variable_runners_{runner}").as_str())
                );
                runner += 1;
            }
            K::ReturningStream => {
                assert_eq!(
                    s.ident.as_deref(),
                    Some(format!("returning_stream_{ret}").as_str())
                );
                assert!(text.starts_with(&format!("let returning_stream_{ret} = Box::pin(")));
                ret += 1;
            }
            K::NonReturningStream => {
                assert_eq!(
                    s.ident.as_deref(),
                    Some(format!("non_returning_stream_{non_ret}").as_str())
                );
                assert!(
                    text.starts_with(&format!("let non_returning_stream_{non_ret} = Box::pin("))
                );
                non_ret += 1;
            }
            k => panic!("root with kind {k:?}"),
        }
        let id = s.ident.as_deref().unwrap();
        let found = map.segments_for_ident(id);
        assert!(
            found.iter().any(|f| std::ptr::eq(*f, s)),
            "{id} -> {found:?}"
        );
        assert!(found.iter().all(|f| f.ident.as_deref() == Some(id)));
    }

    let probes: Vec<usize> = if rust.len() <= 6_000 {
        (0..=rust.len()).collect()
    } else {
        points(
            rust.len(),
            segs.iter()
                .flat_map(|s| [s.generated.start, s.generated.end])
                .flat_map(|e| [e.wrapping_sub(1), e, e + 1]),
        )
    };
    for off in probes {
        let naive = segs
            .iter()
            .rev()
            .filter(|s| s.generated.start <= off && off < s.generated.end)
            .min_by_key(|s| s.generated.end - s.generated.start);
        assert_eq!(
            map.source_for_generated(off),
            naive,
            "offset {off} {}",
            ctx()
        );
    }

    let pts: Vec<usize> = points(
        src.len(),
        segs.iter()
            .flat_map(|s| [s.source.start, s.source.end])
            .flat_map(|e| [e.wrapping_sub(1), e, e + 1]),
    )
    .into_iter()
    .take(40)
    .collect();
    for &a in &pts {
        for &b in &pts {
            let q = ByteRange { start: a, end: b };
            let hit = |s: &Segment| {
                if a > b {
                    false
                } else if a == b {
                    s.source.start <= a && a < s.source.end
                } else {
                    s.source.start < b && a < s.source.end
                }
            };
            let all: Vec<&Segment> = segs.iter().filter(|s| hit(s)).collect();
            assert_eq!(map.generated_for_source(q), all, "query {q:?} {}", ctx());
            let inner: Vec<&Segment> = all
                .iter()
                .copied()
                .filter(|s| {
                    !all.iter().any(|t| {
                        !std::ptr::eq(*t, *s)
                            && s.generated.start <= t.generated.start
                            && t.generated.end <= s.generated.end
                    })
                })
                .collect();
            assert_eq!(
                map.generated_for_source_innermost(q),
                inner,
                "innermost {q:?} {}",
                ctx()
            );
        }
    }
}
