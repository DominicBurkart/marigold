use marigold_playground::{inspect, inspect_json, Severity};
use proptest::prelude::*;

fn boundaries(source: &str) -> Vec<usize> {
    let mut units = 0;
    let mut out = vec![0];
    for c in source.chars() {
        units += c.len_utf16();
        out.push(units);
    }
    out
}

fn check(source: &str) {
    let allowed = boundaries(source);
    let units: Vec<u16> = source.encode_utf16().collect();
    let on_boundary = |offset: usize| allowed.binary_search(&offset).is_ok();
    let result = inspect(source);

    for d in &result.diagnostics {
        assert!(
            d.start <= d.end && on_boundary(d.start) && on_boundary(d.end),
            "{d:?}"
        );
        let before = &units[..d.start];
        let line = 1 + before.iter().filter(|u| **u == u16::from(b'\n')).count();
        let line_start = before
            .iter()
            .rposition(|u| *u == u16::from(b'\n'))
            .map_or(0, |i| i + 1);
        assert_eq!(
            (d.line, d.column),
            (line, d.start - line_start + 1),
            "{d:?}"
        );
    }
    let mut previous = 0;
    for t in &result.tokens {
        assert!(
            t.start >= previous && t.start < t.end,
            "{t:?} after {previous}"
        );
        assert!(on_boundary(t.start) && on_boundary(t.end), "{t:?}");
        previous = t.end;
    }
    let has_error = result
        .diagnostics
        .iter()
        .any(|d| d.severity == Severity::Error);
    assert_eq!(result.rust.is_none(), has_error, "{:?}", result.diagnostics);
    serde_json::from_str::<serde_json::Value>(&inspect_json(source)).unwrap();
}

fn fragment() -> impl Strategy<Value = String> {
    prop_oneof![
        prop::sample::select(vec![
            "range(",
            "0",
            "5",
            "99999999999999999999999999999999999999999",
            ",",
            " ",
            "\n",
            ")",
            ".",
            "=",
            "x",
            "return",
            "map(",
            "filter(",
            "fold(",
            "keep_first_n(",
            "permutations(",
            "combinations(",
            "select_all(",
            "read_file(",
            "write_file(",
            "\"a.csv.gz\"",
            "csv",
            "struct",
            "enum",
            "fn",
            "{",
            "}",
            "(",
            "[",
            "]",
            "<",
            ">",
            "->",
            ":",
            "&",
            "int",
            "uint",
            "Option",
            "default",
            "string_",
            "-",
            "+",
            "*",
            "/",
            "E.len()",
            "i32",
            "//",
            "/*",
            "*/",
            "'",
            "\"",
            "r#",
            "\\",
            "é",
            "😀",
            "\r",
            "\u{0}",
            "\u{feff}",
            "170141183460469231731687303715884105727",
            "string_99999999999",
            "-170141183460469231731687303715884105728",
            "E.max()",
            "E.min()",
            "S.a.len()",
            "a.cardinality()",
            "f64",
            "bool",
            "Vec<",
            "Ordering",
            "=5",
            "compression=",
            "gz",
            "none",
            "\"\"",
            "infer_compression=true",
            "#",
        ])
        .prop_map(str::to_string),
        ".{0,3}",
    ]
}

fn statement() -> impl Strategy<Value = String> {
    prop::sample::select(vec![
        "x = range(0, 5)",
        "x.return",
        "range(0, 3).map(f).return",
        "fn f(v: i32) -> i32 { v }",
        "struct S { a: int[0, E.len()], b: Option<string_4> }",
        "enum E { A = \"é\", B }",
        "range(E).return",
        "y = x.filter(g).combinations(2)",
        "read_file(\"😀.csv\", csv, struct=S).ok().write_file(\"o.csv\", csv)",
        "enum F {}",
        "struct T { c: uint[0, F.max()], d: int[S.a.min() - 1, E.len() * 100] }",
        "enum G { default Other(string_99999999999) }",
        "range(0, 170141183460469231731687303715884105728).keep_first_n(3, h).return",
        "range(0, 9).fold(z, add).permutations_with_replacement(3).return",
    ])
    .prop_map(str::to_string)
}

proptest! {
    #![proptest_config(ProptestConfig::default())]

    #[test]
    fn invariants_hold_for_arbitrary_text(source in "\\PC{0,200}") {
        check(&source);
    }

    #[test]
    fn invariants_hold_for_grammar_fragment_soup(parts in prop::collection::vec(fragment(), 0..60)) {
        check(&parts.concat());
    }

    #[test]
    fn invariants_hold_for_edited_programs(
        statements in prop::collection::vec(statement(), 0..8),
        insert in fragment(),
        at in any::<prop::sample::Index>(),
    ) {
        let mut source = statements.join("\n");
        check(&source);
        let cuts: Vec<usize> = source.char_indices().map(|(i, _)| i).chain([source.len()]).collect();
        source.insert_str(cuts[at.index(cuts.len())], &insert);
        check(&source);
    }
}
