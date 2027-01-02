use marigold_grammar::{
    marigold_analyze, marigold_check, marigold_node_ids, marigold_parse,
    marigold_stream_complexities, marigold_symbols,
};

fn assert_same_program(commented: &str, plain: &str) {
    let expected = marigold_parse(plain).unwrap_or_else(|e| panic!("{plain:?}: {e}"));
    let actual = marigold_parse(commented).unwrap_or_else(|e| panic!("{commented:?}: {e}"));
    assert_eq!(actual, expected, "{commented:?}");
    assert!(marigold_check(commented).iter().all(|d| !d.is_error()));
}

#[test]
fn the_program_from_the_issue_parses() {
    assert_same_program("// c\nrange(0,3).return", "range(0,3).return");
}

#[test]
fn comments_are_accepted_wherever_whitespace_is() {
    let plain = "range(0, 3).map(f).return";
    for commented in [
        "range(0, 3).map(f).return // c",
        "range(0, 3).map(f).return\n// c",
        "range(0, 3).map(f).return\n// c\n",
        "range(0, 3).map(f).return\r\n// c\r\n",
        "// c\r\nrange(0, 3).map(f).return",
        "// a\n// b\n\n  // c\nrange(0, 3).map(f).return",
        "//\nrange(0, 3).map(f).return",
        "range(0, 3) // c\n  // d\n  .map(f) // e\n  .return",
        "range(0, 3). // c\n map(f). // d\n return",
        "range( // c\n 0 // d\n , // e\n 3 // f\n ) // g\n .map( // h\n f // i\n ) // j\n .return",
        "/// doc\n//! inner\n//// four\nrange(0, 3).map(f).return",
        "// { ( [ \" ' /* */ } )\nrange(0, 3).map(f).return",
        "// \u{fc}\u{1f600}\nrange(0, 3).map(f).return",
    ] {
        assert_same_program(commented, plain);
    }
}

#[test]
fn a_program_of_only_comments_is_empty() {
    assert_same_program("// c", "");
    assert_same_program("// c\n// d\n", "");
}

#[test]
fn comments_are_accepted_between_every_top_level_expression_and_stage() {
    assert_same_program(
        "x = // c\n range(0, 3) // d\n // e\n .filter(p) // f\ny // g\n = x // h\ny.return // i",
        "x = range(0, 3).filter(p)\ny = x\ny.return",
    );
    assert_same_program(
        "select_all( // c\n range(0, 1) // d\n , // e\n range(1, 2).map(f) // f\n ).return",
        "select_all(range(0, 1), range(1, 2).map(f)).return",
    );
}

#[test]
fn comments_are_accepted_inside_declarations() {
    assert_same_program(
        "struct // a\n Row // b\n { // c\n a // d\n : // e\n i32 // f\n , // g\n b: Option<i32> // h\n , // i\n c: int[0, // j\n 10 // k\n ] // l\n } // m",
        "struct Row { a: i32, b: Option<i32>, c: int[0, 10] }",
    );
    assert_same_program(
        "enum E { // a\n A = \"a\" // b\n , // c\n B // d\n , // e\n default C // f\n , // g\n } // h",
        "enum E { A = \"a\", B, default C, }",
    );
    assert_same_program(
        "fn // a\n f // b\n ( // c\n x // d\n : // e\n & // f\n i32 // g\n ) // h\n -> // i\n i32 // j\n { x + 1 } // k",
        "fn f(x: &i32) -> i32 { x + 1 }",
    );
}

#[test]
fn a_comment_touching_a_parameter_or_return_type_is_not_part_of_it() {
    assert_same_program(
        "fn f(x: i32// )\n, y: i32) -> i32// {\n{ x + y }",
        "fn f(x: i32, y: i32) -> i32 { x + y }",
    );
    assert!(marigold_parse("fn f(x: Vec<i32 // >\n>) -> [i32; // ]\n 2] { [0, 1] }").is_ok());
}

#[test]
fn double_slashes_in_strings_are_not_comments() {
    let read = marigold_parse(
        "read_file(\"a//b.csv\", csv, struct=Row).ok().write_file(\"https://x//y\", csv) // c",
    )
    .unwrap();
    assert!(read.contains("\"a//b.csv\""), "{read}");
    assert!(read.contains("\"https://x//y\""), "{read}");
    assert_same_program(
        "enum U { A = \"http://a\" } // c",
        "enum U { A = \"http://a\" }",
    );
}

#[test]
fn fn_bodies_keep_their_comments_and_strings() {
    let body = "{ // } \"\n let u = \"http://}\"; /* } */ u.len() }";
    let out = marigold_parse(&format!("// c\nfn f() -> usize {body} // d")).unwrap();
    assert!(out.contains(&body[1..body.len() - 1]), "{out}");
}

#[test]
fn block_comments_are_still_only_accepted_in_fn_bodies() {
    assert!(marigold_parse("/* c */ range(0, 3).return").is_err());
}

#[test]
fn source_ranges_do_not_include_trailing_comments() {
    let src = "// h\nx = range(0, 3) // a\n  .map(f) // b\n\n// c\nx // d\n  .return // e\n";
    let streams: Vec<&str> = marigold_stream_complexities(src)
        .unwrap()
        .into_iter()
        .map(|n| &src[n.range.start..n.range.end])
        .collect();
    assert_eq!(
        streams,
        vec!["x = range(0, 3) // a\n  .map(f)", "x // d\n  .return"]
    );
    let nodes: Vec<&str> = marigold_node_ids(src, "p")
        .into_iter()
        .map(|n| &src[n.range.start..n.range.end])
        .collect();
    assert_eq!(
        nodes,
        vec![
            "x = range(0, 3) // a\n  .map(f)",
            "range(0, 3)",
            "map(f)",
            "x",
            "return"
        ]
    );
    let program = marigold_grammar::marigold_generate(src).unwrap();
    for segment in program.map.segments() {
        let text = &src[segment.source.start..segment.source.end];
        assert!(
            !text.ends_with("// a") && !text.ends_with("// b") && !text.ends_with("// e"),
            "{text:?}"
        );
    }
}

#[test]
fn node_ids_ignore_comments_as_the_macro_does() {
    let plain = "x = range(0, 3).map(f)\nx.return\nrange(0, 2).return";
    let commented =
        "// a\nx = range(0, 3) // \"\n .map(f)\nx // b\n.return\nrange(0, // c\n 2).return";
    let ids = |src: &str| {
        marigold_node_ids(src, "p")
            .into_iter()
            .map(|n| (n.id, n.content_hash))
            .collect::<Vec<_>>()
    };
    assert_eq!(ids(commented), ids(plain));
}

#[test]
fn symbols_and_analysis_see_through_comments() {
    let src = "// x.return\nx = range(0, 3) // y\nx.return";
    assert_eq!(marigold_symbols(src).declarations.len(), 1);
    assert_eq!(marigold_symbols(src).references.len(), 1);
    assert!(marigold_analyze(src).is_ok());
}

#[test]
fn recovery_after_a_syntax_error_is_not_confused_by_comments() {
    for src in [
        "// (\na = range(0, 1)\nb = range(\nc = range(0, 1)",
        "a = range(0, 1) // \"\nb.nope(\nc = range(0, 1)",
        "a = range(0, 1) // ends with a dot.\nb.nope(\nc = range(0, 1)",
    ] {
        let names: Vec<String> = marigold_symbols(src)
            .declarations
            .into_iter()
            .map(|d| d.name)
            .collect();
        assert!(names.contains(&"a".to_string()), "{src:?}: {names:?}");
    }
    let diags = marigold_check("// (\nrange(0, 1).return\nrange(0, 1).retur");
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert!(diags[0].range.start >= 24, "{diags:?}");
}
