//! Comments outside function bodies (issue #400, task T6, gate (a)).
//!
//! `marigold run` used to paste the program into `m!()`, where rustc strips every comment before
//! the macro sees a token, so a program with `// note` between its expressions ran. `run` now
//! compiles the file `marigold emit` prints, which goes through this grammar, so the grammar must
//! accept what the macro accepted or `run` rejects programs that work today.
//!
//! Oracle: every case marks its comments with `OPEN` and `CLOSE`. The test derives two texts from
//! it: the source with the comments in place, and the same source with every comment byte
//! replaced by a blank (line breaks kept, one blank per UTF-8 byte), which the grammar accepted
//! before this change. Generated Rust, source map and diagnostics of the two must be identical,
//! offsets included, because a comment is exactly as much whitespace as its blanked twin.

use marigold_grammar::{marigold_check, marigold_generate, marigold_parse, marigold_symbols};

const OPEN: char = '\u{1}';
const CLOSE: char = '\u{2}';

fn with_comments(marked: &str) -> String {
    marked.replace([OPEN, CLOSE], "")
}

fn blanked(marked: &str) -> String {
    let mut out = String::new();
    let mut inside = false;
    for c in marked.chars() {
        match c {
            OPEN => inside = true,
            CLOSE => inside = false,
            '\n' | '\r' => out.push(c),
            _ if inside => out.extend(std::iter::repeat_n(' ', c.len_utf8())),
            _ => out.push(c),
        }
    }
    out
}

const CASES: &[(&str, &str)] = &[
    ("line comment before the program", "\u{1}// a note\u{2}\nrange(0, 3).return"),
    ("line comment after the program, no final newline", "range(0, 3).return \u{1}// done\u{2}"),
    ("line comment after the program, final newline", "range(0, 3).return\u{1}// done\u{2}\n"),
    (
        "line comment between two expressions",
        "range(0, 3).return\n\u{1}// second\u{2}\nrange(5, 7).return\n",
    ),
    (
        "line comment between stream functions",
        "fn f(x: i32) -> i32 { x }\nrange(0, 3) \u{1}// mid\u{2}\n    .map(f)\n    .return\n",
    ),
    (
        "line comment after a stream function",
        "fn f(x: i32) -> i32 { x }\nrange(0, 3).map(f) \u{1}// mid\u{2}\n    .return\n",
    ),
    (
        "block comment between the input and the output",
        "range(0, 3)\u{1}/* mid */\u{2}.return",
    ),
    (
        "block comment inside the argument list",
        "range(\u{1}/* from */\u{2}0, \u{1}/* to */\u{2}3).return",
    ),
    (
        "multi-line block comment with a blank line",
        "\u{1}/* line one\n\n   line two */\u{2}\nrange(0, 3).return\n",
    ),
    (
        "comment that mentions code, strings and braces",
        "\u{1}// fn f() -> i32 { \"unbalanced ' } range(0,\u{2}\nrange(0, 3).return\n",
    ),
    (
        "comment with multibyte characters",
        "\u{1}// caf\u{e9} \u{1f600} \u{65e5}\u{672c}\u{2}\nrange(0, 3).return\n",
    ),
    (
        "doc comment lines before a function",
        "\u{1}/// Doubles.\u{2}\n\u{1}//! inner\u{2}\nfn f(x: i32) -> i32 { x * 2 }\nrange(0, 3).map(f).return\n",
    ),
    (
        "CRLF line endings around comments",
        "\u{1}// one\u{2}\r\nrange(0, 3) \u{1}// two\u{2}\r\n    .return\r\n\u{1}// three\u{2}\r\n",
    ),
    (
        "line comment before a closing parenthesis",
        "range(0, 3 \u{1}// to\u{2}\n).return\n",
    ),
    (
        "line comment before a closing brace of a function",
        "fn f(x: i32) -> i32 {\n    x\n}\nrange(0, 3).map(f \u{1}// the fn\u{2}\n).return\n",
    ),
    (
        "nested block comment before the program",
        "\u{1}/* a /* nested */ still a comment */\u{2}\nrange(0, 3).return\n",
    ),
    (
        "nested block comment in the argument list",
        "range(0, \u{1}/* /* one */ /* two */ */\u{2}3).return\n",
    ),
    (
        "nested block comment that contains a line comment marker and a quote",
        "\u{1}/* a // b /* \" */ c */\u{2}\nrange(0, 3).return\n",
    ),
    (
        "deeply nested block comments",
        "\u{1}/*/*/*/*/*/*/*/*/* deep */*/*/*/*/*/*/*/*/\u{2}\nrange(0, 3).return\n",
    ),
    (
        "nested block comment after a stream function",
        "fn f(x: i32) -> i32 { x }\nrange(0, 3).map(f) \u{1}/* a /* b */ c */\u{2}\n    .return\n",
    ),
    (
        "comment only",
        "\u{1}// nothing to run\u{2}\n",
    ),
    (
        "block comment only",
        "\u{1}/* nothing */\u{2}",
    ),
    (
        "comment between struct fields and enum variants",
        "struct P {\n    x: i32, \u{1}// the x\u{2}\n    y: i32, \u{1}/* the y */\u{2}\n}\nenum E {\n    A, \u{1}// first\u{2}\n    B,\n}\nrange(0, 3).return\n",
    ),
    (
        "comment between a stream variable and its use",
        "x = range(0, 5) \u{1}// declared\u{2}\n\u{1}// used\u{2}\nx.return\n",
    ),
    (
        "comment markers inside the quoted string of a path stay text",
        "range(0, 3).write_file(\"out//dir/*file*.csv\", csv) \u{1}// really a comment\u{2}\n",
    ),
];

#[test]
fn comments_outside_function_bodies_are_accepted_and_are_exactly_whitespace() {
    for (name, marked) in CASES {
        let (commented, blank) = (with_comments(marked), blanked(marked));
        assert_eq!(
            commented.len(),
            blank.len(),
            "{name}: the twin keeps every offset"
        );
        let twin = marigold_generate(&blank)
            .unwrap_or_else(|e| panic!("{name}: the blanked twin must parse: {e:?}"));
        let program = marigold_generate(&commented)
            .unwrap_or_else(|e| panic!("{name}: a program with comments must parse: {e:?}"));
        assert_eq!(program.rust, twin.rust, "{name}: same generated Rust");
        assert_eq!(
            program.map.segments(),
            twin.map.segments(),
            "{name}: same source map"
        );
        assert_eq!(marigold_parse(&commented).unwrap(), program.rust, "{name}");
        assert!(
            marigold_check(&commented).is_empty(),
            "{name}: {:?}",
            marigold_check(&commented)
        );
    }
}

#[test]
fn a_path_that_looks_like_a_comment_is_kept_in_the_generated_code() {
    let src = "range(0, 3).write_file(\"out//dir/*file*.csv\", csv)";
    let program = marigold_generate(src).unwrap();
    assert!(
        program.rust.contains("out//dir/*file*.csv"),
        "{}",
        program.rust
    );
}

#[test]
fn comments_inside_function_bodies_still_reach_the_generated_code() {
    let src = "fn f(x: i32) -> i32 {\n    // in the body\n    x /* and here */\n}\nrange(0, 3).map(f).return\n";
    let program = marigold_generate(src).unwrap();
    assert!(program.rust.contains("// in the body"), "{}", program.rust);
    assert!(program.rust.contains("/* and here */"), "{}", program.rust);
}

#[test]
fn an_unterminated_block_comment_is_a_syntax_error() {
    for src in [
        "range(0, 3).return /* never closed",
        "/* never closed\nrange(0, 3).return",
        "range(0, 3).return /* closed *",
        "/* a /* nested */ range(0, 3).return",
        "/* a /* b /* c */ */ range(0, 3).return",
        "range(0, 3).return /*/* */",
        "range(0, 3) /* a /* b */ c .return",
    ] {
        assert!(marigold_generate(src).is_err(), "{src:?}");
        assert!(
            marigold_check(src).iter().any(|d| d.is_error()),
            "{src:?}: check reports it"
        );
    }
}

#[test]
fn a_single_slash_is_still_not_a_comment() {
    for src in [
        "/ range(0, 3).return",
        "range(0, 3).return /",
        "range(0, 3) / .return",
    ] {
        assert!(marigold_generate(src).is_err(), "{src:?}");
    }
}

#[test]
fn a_syntax_error_after_a_comment_is_reported_where_the_blanked_twin_reports_it() {
    for marked in [
        "\u{1}// a note\u{2}\nrange(0, 3).retur\n",
        "range(0, 3).return\n\u{1}/* a\n note */\u{2}\nrange(0, 3).retur\n",
        "\u{1}// a \"quoted word\u{2}\nrange(0, 3).retur\nrange(0, 3).return\n",
        "\u{1}// it's\u{2}\nrange(0, 3).return\n\u{1}// a \"quote\u{2}\nrange(0, 3).retur\n",
    ] {
        let (commented, blank) = (with_comments(marked), blanked(marked));
        let diagnostics = marigold_check(&commented);
        assert!(diagnostics.iter().any(|d| d.is_error()), "{marked:?}");
        assert_eq!(
            serde_json::to_value(&diagnostics).unwrap(),
            serde_json::to_value(marigold_check(&blank)).unwrap(),
            "{marked:?}: same diagnostics, same offsets"
        );
    }
}

#[test]
fn recovery_keeps_indexing_the_chunks_that_parse_when_a_comment_has_a_quote() {
    for marked in [
        "\u{1}// a \"quote\u{2}\nx = range(0, 5)\nrange(0, 1).retur\nx.return\n",
        "x = range(0, 5)\n\u{1}// don't \"stop\u{2}\nrange(0, 1).retur\nx.return\n",
    ] {
        let (commented, blank) = (with_comments(marked), blanked(marked));
        let index = marigold_symbols(&commented);
        let twin = marigold_symbols(&blank);
        assert_eq!(index.declarations.len(), 1, "{marked:?}");
        assert_eq!(
            serde_json::to_value(&index.declarations).unwrap(),
            serde_json::to_value(&twin.declarations).unwrap(),
            "{marked:?}"
        );
        assert_eq!(
            serde_json::to_value(&index.references).unwrap(),
            serde_json::to_value(&twin.references).unwrap(),
            "{marked:?}"
        );
    }
}

#[test]
fn node_ids_and_content_hashes_ignore_comments() {
    use marigold_grammar::marigold_node_ids;

    let key = |src: &str| -> Vec<(String, String, usize, usize, String)> {
        marigold_node_ids(src, "program")
            .iter()
            .map(|n| {
                (
                    n.id.as_str().to_string(),
                    format!("{:?}", n.kind),
                    n.expr_index,
                    n.ordinal,
                    n.content_hash.clone(),
                )
            })
            .collect()
    };
    let mut compared = 0;
    for (name, marked) in CASES {
        let (commented, blank) = (with_comments(marked), blanked(marked));
        assert_eq!(key(&commented), key(&blank), "{name}");
        compared += key(&blank).len();
    }
    assert!(
        compared >= 20,
        "the cases hold nodes to compare: {compared}"
    );
}

#[test]
fn a_comment_inside_a_stream_does_not_change_its_node_ids() {
    use marigold_grammar::marigold_node_ids;

    let plain = marigold_node_ids("range(0, 3).map(f).return", "p");
    let commented = marigold_node_ids("range(0, 3) /* \"x */ .map(f) // y\n .return", "p");
    let ids = |nodes: &[marigold_grammar::NodeInfo]| -> Vec<String> {
        nodes.iter().map(|n| n.id.as_str().to_string()).collect()
    };
    assert_eq!(ids(&plain), ids(&commented));
    assert_eq!(plain.len(), 3);
}

#[test]
fn nested_block_comments_end_where_rust_ends_them() {
    let twin = "range(0, 3).return\n";
    for depth in [1usize, 2, 8, 64] {
        let comment = format!("{}x{}", "/* ".repeat(depth), " */".repeat(depth));
        let src = format!("{comment}\n{twin}");
        assert_eq!(
            marigold_generate(&src).unwrap().rust,
            marigold_generate(twin).unwrap().rust,
            "depth {depth}"
        );
        let too_few = format!(
            "{}x{}\n{twin}",
            "/* ".repeat(depth),
            " */".repeat(depth - 1)
        );
        assert!(
            marigold_generate(&too_few).is_err(),
            "depth {depth}: one */ short"
        );
        let one_more_closer = format!("{comment} */\n{twin}");
        assert!(
            marigold_generate(&one_more_closer).is_err(),
            "depth {depth}: a stray */ is not a comment"
        );
    }
}

#[test]
fn nested_comments_do_not_change_node_ids_and_recovery_survives_them() {
    let plain = "range(0, 3).return\nrange(5, 7).return\n";
    let nested = "/* a /* b */ \" */\nrange(0, 3).return\n/* c /* d */ e */\nrange(5, 7).return\n";
    assert_eq!(
        marigold_generate(nested).unwrap().rust,
        marigold_generate(plain).unwrap().rust
    );
    let broken = "/* a /* b */ \" */\nrange(0, 3).retur\n/* c /* d */ e */\nrange(5, 7).return\n";
    let diagnostics = marigold_check(broken);
    assert!(diagnostics.iter().any(|d| d.is_error()));
}

mod corners {
    use marigold_grammar::{marigold_check, marigold_generate, marigold_symbols};

    fn blank(src: &str) -> String {
        let mut out = String::new();
        let mut rest = src;
        while let Some(at) = rest.find("/*") {
            out.push_str(&rest[..at]);
            let end = rest[at..].find("*/").unwrap() + at + 2;
            out.push_str(&" ".repeat(end - at));
            rest = &rest[end..];
        }
        out.push_str(rest);
        out
    }

    #[test]
    fn a_block_comment_after_the_last_token_of_a_declaration_is_trimmed_like_blanks() {
        for commented in [
            "x = range(0, 5) /* declared */\nx.return\n",
            "x = range(0, 5)/**/\nx.return\n",
            "x = range(0, 5).map(f) /* a */ /* b */\nx.return\n",
            "enum E { A /* a */ }\nrange(0, 3).return\n",
            "struct S { a: i32 /* a */ }\nrange(0, 3).return\n",
        ] {
            let blanked = blank(commented);
            assert_eq!(commented.len(), blanked.len());
            let a = marigold_generate(commented).unwrap();
            let b = marigold_generate(&blanked).unwrap();
            assert_eq!(a.rust, b.rust, "{commented:?}");
            assert_eq!(a.map.segments(), b.map.segments(), "{commented:?}");
            assert_eq!(
                marigold_check(commented).len(),
                marigold_check(&blanked).len()
            );
        }
    }

    #[test]
    fn a_bare_carriage_return_does_not_end_a_line_comment() {
        let src = "// a\rrange(0, 1).return\nrange(0, 3).return\n";
        let program = marigold_generate(src).expect("the whole first line is a comment");
        let twin = marigold_generate("// a\r                \nrange(0, 3).return\n").unwrap();
        assert_eq!(program.rust, twin.rust);
    }

    #[test]
    fn a_block_comment_that_starts_with_a_slash_after_the_star_is_one_comment() {
        let commented = "/*/ \" */\nx = range(0, 5)\nrange(0, 1).retur\nx.return\n";
        let blanked = "        \nx = range(0, 5)\nrange(0, 1).retur\nx.return\n";
        assert_eq!(commented.len(), blanked.len());
        let a = marigold_symbols(commented);
        let b = marigold_symbols(blanked);
        assert_eq!(a.declarations.len(), 1);
        assert_eq!(
            serde_json::to_value(&a.declarations).unwrap(),
            serde_json::to_value(&b.declarations).unwrap()
        );
    }

    #[test]
    fn comment_markers_inside_a_string_are_content_for_the_node_hashes() {
        use marigold_grammar::marigold_node_ids;
        let hashes = |src: &str| -> Vec<String> {
            marigold_node_ids(src, "p")
                .iter()
                .map(|n| n.content_hash.clone())
                .collect()
        };
        assert_ne!(
            hashes("range(0, 3).write_file(\"a//b.csv\", csv)"),
            hashes("range(0, 3).write_file(\"a//c.csv\", csv)"),
            "//b.csv must not be read as a comment"
        );
        assert_ne!(
            hashes("range(0, 3).write_file(\"a/*b*/x.csv\", csv)"),
            hashes("range(0, 3).write_file(\"a/*c*/x.csv\", csv)"),
        );
        assert_ne!(
            hashes("range(0, 3).write_file(\"a//b.csv\", csv)"),
            hashes("range(0, 3).write_file(\"a\", csv)"),
        );
    }

    #[test]
    fn nested_comments_keep_the_trailing_and_chunking_corners_right() {
        let (first, second) = ("/* a /* b */ c */", "/*/ /* \" */ */");
        let commented = format!("x = range(0, 5) {first}\n{second}\nx.return\n");
        let blanked = format!(
            "x = range(0, 5) {}\n{}\nx.return\n",
            " ".repeat(first.len()),
            " ".repeat(second.len())
        );
        assert_eq!(commented.len(), blanked.len());
        assert_eq!(
            marigold_generate(&commented).unwrap().rust,
            marigold_generate(&blanked).unwrap().rust
        );
        let comment = "/* a /* b */ \" */";
        let broken_commented = format!("{comment}\nx = range(0, 5)\nrange(0, 1).retur\nx.return\n");
        let broken_blanked = format!(
            "{}\nx = range(0, 5)\nrange(0, 1).retur\nx.return\n",
            " ".repeat(comment.len())
        );
        assert_eq!(
            serde_json::to_value(&marigold_symbols(&broken_commented).declarations).unwrap(),
            serde_json::to_value(&marigold_symbols(&broken_blanked).declarations).unwrap()
        );
    }

    #[test]
    fn recovery_treats_an_unterminated_comment_as_running_to_the_end() {
        let open = "x = range(0, 5)\n/* open /* nested */\ny = range(1, 2)\nx.return\n";
        let symbols = marigold_symbols(open);
        assert_eq!(
            symbols.declarations.len(),
            0,
            "`y` is inside the comment that never closes, and so is the end of the chunk that \
             holds `x`: {:?}",
            symbols.declarations
        );
        let closed = "x = range(0, 5)\n/* open /* nested */ */\ny = range(1, 2)\nx.return\n";
        assert_eq!(marigold_symbols(closed).declarations.len(), 2);
    }

    #[test]
    fn a_nested_block_comment_in_a_function_body_may_hold_unbalanced_braces() {
        let src = "fn f(x: i32) -> i32 { /* } /* } */ } */ x }\nrange(0, 3).map(f).return\n";
        let program = marigold_generate(src).expect("the braces are inside the comment");
        assert!(
            program.rust.contains("/* } /* } */ } */ x"),
            "the body is kept as written: {}",
            program.rust
        );
    }

    #[test]
    fn a_nested_block_comment_after_the_last_token_of_a_declaration_is_trimmed_like_blanks() {
        let comment = "/* a /* b */ c */";
        for tail in [
            comment.to_string(),
            format!("{comment} {comment}"),
            format!("// x\n{comment}"),
        ] {
            let commented = format!("x = range(0, 5) {tail}\nx.return\n");
            let blanked = format!(
                "x = range(0, 5) {}\nx.return\n",
                tail.chars()
                    .map(|c| if c == '\n' { '\n' } else { ' ' })
                    .collect::<String>()
            );
            assert_eq!(commented.len(), blanked.len());
            let a = marigold_generate(&commented).unwrap();
            let b = marigold_generate(&blanked).unwrap();
            assert_eq!(a.rust, b.rust);
            assert_eq!(a.map.segments(), b.map.segments(), "{tail:?}");
            assert_eq!(
                serde_json::to_value(&marigold_symbols(&commented).declarations).unwrap(),
                serde_json::to_value(&marigold_symbols(&blanked).declarations).unwrap(),
                "{tail:?}"
            );
        }
    }

    #[test]
    fn overlapping_markers_do_not_close_a_nested_comment_like_rust_does_not() {
        for src in [
            "/*/*/\nrange(0, 3).return",
            "range(0, 3).return /* /*/",
            "x = range(0, 5) /*/*/\nx.return\n",
        ] {
            assert!(
                marigold_generate(src).is_err(),
                "{src:?}: rustc: unterminated block comment"
            );
        }
    }

    #[test]
    fn overlapping_markers_inside_a_function_body_are_not_a_closed_comment_either() {
        for body in ["/*//*/", "/*/*//", "/*{/*/"] {
            let src = format!("fn f(x: i32) -> i32 {{ {body} }}\nrange(0, 3).map(f).return");
            assert!(
                marigold_generate(&src).is_err(),
                "{src:?}: rustc: unterminated block comment"
            );
        }
    }

    fn reference_accepts(text: &str, program: &str) -> bool {
        let bytes = text.as_bytes();
        let mut i = 0;
        loop {
            if text[i..] == *program {
                return true;
            }
            if text[i..].starts_with("//") {
                match text[i..].find('\n') {
                    Some(at) => i += at,
                    None => return false,
                }
            } else if text[i..].starts_with("/*") {
                let mut depth = 0usize;
                loop {
                    if text[i..].starts_with("/*") {
                        depth += 1;
                        i += 2;
                    } else if text[i..].starts_with("*/") {
                        depth -= 1;
                        i += 2;
                        if depth == 0 {
                            break;
                        }
                    } else if i < bytes.len() {
                        i += 1;
                    } else {
                        return false;
                    }
                }
            } else if text[i..].starts_with([' ', '\n']) {
                i += 1;
            } else {
                return false;
            }
        }
    }

    #[test]
    fn every_string_of_slashes_stars_blanks_and_newlines_is_a_comment_exactly_when_rust_says_so() {
        let alphabet = ['/', '*', ' ', '\n'];
        let program = "range(0, 3).return\n";
        let mut strings = vec![String::new()];
        let mut checked = 0;
        let mut accepted = 0;
        for _ in 0..6 {
            let longer: Vec<String> = strings
                .iter()
                .flat_map(|s| alphabet.iter().map(move |c| format!("{s}{c}")))
                .collect();
            for prefix in &longer {
                let text = format!("{prefix}\n{program}");
                let want = reference_accepts(&text, program);
                let got = marigold_generate(&text).is_ok();
                assert_eq!(
                    got, want,
                    "{text:?}: rustc strips comments before m!() runs"
                );
                checked += 1;
                accepted += usize::from(want);
            }
            strings = longer;
        }
        assert_eq!(checked, 5460);
        assert!(accepted > 500 && accepted < 5000, "{accepted}");
    }
}
