//! Tier 1 tests for `marigold_grammar::viewer` (issue #400, task T7): the page builder, the
//! escaping, determinism and the static properties of the shipped assets. Needs no node and no
//! browser. The behaviour of the script is covered by `viewer_js.rs` (node) and `viewer_e2e.rs`
//! (Chromium).
//!
//! Oracles used here:
//! * `serde_json::to_value(&EmitDocument)`   -- the embedded JSON must parse back to exactly it;
//! * `emit_schema::{validate_v1, check_semantics}` -- strict validator of the embedded document;
//! * `skeleton(page)`                        -- the page minus its data block must not depend on the document;
//! * the asset files themselves              -- no network or HTML-injection sinks, ASCII only, size budget.

mod common;
#[path = "common/emit_schema.rs"]
mod emit_schema;
#[path = "common/viewer.rs"]
mod viewer_common;

use emit_schema::{check_semantics, validate_v1};
use marigold_grammar::viewer::{
    content_security_policy, render_html, render_html_with, AsmLine, ViewerOptions,
};
use proptest::prelude::*;
use serde_json::{json, Value};
use viewer_common::{
    block, data_block, document_for, golden_programs, hostile_documents, skeleton, text_document,
};

const SCRIPT_JS: &str = include_str!("../src/viewer/viewer.js");
const STYLE_CSS: &str = include_str!("../src/viewer/viewer.css");
const PAGE_HTML: &str = include_str!("../src/viewer/page.html");

fn embedded(page: &str) -> Value {
    serde_json::from_str(data_block(page)).expect("the data block is JSON")
}

fn programs() -> Vec<(String, String)> {
    let mut v = golden_programs();
    v.push((
        "inline_all".into(),
        "struct S { a: u8 }\nx = range(0, 5)\nx.map(f).return".into(),
    ));
    v.push(("inline_empty".into(), String::new()));
    v
}

fn corpus_programs() -> Vec<(String, String)> {
    common::corpus()
        .into_iter()
        .filter_map(|p| {
            let src = std::fs::read_to_string(&p).ok()?;
            marigold_grammar::marigold_generate(&src).ok()?;
            Some((p.display().to_string(), src))
        })
        .collect()
}

#[test]
fn there_are_programs_to_test_with() {
    if std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../marigold/tests/golden/emit")
        .exists()
    {
        assert!(golden_programs().len() >= 20);
    }
}

#[test]
fn the_page_is_ascii_lf_only_and_deterministic_for_every_program() {
    for (name, src) in programs().into_iter().chain(corpus_programs()) {
        let doc = document_for(&src);
        let page = render_html(&doc);
        assert!(page.is_ascii(), "{name}: the page must be ASCII");
        assert!(
            !page.contains('\r') && !page.contains('\u{7f}') && !page.contains('\0'),
            "{name}: no CR, DEL or NUL in the page"
        );
        assert!(
            page.starts_with("<!doctype html>\n") && page.ends_with("</html>\n"),
            "{name}"
        );
        assert_eq!(page, render_html(&doc.clone()), "{name}: deterministic");
        assert_eq!(
            page,
            render_html_with(&doc, &ViewerOptions::new()),
            "{name}"
        );
    }
}

#[test]
fn the_embedded_document_is_the_emit_document_for_every_program() {
    for (name, src) in programs().into_iter().chain(corpus_programs()) {
        let doc = document_for(&src);
        let page = render_html(&doc);
        let value = embedded(&page);
        assert_eq!(value, serde_json::to_value(&doc).unwrap(), "{name}");
        validate_v1(&value).unwrap_or_else(|e| panic!("{name}: {e}"));
        check_semantics(&value).unwrap_or_else(|e| panic!("{name}: {e}"));
        assert_eq!(
            page.matches("id=\"marigold-document\"").count(),
            1,
            "{name}"
        );
    }
}

#[test]
fn the_page_minus_its_data_block_does_not_depend_on_the_document() {
    let reference = skeleton(&render_html(&document_for("range(0, 3).return")));
    for (name, src) in programs() {
        assert_eq!(
            skeleton(&render_html(&document_for(&src))),
            reference,
            "{name}"
        );
    }
    for hostile in hostile_documents() {
        assert_eq!(
            skeleton(&render_html(&hostile.1)),
            reference,
            "{}",
            hostile.0
        );
    }
}

#[test]
fn hostile_documents_cannot_break_out_of_the_data_block() {
    for (name, doc) in hostile_documents() {
        let page = render_html(&doc);
        assert!(page.is_ascii(), "{name}");
        let lower = page.to_ascii_lowercase();
        assert_eq!(
            lower.matches("</script").count(),
            2,
            "{name}: data and code only"
        );
        assert_eq!(lower.matches("<script").count(), 2, "{name}");
        assert_eq!(lower.matches("<style").count(), 1, "{name}");
        assert_eq!(lower.matches("<!--").count(), 0, "{name}");
        assert_eq!(
            page.matches("id=\"marigold-document\"").count(),
            1,
            "{name}"
        );
        let data = data_block(&page);
        for forbidden in ['<', '>', '&', '\u{2028}', '\u{2029}', '\0', '\r', '\n'] {
            assert!(!data.contains(forbidden), "{name}: {forbidden:?}");
        }
        assert_eq!(
            embedded(&page),
            serde_json::to_value(&doc).unwrap(),
            "{name}"
        );
    }
}

#[test]
fn the_content_security_policy_forbids_everything_but_the_two_inline_blocks() {
    let page = render_html(&document_for("range(0, 3).return"));
    let policy = block(
        &page,
        "http-equiv=\"Content-Security-Policy\" content=\"",
        "\">",
    );
    assert_eq!(policy, content_security_policy());
    let directives: Vec<&str> = policy.split("; ").collect();
    let names: Vec<&str> = directives
        .iter()
        .map(|d| d.split(' ').next().unwrap())
        .collect();
    assert_eq!(
        names,
        [
            "default-src",
            "script-src",
            "style-src",
            "img-src",
            "connect-src",
            "font-src",
            "frame-src",
            "object-src",
            "base-uri",
            "form-action"
        ]
    );
    assert_eq!(directives[0], "default-src 'none'");
    for d in &directives[3..] {
        assert!(d.ends_with(" 'none'"), "{d}");
    }
    for d in &directives[1..3] {
        let sources: Vec<&str> = d.split(' ').skip(1).collect();
        assert_eq!(sources.len(), 1, "{d}");
        assert!(
            sources[0].starts_with("'sha256-") && sources[0].ends_with('\''),
            "{d}"
        );
    }
    for bad in ["unsafe", "http", "*", "data:", "blob:", "nonce"] {
        assert!(!policy.contains(bad), "{bad}");
    }
    let meta_at = page.find("Content-Security-Policy").unwrap();
    assert!(meta_at < page.find("<script").unwrap() && meta_at < page.find("<style").unwrap());
    assert!(page[..1024].contains("<meta charset=\"utf-8\">"));
}

#[test]
fn the_page_structure_is_what_the_script_expects() {
    let page = render_html(&document_for("range(0, 3).return"));
    for id in [
        "mv-title",
        "mv-meta",
        "mv-copy",
        "mv-clear",
        "mv-wrap",
        "mv-theme",
        "mv-readout",
        "mv-status",
        "mv-banner",
        "mv-outline-tree",
        "mv-panes",
        "mv-source",
        "mv-rust",
        "mv-asm",
        "mv-asm-body",
        "marigold-document",
    ] {
        assert_eq!(page.matches(&format!(" id=\"{id}\"")).count(), 1, "{id}");
        assert!(
            SCRIPT_JS.contains(id)
                || id.starts_with("mv-h")
                || id == "mv-title"
                || id == "mv-panes",
            "{id}"
        );
    }
    assert!(page.contains("<html lang=\"en\">"));
    assert_eq!(page.matches("<main").count(), 1);
    assert_eq!(page.matches("<h1").count(), 1);
    assert!(page.contains("role=\"status\" aria-live=\"polite\""));
    assert!(
        page.contains("id=\"mv-banner\" class=\"mv-banner\" role=\"alert\" hidden"),
        "the invariant banner is an alert"
    );
    assert!(
        page.contains("<body class=\"mv-wrap\">"),
        "lines wrap by default"
    );
    assert!(page.contains("id=\"mv-wrap\" aria-pressed=\"true\""));
    assert!(page.contains("name=\"viewport\"") && page.contains("name=\"color-scheme\""));
    assert!(page.contains("<noscript>"));
    for line in PAGE_HTML.lines() {
        assert!(
            !line.contains("src=") && !line.contains("href=\"http"),
            "{line}"
        );
    }
}

fn elided_skeleton(page: &str) -> String {
    let page = skeleton(page);
    let style = block(&page, "<style>", "</style>").to_string();
    let script = page
        .rfind("<script>")
        .map(|at| &page[at + 8..page.rfind("</script>").unwrap()])
        .unwrap()
        .to_string();
    let page = page
        .replacen(&style, "{STYLE}", 1)
        .replacen(&script, "{SCRIPT}", 1);
    let policy = block(&page, "content=\"", "\">").to_string();
    let hashes: Vec<&str> = policy
        .split('\'')
        .filter(|p| p.starts_with("sha256-"))
        .collect();
    assert_eq!(hashes.len(), 2);
    page.replace(hashes[0], "sha256-{SCRIPT_HASH}")
        .replace(hashes[1], "sha256-{STYLE_HASH}")
}

#[test]
fn the_page_skeleton_matches_the_golden() {
    let path =
        std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/golden/viewer/skeleton.html");
    let got = elided_skeleton(&render_html(&document_for("range(0, 3).return")));
    if std::env::var_os("UPDATE_GOLDEN").is_some() {
        std::fs::write(&path, &got).unwrap();
    }
    assert_eq!(got, std::fs::read_to_string(&path).unwrap());
}

#[test]
fn a_title_is_escaped_and_defaults_to_a_fixed_text() {
    let doc = document_for("range(0, 3).return");
    let page = render_html_with(
        &doc,
        &ViewerOptions::new().with_title("<img src=x onerror=1> & \"q\" 'a' \u{e9}"),
    );
    assert!(page.contains(
        "<title>&lt;img src=x onerror=1&gt; &amp; &quot;q&quot; &#39;a&#39; &#xe9;</title>"
    ));
    assert!(!page.contains("<img"));
    assert!(render_html(&doc).contains("<title>Marigold source map</title>"));
}

#[test]
fn the_heading_names_the_program_when_a_title_is_given() {
    let doc = document_for("range(0, 3).return");
    let named = render_html_with(&doc, &ViewerOptions::new().with_title("my <prog> & co"));
    assert!(named.contains("<h1 id=\"mv-title\">my &lt;prog&gt; &amp; co</h1>"));
    assert_eq!(named.matches("<h1").count(), 1);
    assert!(
        render_html(&doc).contains("<h1 id=\"mv-title\">Marigold source and generated Rust</h1>")
    );
}

#[test]
fn the_assembly_seam_adds_an_asm_key_and_nothing_else() {
    let doc = document_for("range(0, 3).return");
    let plain = embedded(&render_html(&doc));
    assert!(plain.get("asm").is_none());
    let lines = vec![
        AsmLine::new("mov eax, 1", Some(10..20)),
        AsmLine::new("</script>", None),
    ];
    let page = render_html_with(&doc, &ViewerOptions::new().with_asm(lines));
    let mut with = embedded(&page);
    assert_eq!(
        with["asm"],
        json!([{"text": "mov eax, 1", "generated": {"start": 10, "end": 20}}, {"text": "</script>", "generated": null}])
    );
    with.as_object_mut().unwrap().remove("asm");
    assert_eq!(with, plain);
    validate_v1(&with).unwrap();
    assert_eq!(page.to_ascii_lowercase().matches("</script").count(), 2);
    assert_eq!(skeleton(&page), skeleton(&render_html(&doc)));
}

#[test]
fn the_shipped_assets_have_no_network_access_or_html_injection_sinks() {
    for sink in [
        "innerHTML",
        "outerHTML",
        "insertAdjacentHTML",
        "document.write",
        "eval(",
        "new Function",
        "setTimeout(\"",
        "srcdoc",
        "fetch(",
        "XMLHttpRequest",
        "WebSocket",
        "EventSource",
        "sendBeacon",
        "importScripts",
        "import(",
        "localStorage",
        "sessionStorage",
        "document.cookie",
        "window.open",
        "location.assign",
        "location.replace",
        "http://",
        "https://",
        "createContextualFragment",
        "DOMParser",
        "setAttribute('on",
        "setAttribute('style",
        "setAttribute('src",
        "setAttribute('href",
    ] {
        assert!(!SCRIPT_JS.contains(sink), "viewer.js uses {sink}");
    }
    for bad in ["url(", "@import", "http", "expression("] {
        assert!(!STYLE_CSS.contains(bad), "viewer.css uses {bad}");
    }
    for (name, text) in [
        ("viewer.js", SCRIPT_JS),
        ("viewer.css", STYLE_CSS),
        ("page.html", PAGE_HTML),
    ] {
        assert!(text.is_ascii(), "{name} must be ASCII");
        assert!(!text.contains('\r'), "{name}");
    }
    let lower = SCRIPT_JS.to_ascii_lowercase();
    assert!(!lower.contains("</script") && !lower.contains("<!--") && !lower.contains("<script"));
    assert!(!STYLE_CSS.to_ascii_lowercase().contains("</style"));
}

#[test]
fn the_fixed_part_of_the_page_stays_within_its_budget() {
    let fixed = SCRIPT_JS.len() + STYLE_CSS.len() + PAGE_HTML.len();
    assert!(fixed <= 90_000, "assets are {fixed} bytes");
    let doc = document_for("range(0, 3).return");
    let page = render_html(&doc);
    let json = serde_json::to_string(&doc).unwrap();
    assert!(
        page.len() <= fixed + json.len() + 1_200,
        "{} vs {}",
        page.len(),
        fixed + json.len()
    );
    let program: String = (0..2000)
        .map(|i| format!("range(0, {i}).map(f).return\n"))
        .collect();
    let big = document_for(&program);
    let big_json = serde_json::to_string(&big).unwrap();
    let big_page = render_html(&big);
    assert!(big.segments.len() >= 4000);
    assert!(big_page.len() < fixed + big_json.len() + 1_200 + big_json.len() / 50);
}

#[test]
fn the_page_grows_linearly_with_the_program() {
    let size = |n: usize| {
        let program: String = (0..n)
            .map(|i| format!("range(0, {i}).map(f).return\n"))
            .collect();
        render_html(&document_for(&program)).len()
    };
    let base = size(0);
    let (a, b) = (size(400) - base, size(800) - base);
    assert!(b * 100 <= a * 215 && b * 100 >= a * 185, "{a} -> {b}");
}

fn css_vars(block: &str) -> std::collections::BTreeMap<String, String> {
    block
        .split(';')
        .filter_map(|d| d.trim().strip_prefix("--").map(str::to_owned))
        .filter_map(|d| {
            d.split_once(':')
                .map(|(k, v)| (k.to_string(), v.to_string()))
        })
        .collect()
}

fn luminance(hex: &str) -> f64 {
    let c: Vec<f64> = (0..3)
        .map(|i| {
            let v = f64::from(u8::from_str_radix(&hex[1 + 2 * i..3 + 2 * i], 16).unwrap()) / 255.0;
            if v <= 0.03928 {
                v / 12.92
            } else {
                ((v + 0.055) / 1.055).powf(2.4)
            }
        })
        .collect();
    0.2126 * c[0] + 0.7152 * c[1] + 0.0722 * c[2]
}

fn contrast(a: &str, b: &str) -> f64 {
    let (x, y) = (luminance(a), luminance(b));
    (x.max(y) + 0.05) / (x.min(y) + 0.05)
}

#[test]
fn every_text_color_meets_wcag_aa_on_every_background_in_both_themes() {
    let light = css_vars(block(STYLE_CSS, ":root{color-scheme:light dark;", "}"));
    let media = css_vars(block(
        STYLE_CSS,
        "@media (prefers-color-scheme:dark){:root:not([data-theme=\"light\"]){",
        "}}",
    ));
    let forced = css_vars(block(
        STYLE_CSS,
        ":root[data-theme=\"dark\"]{color-scheme:dark;",
        "}",
    ));
    assert_eq!(
        media, forced,
        "automatic and forced dark must be the same palette"
    );
    for (theme, vars) in [("light", &light), ("dark", &media)] {
        assert_eq!(
            vars.keys().collect::<Vec<_>>(),
            light.keys().collect::<Vec<_>>(),
            "{theme}: same variables"
        );
        let texts: Vec<_> = vars
            .iter()
            .filter(|(k, _)| k.starts_with("t-") || ["fg", "muted", "accent"].contains(&k.as_str()))
            .collect();
        assert!(texts.len() >= 14);
        for bg in ["bg", "panel", "pri", "twin", "ctx", "link"] {
            for (name, color) in &texts {
                let ratio = contrast(color, &vars[bg]);
                assert!(
                    ratio >= 4.5,
                    "{theme}: {name} {color} on {bg} {} is {ratio:.2}",
                    vars[bg]
                );
            }
        }
        assert!(
            contrast(&vars["focus"], &vars["bg"]) >= 3.0,
            "{theme}: focus ring"
        );
        assert!(
            contrast(&vars["border"], &vars["bg"]) >= 3.0,
            "{theme}: borders"
        );
        assert!(
            contrast(&vars["muted"], &vars["chip"]) >= 4.5,
            "{theme}: marked characters"
        );
        assert!(
            contrast(&vars["accent"], &vars["bg"]) >= 3.0,
            "{theme}: highlight lines"
        );
    }
}

#[test]
fn the_stylesheet_has_the_required_media_queries() {
    for needle in [
        "@media (prefers-color-scheme:dark)",
        "@media (prefers-reduced-motion:reduce)",
        "@media (max-width:800px)",
        "@media (forced-colors:active)",
        "@media print",
        ":focus-visible",
    ] {
        assert!(STYLE_CSS.contains(needle), "{needle}");
    }
}

fn arb_text() -> impl Strategy<Value = String> {
    prop::collection::vec(
        prop_oneof![
            Just("</script>".to_string()),
            Just("<!--".to_string()),
            Just("&".to_string()),
            Just("\u{2028}".to_string()),
            Just("\u{1f600}".to_string()),
            Just("\0".to_string()),
            Just("\\".to_string()),
            Just("\"".to_string()),
            Just("\n".to_string()),
            "\\PC{0,6}",
        ],
        0..12,
    )
    .prop_map(|v| v.concat())
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(64))]

    #[test]
    fn any_text_round_trips_through_the_page(source in arb_text(), rust in arb_text()) {
        let doc = text_document(&source, &rust);
        let page = render_html(&doc);
        prop_assert!(page.is_ascii());
        prop_assert_eq!(page.to_ascii_lowercase().matches("</script").count(), 2);
        prop_assert_eq!(embedded(&page), serde_json::to_value(&doc).unwrap());
    }
}

#[test]
fn the_package_leaves_out_the_tests_that_read_the_rest_of_the_workspace() {
    let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR"));
    let manifest = std::fs::read_to_string(root.join("Cargo.toml")).unwrap();
    assert!(
        manifest.contains("\"tests/emit_document.rs\""),
        "Cargo.toml must exclude tests/emit_document.rs: it reads ../marigold/tests/golden/emit"
    );
    for target in ["viewer_js", "viewer_e2e"] {
        for pattern in [format!("tests/{target}.rs"), format!("tests/{target}/**")] {
            assert!(
                manifest.contains(&format!("\"{pattern}\"")),
                "Cargo.toml must exclude {pattern}: the script tests use the fixtures of ../marigold"
            );
        }
    }
}
