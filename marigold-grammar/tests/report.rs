//! Integration tests for `marigold_grammar::report` (issue #400, T5: ergonomics of mapped errors).
//!
//! Ground truth: the real rustc captures under `tests/fixtures/remap/*` (T4) and
//! `tests/fixtures/report/*` (T5), the independent Python oracle rows of T4
//! (`expected.jsonl`), and the literal expectations in this file. The renderer's own
//! output is never used to compute an expectation: positions, widths and covered text are
//! re-derived from the Marigold source by `report_support`.
mod report_support;

use marigold_grammar::marigold_generate;
use marigold_grammar::remap::{MappedDiagnostic, Remapper};
use marigold_grammar::report::*;
use marigold_grammar::rustc_json::RustcDiagnostic;
use proptest::prelude::*;
use report_support::*;
use serde_json::{json, Value};
use std::path::{Path, PathBuf};

const NAME: &str = "prog.marigold";
const CMD: &str = "marigold build";

const DEFAULT_FEATURES: bool = cfg!(not(any(
    feature = "io",
    feature = "tokio",
    feature = "async-std"
)));

type JsonEdit = Box<dyn Fn(&mut Value)>;

fn expect<'a>(src: &'a str, o: &'a RenderOptions) -> Expect<'a> {
    Expect {
        src,
        name: NAME,
        width: o.width.clamp(MIN_WIDTH, MAX_WIDTH),
        color: o.color,
        command: &o.command,
    }
}

struct Rendered {
    human: String,
    json: Value,
}

fn render_with(fx: &Fx, mapped: &[MappedDiagnostic], o: &RenderOptions) -> Rendered {
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, mapped);
    let human = report.render_human(o);
    let json = report.json_value(o);
    check_pair(&human, &json, &expect(&fx.src, o)).unwrap_or_else(|e| {
        panic!(
            "{}: validator failed: {e}\n--- human ---\n{human}\n--- json ---\n{json:#}",
            fx.name
        )
    });
    Rendered { human, json }
}

fn render_fx(dir: &str, name: &str, o: &RenderOptions) -> Rendered {
    let fx = load(dir, name);
    let mapped = remap_all(&fx);
    render_with(&fx, &mapped, o)
}

fn opts(detail: Detail) -> RenderOptions {
    RenderOptions::default().with_detail(detail)
}

fn all_fixtures() -> Vec<(&'static str, String)> {
    let mut v = Vec::new();
    for dir in ["remap", "report"] {
        let root = tests_root().join("fixtures").join(dir);
        let mut names: Vec<String> = std::fs::read_dir(&root)
            .unwrap()
            .filter_map(|e| e.ok())
            .filter(|e| e.path().join("bare.jsonl").exists())
            .map(|e| e.file_name().to_str().unwrap().to_string())
            .collect();
        names.sort();
        v.extend(
            names
                .into_iter()
                .map(|n| (if dir == "remap" { "remap" } else { "report" }, n)),
        );
    }
    v
}

fn lines_of(s: &str) -> Vec<&str> {
    s.lines().collect()
}

const WIDTHS: [usize; 4] = [60, 72, 80, 140];

#[test]
fn t01_every_real_fixture_renders_valid_human_and_json_at_every_level_width_and_colour() {
    let fixtures = all_fixtures();
    assert!(fixtures.len() >= 24, "{}", fixtures.len());
    let mut renders = 0;
    for (dir, name) in &fixtures {
        let fx = load(dir, name);
        let mapped = remap_all(&fx);
        for detail in Detail::ALL.iter().copied() {
            for width in WIDTHS {
                for color in [false, true] {
                    for show_noise in [false, true] {
                        let o = opts(detail)
                            .with_width(width)
                            .with_color(color)
                            .with_show_noise(show_noise)
                            .with_limit(2);
                        render_with(&fx, &mapped, &o);
                        renders += 1;
                    }
                }
            }
        }
    }
    assert!(renders >= 24 * 4 * 4 * 4, "{renders}");
}

#[test]
fn t02_colour_only_adds_escape_sequences() {
    for (dir, name) in all_fixtures() {
        let fx = load(dir, &name);
        let mapped = remap_all(&fx);
        for detail in Detail::ALL.iter().copied() {
            let plain = render_with(&fx, &mapped, &opts(detail).with_show_noise(true)).human;
            let colour = render_with(
                &fx,
                &mapped,
                &opts(detail).with_show_noise(true).with_color(true),
            )
            .human;
            assert_eq!(strip_ansi(&colour), plain, "{name} {detail:?}");
            assert!(!plain.contains('\x1b'), "{name}");
            if plain.contains("error") {
                assert!(colour.contains("\x1b[1;31m"), "{name}: errors are red");
            }
        }
    }
}

const S01_L1: &str = "error[E0425]: function `undefined_fn` is not defined
 --> prog.marigold:1:18 [d1]
  |
1 | range(0, 10).map(undefined_fn).write_file(\"out.csv\", csv)
  |                  ^^^^^^^^^^^^ not found in this scope
  = in `.map(undefined_fn)` of the output stream at 1:1
  = help: define `fn undefined_fn(...)` in this program, or fix the name used in
          `.map(...)`
  = more: marigold build --only d1 --detail context

1 error shown
";

#[test]
fn t03_the_most_common_mistake_reads_as_marigold_not_as_rust() {
    let r = render_fx("remap", "f01_undefined_fn", &opts(Detail::Snippet));
    assert_eq!(r.human, S01_L1);
    let l0 = render_fx("remap", "f01_undefined_fn", &opts(Detail::Summary)).human;
    assert_eq!(
        l0,
        "error[E0425]: function `undefined_fn` is not defined --> prog.marigold:1:18 [d1]\n\n1 error shown\nmore: marigold build --only d1 --detail snippet   (expand one diagnostic)\n"
    );
}

const S12_L1: &str = "error[E0308]: `match` arms have incompatible types
 --> prog.marigold:5:13 [d1]
  |
2 |     let y = match x {
  |             ---------
3 |         0 => 1,
  |              - this is found to be of type `{integer}`
4 |         _ => {
5 |             \"two\"
  |             ^^^^^ expected integer, found `&str`
6 |         }
7 |     };
  |     - `match` arms have incompatible types
  = in the body of fn `pick`
  = more: marigold build --only d1 --detail context

1 error shown; hidden: 3 warnings from generated code
more: marigold build --show-noise   (show hidden generated-code diagnostics)
";

#[test]
fn t04_a_multi_line_span_is_shown_with_its_first_and_last_line_and_the_inner_spans() {
    let r = render_fx("remap", "f15_multiline_span", &opts(Detail::Snippet));
    assert_eq!(r.human, S12_L1);
}

#[test]
fn t05_levels_disclose_cumulatively_and_each_level_names_the_next_one() {
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let mut previous: Option<Vec<String>> = None;
    for detail in Detail::ALL.iter().copied() {
        let r = render_with(&fx, &mapped, &opts(detail).with_limit(1));
        let lines: Vec<String> = lines_of(&r.human).iter().map(|l| l.to_string()).collect();
        if let Some(prev) = previous.filter(|_| detail != Detail::Snippet) {
            let kept = prev
                .iter()
                .filter(|l| !l.trim_start().starts_with("= more:") && !l.contains("shown"))
                .filter(|l| lines.contains(l))
                .count();
            let total = prev
                .iter()
                .filter(|l| !l.trim_start().starts_with("= more:") && !l.contains("shown"))
                .count();
            assert!(
                kept * 10 >= total * 8,
                "{detail:?} dropped content of the previous level: kept {kept} of {total}"
            );
        }
        let more: Vec<&String> = lines
            .iter()
            .filter(|l| {
                l.trim_start().starts_with("= more:")
                    || l.starts_with("more: marigold build --only")
            })
            .collect();
        match detail.deeper() {
            Some(next) => {
                assert_eq!(more.len(), 1, "{detail:?}");
                assert!(
                    more[0].contains(&format!("{CMD} --only d1 --detail {}", next.name())),
                    "{:?}",
                    more[0]
                );
            }
            None => assert!(more.is_empty(), "the deepest level offers nothing deeper"),
        }
        previous = Some(lines);
    }
}

#[test]
fn t06_level_zero_is_one_line_per_diagnostic_and_never_a_snippet() {
    let r = render_fx(
        "remap",
        "f06_mismatched_variable_types",
        &opts(Detail::Summary),
    );
    let l: Vec<&str> = lines_of(&r.human);
    assert_eq!(l.len(), 7, "{}", r.human);
    assert!(
        l[0].starts_with("error[E0277]: items of stream variable ") && l[0].contains(" ... "),
        "{}",
        l[0]
    );
    assert!(l[0].ends_with("--> prog.marigold:4:1~ [d1]"), "{}", l[0]);
    assert!(l.iter().take(3).all(|x| cols(x) <= 80));
    assert_eq!(l[4], "3 errors shown");
    assert_eq!(
        l[5],
        "~ marks an approximate position: the whole construct (~~: the whole expression)"
    );
    assert_eq!(
        l[6],
        "more: marigold build --only d1 --detail snippet   (expand one diagnostic)"
    );
    assert!(!r.human.contains(" | "), "no snippet rows at level 0");
}

#[test]
fn t07_raw_level_carries_rustcs_text_verbatim_and_lower_levels_never_do() {
    let fx = load("remap", "f01_undefined_fn");
    let raw = fx.diags[0].rendered.clone().unwrap();
    let mapped = remap_all(&fx);
    let r3 = render_with(&fx, &mapped, &opts(Detail::Raw)).human;
    for line in raw.trim_end().lines() {
        assert!(
            r3.contains(&format!("   | {line}")) || line.is_empty(),
            "{line:?}\n{r3}"
        );
    }
    for detail in [Detail::Summary, Detail::Snippet, Detail::Context] {
        let h = render_with(&fx, &mapped, &opts(detail)).human;
        assert!(
            !h.contains("--> src/gen.rs"),
            "{detail:?} leaks rustc's rendering"
        );
        let j = render_with(&fx, &mapped, &opts(detail)).json;
        assert!(j["diagnostics"][0].get("rendered").is_none(), "{detail:?}");
    }
    let j3 = render_with(&fx, &mapped, &opts(Detail::Raw)).json;
    assert_eq!(j3["diagnostics"][0]["rendered"], raw);
}

#[test]
fn t08_json_keys_are_exactly_the_documented_set_at_every_level() {
    for (dir, name) in all_fixtures() {
        let fx = load(dir, &name);
        let mapped = remap_all(&fx);
        for detail in Detail::ALL.iter().copied() {
            let j = render_with(
                &fx,
                &mapped,
                &opts(detail).with_show_noise(true).with_limit(100),
            )
            .json;
            assert_eq!(keys(&j), JSON_TOP_KEYS, "{name}");
            for d in j["diagnostics"].as_array().unwrap() {
                assert_eq!(
                    keys(d),
                    expected_diag_keys(detail.number() as u64),
                    "{name} {detail:?} {}",
                    d["id"]
                );
            }
        }
    }
}

#[test]
fn t09_json_levels_are_nested_every_field_of_a_lower_level_is_unchanged_in_a_higher_one() {
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let docs: Vec<Value> = Detail::ALL
        .iter()
        .map(|d| render_with(&fx, &mapped, &opts(*d).with_limit(5)).json)
        .collect();
    for pair in docs.windows(2) {
        let (lo, hi) = (&pair[0]["diagnostics"], &pair[1]["diagnostics"]);
        assert_eq!(lo.as_array().unwrap().len(), hi.as_array().unwrap().len());
        for (a, b) in lo.as_array().unwrap().iter().zip(hi.as_array().unwrap()) {
            for (k, v) in a.as_object().unwrap() {
                if k == "disclosure" {
                    continue;
                }
                assert_eq!(&b[k], v, "key {k} changed between levels");
            }
        }
    }
}

#[test]
fn t10_ids_follow_errors_then_warnings_and_visible_before_hidden_and_do_not_depend_on_options() {
    let fx = load("remap", "f19_assert_macro_in_library_file");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let ids = report.ids();
    assert_eq!(ids, ["d1", "d2", "d3", "d4"]);
    let a = render_with(&fx, &mapped, &opts(Detail::Summary)).json;
    let b = render_with(&fx, &mapped, &opts(Detail::Summary).with_show_noise(true)).json;
    let ida: Vec<&Value> = a["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| &d["id"])
        .collect();
    let idb: Vec<&Value> = b["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| &d["id"])
        .collect();
    assert_eq!(ida, [&json!("d1"), &json!("d2")]);
    assert_eq!(
        idb,
        [&json!("d1"), &json!("d2"), &json!("d3"), &json!("d4")]
    );
    for (x, y) in a["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .zip(b["diagnostics"].as_array().unwrap())
    {
        let (mut x, mut y) = (x.clone(), y.clone());
        for v in [&mut x, &mut y] {
            v["disclosure"]["next"] = Value::Null;
        }
        assert_eq!(
            x, y,
            "showing hidden diagnostics must not change the visible ones"
        );
    }
}

#[test]
fn t11_identical_diagnostics_are_merged_and_counted() {
    let r = render_fx(
        "remap",
        "f19_assert_macro_in_library_file",
        &opts(Detail::Summary),
    );
    let j = &r.json["diagnostics"];
    assert_eq!(j.as_array().unwrap().len(), 2, "{}", r.human);
    assert_eq!(j[0]["code"], "E0277");
    assert_eq!(j[0]["repeats"], 2);
    assert_eq!(j[1]["code"], "E0369");
    assert!(lines_of(&r.human)[0].ends_with("[d1 x2]"), "{}", r.human);
    assert_eq!(r.json["counts"]["errors"], 3);
    assert!(r.human.contains("3 errors shown"), "{}", r.human);
}

#[test]
fn t12_the_second_report_of_a_stage_function_error_in_generated_code_is_an_echo_not_a_second_problem(
) {
    for name in [
        "n02_map_wrong_param_type",
        "n03_filter_returns_non_bool",
        "n04_map_two_params",
    ] {
        let r = render_fx("report", name, &opts(Detail::Snippet));
        assert_eq!(r.json["diagnostics"].as_array().unwrap().len(), 1, "{name}");
        assert_eq!(r.json["counts"]["hidden_echo"], 1, "{name}");
        assert_eq!(
            r.json["counts"]["errors"], 2,
            "{name}: hidden errors still count as errors"
        );
        assert_eq!(
            r.json["hidden"],
            json!([{"id": "d2", "reason": "generated_echo"}]),
            "{name}"
        );
        assert!(
            r.human
                .contains("hidden: 1 error repeated inside generated code"),
            "{name}\n{}",
            r.human
        );
        let shown = render_fx("report", name, &opts(Detail::Summary).with_show_noise(true));
        assert_eq!(
            shown.json["diagnostics"].as_array().unwrap().len(),
            2,
            "{name}"
        );
        assert!(
            shown.json["diagnostics"][1]["location"]["role"] != "primary"
                || shown.json["diagnostics"][1]["location"].is_null(),
            "{name}"
        );
    }
}

#[test]
fn t13_an_error_that_only_exists_in_generated_code_is_never_hidden() {
    let fx = load("remap", "f01_undefined_fn");
    let mut mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let rendered = mapped[0].rendered.clone();
    mapped[0].primary.as_mut().unwrap().marigold = None;
    mapped[0].primary.as_mut().unwrap().segment = None;
    mapped[0].primary.as_mut().unwrap().precision = marigold_grammar::remap::Precision::Unmapped {
        reason: marigold_grammar::remap::UnmappedReason::Glue,
    };
    let _ = rendered;
    let r = render_with(&fx, &mapped, &opts(Detail::Snippet));
    assert_eq!(
        lines_of(&r.human)[0..2],
        [
            "error[E0425]: cannot find value `undefined_fn` in this scope",
            " --> prog.marigold (no source location: generated code) [d1]"
        ]
    );
    assert_eq!(r.json["diagnostics"][0]["location"], Value::Null);
    assert_eq!(r.json["diagnostics"][0]["unmapped"], "glue");
    assert_eq!(Report::new(&ctx, &mapped).counts().errors, 1);
}

#[test]
fn t14_hidden_diagnostics_are_counted_and_explained_in_the_footer_and_the_json() {
    let r = render_fx("remap", "f03_type_error_in_fn_body", &opts(Detail::Summary));
    assert_eq!(
        r.human,
        "error[E0277]: cannot add `&str` to `i32` --> prog.marigold:2:7 [d1]\n\n1 error shown; hidden: 3 warnings from generated code\nmore: marigold build --detail summary --show-noise   (show hidden generated-code diagnostics)\nmore: marigold build --only d1 --detail snippet   (expand one diagnostic)\n"
    );
    assert_eq!(r.json["counts"]["hidden_noise"], 3);
    assert_eq!(r.json["counts"]["warnings"], 3);
    let ids: Vec<&str> = r.json["hidden"]
        .as_array()
        .unwrap()
        .iter()
        .map(|h| h["id"].as_str().unwrap())
        .collect();
    assert_eq!(ids, ["d2", "d3"]);
    assert!(r.json["hidden"]
        .as_array()
        .unwrap()
        .iter()
        .all(|h| h["reason"] == "generated_noise"));
    assert_eq!(r.json["disclosure"]["next"][0]["why"], "show_hidden");
    assert_eq!(
        r.json["disclosure"]["next"][0]["command"],
        "marigold build --detail summary --show-noise"
    );
    let shown = render_fx(
        "remap",
        "f03_type_error_in_fn_body",
        &opts(Detail::Summary).with_show_noise(true),
    );
    assert_eq!(shown.json["diagnostics"].as_array().unwrap().len(), 3);
    assert!(!shown.human.contains("hidden:"));
}

#[test]
fn t15_a_warning_about_code_the_user_wrote_is_shown() {
    let r = render_fx("remap", "f09_unused_warning_in_fn", &opts(Detail::Snippet));
    assert_eq!(r.json["diagnostics"].as_array().unwrap().len(), 1);
    assert_eq!(r.json["diagnostics"][0]["code"], "unused_variables");
    assert_eq!(r.json["diagnostics"][0]["level"], "warning");
    assert!(
        r.human.starts_with(
            "warning[unused_variables]: unused variable: `unused`\n --> prog.marigold:2:27 [d1]\n"
        ),
        "{}",
        r.human
    );
}

#[test]
fn t16_a_program_whose_only_diagnostics_are_generated_code_warnings_shows_none() {
    let r = render_fx(
        "remap",
        "f10_returning_stream_unused_must_use",
        &opts(Detail::Snippet),
    );
    assert_eq!(
        r.human,
        "no diagnostics shown; hidden: 3 warnings from generated code\nmore: marigold build --show-noise   (show hidden generated-code diagnostics)\n"
    );
    assert_eq!(r.json["diagnostics"], json!([]));
}

#[test]
fn t17_limit_expands_the_first_n_and_lists_the_rest_with_the_way_to_expand_more() {
    let fx = load("remap", "f19_assert_macro_in_library_file");
    let mapped = remap_all(&fx);
    for limit in 0..4usize {
        let o = opts(Detail::Snippet).with_limit(limit);
        let r = render_with(&fx, &mapped, &o);
        let blocks = lines_of(&r.human)
            .iter()
            .filter(|l| l.starts_with(" --> "))
            .count();
        assert_eq!(blocks, limit.min(2), "limit {limit}\n{}", r.human);
        let expanded = r.json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|d| d["disclosure"]["level"] == 1)
            .count();
        assert_eq!(expanded, limit.min(2));
        if limit < 2 {
            assert_eq!(
                r.json["disclosure"]["next"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .filter(|h| h["why"] == "expand_more")
                    .count(),
                1
            );
            assert!(
                r.human.contains(&format!(
                    "more: marigold build --limit {}   (expand more diagnostics)",
                    limit + 3
                )),
                "{}",
                r.human
            );
        }
    }
}

#[test]
fn t18_a_long_list_is_capped_with_an_explicit_count_and_the_command_to_see_more() {
    let fx = load("remap", "f01_undefined_fn");
    let mapped_one = remap_all(&fx);
    let many: Vec<MappedDiagnostic> = (0..60)
        .map(|i| {
            let mut d = mapped_one[0].clone();
            d.message = format!("cannot find value `undefined_fn` in this scope (variant {i:02})");
            d
        })
        .collect();
    let o = opts(Detail::Snippet).with_limit(2);
    let r = render_with(&fx, &many, &o);
    let arrows = lines_of(&r.human)
        .iter()
        .filter(|l| l.contains("--> prog.marigold:1:18"))
        .count();
    assert_eq!(arrows, 2 + MAX_COLLAPSED);
    assert_eq!(r.json["counts"]["omitted"], 60 - 2 - MAX_COLLAPSED);
    assert_eq!(
        r.json["diagnostics"].as_array().unwrap().len(),
        2 + MAX_COLLAPSED
    );
    let want = format!(
        "... and {} more diagnostics: marigold build --detail summary --limit 60",
        60 - 2 - MAX_COLLAPSED
    );
    assert!(r.human.contains(&want), "{}", r.human);
}

#[test]
fn t19_only_selects_ids_expands_them_and_reports_unknown_ids() {
    let fx = load("remap", "f06_mismatched_variable_types");
    let mapped = remap_all(&fx);
    let r = render_with(
        &fx,
        &mapped,
        &opts(Detail::Context).with_only(["d2", "d9", "d2"]),
    );
    assert_eq!(r.json["diagnostics"].as_array().unwrap().len(), 1);
    assert_eq!(r.json["diagnostics"][0]["id"], "d2");
    assert_eq!(r.json["diagnostics"][0]["disclosure"]["level"], 2);
    assert_eq!(r.json["unknown_ids"], json!(["d9"]));
    assert_eq!(r.json["counts"]["filtered"], 2);
    assert!(
        r.human
            .contains("error: no diagnostic with id `d9` (ids run from d1 to d3)"),
        "{}",
        r.human
    );
    assert!(
        !r.human.contains("[d1]") && !r.human.contains("[d3]"),
        "{}",
        r.human
    );
    let hidden = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d1"]));
    assert_eq!(hidden.json["diagnostics"][0]["id"], "d1");
    let f3 = load("remap", "f03_type_error_in_fn_body");
    let m3 = remap_all(&f3);
    let noise = render_with(&f3, &m3, &opts(Detail::Snippet).with_only(["d3"]));
    assert_eq!(
        noise.json["diagnostics"][0]["id"], "d3",
        "an explicitly requested hidden diagnostic is shown"
    );
    assert_eq!(noise.json["diagnostics"][0]["code"], "unused_mut");
}

#[test]
fn t20_the_same_cause_is_linked_so_the_user_fixes_one_thing() {
    let r = render_fx(
        "remap",
        "f06_mismatched_variable_types",
        &opts(Detail::Context).with_limit(3),
    );
    let d = &r.json["diagnostics"];
    assert_eq!(d[0]["same_cause_as"], Value::Null);
    assert_eq!(d[1]["same_cause_as"], "d1");
    assert_eq!(d[2]["same_cause_as"], "d1");
    assert_eq!(d[0]["explanation"]["rule"], "stream-variable-item-not-copy");
    assert!(
        r.human
            .contains("= note: same cause as d1 (fix that one first)"),
        "{}",
        r.human
    );
}

#[test]
fn t21_explanations_apply_only_when_the_evidence_matches() {
    let r = render_fx(
        "report",
        "n01_undefined_stream_variable",
        &opts(Detail::Snippet),
    );
    let d = &r.json["diagnostics"][0];
    assert_eq!(d["title"], "stream variable `xs` is not defined");
    assert_eq!(d["explanation"]["rule"], "undefined-stream-variable");
    assert_eq!(d["rustc_message"], "cannot find value `xs` in this scope");

    let f14 = render_fx("remap", "f14_std_macros_in_fn", &opts(Detail::Snippet));
    let e425 = f14.json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .find(|d| d["code"] == "E0425")
        .unwrap();
    assert_eq!(
        e425["title"], "cannot find value `undefined_thing` in this scope",
        "an undefined name inside a function body is Rust, left as rustc says it"
    );
    assert_eq!(e425["explanation"], Value::Null);

    let f02 = render_fx(
        "remap",
        "f02_second_stage_undefined",
        &opts(Detail::Snippet),
    );
    assert_eq!(
        f02.json["diagnostics"][0]["title"],
        "function `also_missing` is not defined"
    );
    assert!(f02.human.contains("`.filter(...)`"), "{}", f02.human);

    let n03 = render_fx(
        "report",
        "n03_filter_returns_non_bool",
        &opts(Detail::Snippet),
    );
    assert_eq!(
        n03.json["diagnostics"][0]["title"],
        "the function given to `.filter(...)` must return `bool`, it returns `i32`"
    );
    let n02 = render_fx("report", "n02_map_wrong_param_type", &opts(Detail::Snippet));
    assert_eq!(
        n02.json["diagnostics"][0]["title"],
        "type mismatch in function arguments"
    );
    assert_eq!(
        n02.json["diagnostics"][0]["explanation"]["rule"],
        "stage-function-argument-type"
    );
    let n04 = render_fx("report", "n04_map_two_params", &opts(Detail::Snippet));
    assert_eq!(
        n04.json["diagnostics"][0]["title"],
        "function is expected to take 1 argument, but it takes 2 arguments"
    );
    assert_eq!(
        n04.json["diagnostics"][0]["explanation"]["rule"],
        "stage-function-argument-count"
    );
}

#[test]
fn t22_a_rewritten_title_keeps_what_rustc_said_at_context_level_and_in_the_json() {
    let r = render_fx("remap", "f01_undefined_fn", &opts(Detail::Context));
    assert!(
        r.human
            .contains("  = rustc: cannot find value `undefined_fn` in this scope\n"),
        "{}",
        r.human
    );
    assert_eq!(
        r.json["diagnostics"][0]["rustc_message"],
        "cannot find value `undefined_fn` in this scope"
    );
    let plain = render_fx("remap", "f03_type_error_in_fn_body", &opts(Detail::Context));
    assert!(
        !plain.human.contains("  = rustc:"),
        "an unchanged title is not repeated\n{}",
        plain.human
    );
}

#[test]
fn t23_construct_paths_name_the_enclosing_constructs_from_the_segment_tree() {
    let cases: [(&str, &str, &str, &str); 8] = [
        (
            "remap",
            "f01_undefined_fn",
            "in `.map(undefined_fn)` of the output stream at 1:1",
            "stream_map",
        ),
        (
            "remap",
            "f02_second_stage_undefined",
            "in `.filter(also_missing)` of the output stream at 2:1",
            "stream_filter",
        ),
        (
            "remap",
            "f07_undefined_after_var",
            "in `.map(not_defined)` of the output stream at 3:1",
            "stream_map",
        ),
        (
            "report",
            "n01_undefined_stream_variable",
            "in the use of stream variable `xs` of the returned stream at 2:1",
            "input_variable",
        ),
        (
            "remap",
            "f03_type_error_in_fn_body",
            "in the body of fn `is_big`",
            "function_body",
        ),
        (
            "remap",
            "f13_into_suggestion",
            "in the body of fn `widen`",
            "function_body",
        ),
        (
            "remap",
            "f06_mismatched_variable_types",
            "in stream variable `ys`",
            "stream_variable",
        ),
        (
            "remap",
            "i01_undefined_fn_inline",
            "in `.map(undefined_fn)` of the output stream at 1:1",
            "stream_map",
        ),
    ];
    for (dir, name, sentence, innermost) in cases {
        let r = render_fx(dir, name, &opts(Detail::Snippet));
        let c = &r.json["diagnostics"][0]["construct"];
        assert_eq!(c["sentence"], sentence, "{name}");
        assert!(
            r.human.contains(&format!("  = {sentence}\n")),
            "{name}\n{}",
            r.human
        );
        let path = c["path"].as_array().unwrap();
        assert_eq!(
            path.last().unwrap()["kind"],
            innermost,
            "{name}: the innermost step is last"
        );
        for pair in path.windows(2) {
            let (o, i) = (&pair[0]["range"], &pair[1]["range"]);
            assert!(
                o["start"].as_u64() <= i["start"].as_u64()
                    && i["end"].as_u64() <= o["end"].as_u64(),
                "{name}: steps nest from the outermost to the innermost"
            );
        }
    }
}

#[test]
fn t24_the_construct_path_of_a_signature_part_does_not_repeat_the_function() {
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let seg = mapped[0].secondary[0].segment.as_ref().unwrap();
    let c = report.construct(seg);
    assert_eq!(c.sentence, "in fn `shout`");
    assert_eq!(c.steps.len(), 1);
    let sig = marigold_grammar::remap::SegmentRef::clone(seg);
    assert_eq!(sig.name.as_deref(), Some("shout"));
}

#[test]
fn t25_precision_is_visible_and_never_overstated() {
    let seg = render_fx(
        "remap",
        "f06_mismatched_variable_types",
        &opts(Detail::Snippet),
    );
    assert!(seg.human.contains("(whole construct)"));
    assert!(
        seg.human.contains("~~~~"),
        "an approximate span is underlined with ~, not ^:\n{}",
        seg.human
    );
    assert!(!seg.human.contains("^"), "{}", seg.human);
    let exact = render_fx("remap", "f01_undefined_fn", &opts(Detail::Snippet));
    assert!(
        exact.human.contains("^^^^^^^^^^^^")
            && !exact.human.contains('~')
            && !exact.human.contains("approx")
    );
    let d = &seg.json["diagnostics"][0]["location"];
    assert_eq!(d["precision"], "segment");
    assert_eq!(d["approximate"], true);
}

#[test]
fn t26_a_related_location_is_labelled_as_related_not_as_the_error_position() {
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let show = render_with(&fx, &mapped, &opts(Detail::Summary).with_show_noise(true));
    let echo = &show.json["diagnostics"][1];
    assert_eq!(echo["id"], "d2");
    assert_eq!(echo["location"]["role"], "secondary");
    assert!(
        lines_of(&show.human)[1].ends_with("--> prog.marigold:1:1 (related) [d2]"),
        "{}",
        show.human
    );
    let one = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d2"]));
    assert!(
        lines_of(&one.human)[1]
            .ends_with("--> prog.marigold:1:1 (related: found signature defined here) [d2]"),
        "{}",
        one.human
    );
}

#[test]
fn t27_generated_rust_is_shown_only_at_context_with_rustcs_own_position() {
    let r = render_fx("remap", "f01_undefined_fn", &opts(Detail::Context));
    assert!(
        r.human.contains("  = generated Rust: src/gen.rs:35:72\n"),
        "{}",
        r.human
    );
    let at = r.human.find("  = generated Rust:").unwrap();
    let after: Vec<&str> = r.human[at..].lines().skip(1).take(2).collect();
    assert!(
        after[0].starts_with("35 | ") && after[0].contains("map(undefined_fn)"),
        "{after:?}"
    );
    assert!(
        after[1].trim_start().starts_with("| ") && after[1].contains("^^^^^^^^^^^^"),
        "{after:?}"
    );
    let g = &r.json["diagnostics"][0]["generated"];
    assert_eq!(
        (
            g["file"].as_str(),
            g["line"].as_u64(),
            g["column"].as_u64(),
            g["text"].as_str()
        ),
        (Some("src/gen.rs"), Some(35), Some(72), Some("undefined_fn"))
    );
    let lower = render_fx("remap", "f01_undefined_fn", &opts(Detail::Snippet));
    assert!(!lower.human.contains("generated Rust"));
}

#[test]
fn t28_the_inline_layout_numbers_the_generated_excerpt_in_file_lines() {
    let r = render_fx("remap", "i01_undefined_fn_inline", &opts(Detail::Context));
    let g = &r.json["diagnostics"][0]["generated"];
    assert_eq!(g["file"], "src/main.rs");
    let line = g["line"].as_u64().unwrap();
    assert!(r.human.contains(&format!("\n{line} | ")), "{}", r.human);
    assert_eq!(g["text"], "undefined_fn");
}

#[test]
fn t29_spans_outside_the_generated_program_are_reported_as_such_and_never_excerpted() {
    let r = render_fx(
        "remap",
        "f19_assert_macro_in_library_file",
        &opts(Detail::Context),
    );
    let flat = r.human.split_whitespace().collect::<Vec<_>>().join(" ");
    assert!(
        flat.contains("= generated: rustc pointed at rustc:library/core/src/macros/mod.rs:"),
        "{}",
        r.human
    );
    assert!(
        flat.contains(", which is not in the generated program"),
        "{}",
        r.human
    );
    assert!(!r.human.contains("/rustc/"), "{}", r.human);
    assert!(
        flat.contains("(through the call of `assert_eq!`)"),
        "{}",
        r.human
    );
}

#[test]
fn t30_volatile_and_meaningless_notes_are_dropped_and_counted() {
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let show = render_with(
        &fx,
        &mapped,
        &opts(Detail::Context).with_show_noise(true).with_limit(5),
    );
    assert!(
        !show
            .human
            .contains("the full name for the type has been written to"),
        "{}",
        show.human
    );
    assert!(!show.human.contains("--verbose"), "{}", show.human);
    assert!(show.human.contains("more notes hidden"), "{}", show.human);
    let f09 = render_fx("remap", "f09_unused_warning_in_fn", &opts(Detail::Context));
    assert!(!f09.human.contains("on by default"), "{}", f09.human);
    let raw = render_with(
        &fx,
        &mapped,
        &opts(Detail::Raw).with_show_noise(true).with_limit(5),
    );
    assert!(
        raw.human
            .contains("the full name for the type has been written to"),
        "level raw is verbatim"
    );
}

#[test]
fn t31_runs_are_deterministic_and_do_not_mention_the_machine() {
    for (dir, name) in all_fixtures() {
        let fx = load(dir, &name);
        let mapped = remap_all(&fx);
        for detail in [Detail::Snippet, Detail::Context] {
            let o = opts(detail).with_show_noise(true).with_limit(4);
            let a = render_with(&fx, &mapped, &o);
            let b = render_with(&fx, &mapped, &o);
            assert_eq!(a.human, b.human);
            assert_eq!(a.json, b.json);
            for needle in ["/tmp/claude", "/var/tmp/cf-", "long-type", "target/debug"] {
                assert!(
                    !a.human.contains(needle) && !a.json.to_string().contains(needle),
                    "{name}: {needle} leaked\n{}",
                    a.human
                );
            }
        }
    }
}

#[test]
fn t32_ids_do_not_depend_on_the_order_rustc_printed_the_diagnostics_in() {
    for (dir, name) in all_fixtures() {
        let fx = load(dir, &name);
        let mapped = remap_all(&fx);
        let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
        let a = Report::new(&ctx, &mapped);
        let mut reversed = mapped.clone();
        reversed.reverse();
        let b = Report::new(&ctx, &reversed);
        let o = opts(Detail::Summary).with_show_noise(true).with_limit(100);
        let ja = a.json_value(&o);
        let jb = b.json_value(&o);
        let strip = |d: &Value| {
            let mut d = d.clone();
            d["title"].take();
            d.clone()
        };
        let sa: Vec<Value> = ja["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .map(strip)
            .collect();
        let sb: Vec<Value> = jb["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .map(strip)
            .collect();
        assert_eq!(sa.len(), sb.len(), "{name}");
        for (x, y) in sa.iter().zip(&sb) {
            assert_eq!(x["id"], y["id"], "{name}");
            assert_eq!(x["code"], y["code"], "{name}");
            assert_eq!(x["location"], y["location"], "{name}");
        }
    }
}

#[test]
fn t33_counts_include_hidden_diagnostics_so_the_cli_can_decide_the_exit_code() {
    for (dir, name) in all_fixtures() {
        let fx = load(dir, &name);
        let mapped = remap_all(&fx);
        let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
        let report = Report::new(&ctx, &mapped);
        let e = report.counts().errors;
        let real_errors = mapped
            .iter()
            .filter(|d| {
                d.level == marigold_grammar::rustc_json::Level::Error && !(d.spans_empty_and_meta())
            })
            .count();
        assert_eq!(e, real_errors, "{name}");
    }
}

trait MetaRecord {
    fn spans_empty_and_meta(&self) -> bool;
}

impl MetaRecord for MappedDiagnostic {
    fn spans_empty_and_meta(&self) -> bool {
        self.primary.is_none()
            && self.secondary.is_empty()
            && self.children.is_empty()
            && self.code.is_none()
            && self.message.starts_with("aborting due to")
    }
}

#[test]
fn t34_summary_records_are_not_diagnostics() {
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let r = Report::new(&ctx, &mapped).json_value(&opts(Detail::Summary));
    assert_eq!(r["counts"]["meta"], 1);
    assert_eq!(r["diagnostics"].as_array().unwrap().len(), 1);
}

#[test]
fn t35_an_empty_input_renders_nothing_and_valid_json() {
    let fx = load("remap", "f01_undefined_fn");
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let none: Vec<MappedDiagnostic> = vec![];
    let r = Report::new(&ctx, &none);
    for detail in Detail::ALL.iter().copied() {
        let o = opts(detail);
        assert_eq!(r.render_human(&o), "");
        let j = r.json_value(&o);
        check_json(&j, &expect(&fx.src, &o)).unwrap();
        assert_eq!(j["diagnostics"], json!([]));
        assert_eq!(j["counts"]["errors"], 0);
    }
}

#[test]
fn t36_json_string_is_pretty_documented_order_and_ends_with_a_newline() {
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let r = Report::new(&ctx, &mapped);
    let s = r.json_string(&opts(Detail::Snippet));
    assert!(s.ends_with("}\n"));
    let first_keys: Vec<&str> = s
        .lines()
        .filter(|l| l.starts_with("  \""))
        .map(|l| l.trim().split('"').nth(1).unwrap())
        .collect();
    assert_eq!(
        first_keys,
        [
            "version",
            "file",
            "detail",
            "counts",
            "diagnostics",
            "hidden",
            "unknown_ids",
            "disclosure"
        ]
    );
    assert_eq!(
        serde_json::from_str::<Value>(&s).unwrap(),
        r.json_value(&opts(Detail::Snippet))
    );
}

#[test]
fn t37_hints_are_the_exact_command_that_expands_the_diagnostic() {
    let fx = load("remap", "f06_mismatched_variable_types");
    let mapped = remap_all(&fx);
    let o =
        opts(Detail::Summary).with_command("marigold build --message-format json prog.marigold");
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let j = Report::new(&ctx, &mapped).json_value(&o);
    let hints = j["diagnostics"][1]["disclosure"]["next"]
        .as_array()
        .unwrap();
    let cmds: Vec<&str> = hints
        .iter()
        .map(|h| h["command"].as_str().unwrap())
        .collect();
    assert_eq!(
        cmds,
        [
            "marigold build --message-format json prog.marigold --only d2 --detail snippet",
            "marigold build --message-format json prog.marigold --only d2 --detail context",
            "marigold build --message-format json prog.marigold --only d2 --detail raw",
        ]
    );
    assert_eq!(
        hints[0]["adds"],
        json!([
            "snippet",
            "construct",
            "explanation",
            "same_cause_as",
            "echoes",
            "echo_of"
        ])
    );
    assert_eq!(
        hints[1]["adds"],
        json!(["generated", "provenance", "related", "notes", "suggestions"])
    );
    assert_eq!(hints[2]["adds"], json!(["rendered"]));
    assert_eq!(flags::ONLY, "--only");
    assert_eq!(flags::DETAIL, "--detail");
    assert_eq!(flags::LIMIT, "--limit");
    assert_eq!(flags::SHOW_NOISE, "--show-noise");
}

#[test]
fn t38_detail_names_and_numbers_round_trip() {
    for d in Detail::ALL.iter().copied() {
        assert_eq!(Detail::parse(d.name()), Some(d));
        assert_eq!(Detail::parse(&d.number().to_string()), Some(d));
        assert_eq!(
            serde_json::to_string(&d).unwrap(),
            format!("\"{}\"", d.name())
        );
    }
    assert_eq!(Detail::Raw.deeper(), None);
    assert_eq!(Detail::Summary.deeper(), Some(Detail::Snippet));
    for bad in ["", "4", "-1", "Summary", "snippets", " 1", "01", "1 "] {
        assert_eq!(Detail::parse(bad), None, "{bad:?}");
    }
    assert!(
        Detail::Summary < Detail::Snippet
            && Detail::Snippet < Detail::Context
            && Detail::Context < Detail::Raw
    );
}

#[test]
fn t39_options_have_the_documented_defaults_and_width_is_clamped() {
    let d = RenderOptions::default();
    assert_eq!(
        (d.detail, d.limit, d.color, d.width, d.show_noise),
        (Detail::Snippet, DEFAULT_LIMIT, false, DEFAULT_WIDTH, false)
    );
    assert_eq!(d.command, "marigold build");
    assert!(d.only.is_empty());
    assert_eq!(
        (
            DEFAULT_LIMIT,
            DEFAULT_WIDTH,
            MIN_WIDTH,
            MAX_WIDTH,
            MAX_COLLAPSED
        ),
        (3, 80, 60, 400, 20)
    );
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    for requested in [0usize, 1, 59, 60, 61, 400, 401, 100_000] {
        let o = opts(Detail::Context).with_width(requested);
        let r = render_with(&fx, &mapped, &o);
        let max = lines_of(&r.human)
            .iter()
            .filter(|l| !l.trim_start().starts_with("= more:"))
            .map(|l| cols(l))
            .max()
            .unwrap();
        assert!(
            max <= requested.clamp(MIN_WIDTH, MAX_WIDTH),
            "{requested}: {max}"
        );
    }
}

#[test]
fn t40_user_functions_are_emitted_as_plain_fn_so_no_const_fn_explanations_are_needed() {
    let corpus = marigold_grammar_corpus();
    assert!(
        corpus.len() >= 10,
        "the corpus under tests/programs ships with the crate: {} files",
        corpus.len()
    );
    for path in corpus {
        let text = std::fs::read_to_string(&path).unwrap();
        if let Ok(p) = marigold_generate(&text) {
            assert!(!p.rust.contains("const fn"), "{}", path.display());
        }
    }
    let p = marigold_generate("fn f(x: i32) -> i32 { x + 1 }\nrange(0, 2).map(f).return").unwrap();
    assert!(p.rust.contains("fn f(x: i32) -> i32 { x + 1 }") && !p.rust.contains("const fn f"));
}

fn marigold_grammar_corpus() -> Vec<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    for dir in [
        root.join("tests/programs"),
        root.join("../examples"),
        root.join(".."),
    ] {
        let Ok(entries) = std::fs::read_dir(&dir) else {
            continue;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_file()
                && matches!(
                    path.extension().and_then(|e| e.to_str()),
                    Some("marigold") | Some("mg")
                )
            {
                files.push(path);
            }
        }
    }
    files.sort();
    files
}

fn source_of_module() -> &'static str {
    include_str!("../src/report.rs")
}

#[test]
fn t41_the_module_is_pure_no_io_no_clock_no_environment_no_printing() {
    let src = source_of_module();
    let production = src.split("#[cfg(test)]\nmod tests").next().unwrap();
    for banned in [
        "std::fs",
        "std::process",
        "std::env",
        "std::time",
        "Instant",
        "SystemTime",
        "println!",
        "eprintln!",
        "std::net",
        "thread::spawn",
        "std::io",
    ] {
        assert!(!production.contains(banned), "report.rs uses {banned}");
    }
    for (n, line) in production.lines().enumerate() {
        let t = line.trim_start();
        assert!(
            !t.starts_with("//") || t.starts_with("///") || t.starts_with("//!"),
            "plain comment at line {}: {line}",
            n + 1
        );
        assert!(!t.starts_with("/*"), "block comment at line {}", n + 1);
    }
}

#[test]
fn t42_reasons_a_span_has_no_location_are_stable_words_in_the_json() {
    use marigold_grammar::remap::{Precision, UnmappedReason as U};
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    for (reason, json_word, human_words) in [
        (U::Glue, "glue", "generated code"),
        (U::ForeignFile, "foreign_file", "library or macro code"),
        (
            U::MultipleExpressions,
            "multiple_expressions",
            "several expressions",
        ),
        (
            U::OutsideGeneratedRegion,
            "outside_generated_region",
            "outside the generated program",
        ),
        (
            U::StaleGeneratedFile,
            "stale_generated_file",
            "stale generated file",
        ),
        (U::InvalidSpan, "invalid_span", "invalid span"),
        (U::StaleSourceMap, "stale_source_map", "stale source map"),
    ] {
        let mut m = mapped.clone();
        let p = m[0].primary.as_mut().unwrap();
        p.marigold = None;
        p.segment = None;
        p.precision = Precision::Unmapped { reason };
        let r = render_with(&fx, &m, &opts(Detail::Snippet));
        assert_eq!(r.json["diagnostics"][0]["unmapped"], json_word);
        assert!(
            r.human
                .contains(&format!("(no source location: {human_words})")),
            "{}",
            r.human
        );
    }
    let mut m = mapped.clone();
    m[0].primary = None;
    let r = render_with(&fx, &m, &opts(Detail::Snippet));
    assert_eq!(r.json["diagnostics"][0]["unmapped"], "no_span");
    assert!(r.human.contains("(no source location: rustc gave no span)"));
}

fn gen_diag(
    program_rust: &str,
    a: usize,
    b: usize,
    label: Option<&str>,
    level: &str,
    code: Option<&str>,
    message: &str,
) -> RustcDiagnostic {
    let _ = program_rust;
    serde_json::from_value(json!({
        "message": message, "code": code.map(|c| json!({"code": c})), "level": level,
        "spans": [{"file_name": "gen.rs", "byte_start": a, "byte_end": b, "is_primary": true, "label": label}],
        "children": [], "rendered": null
    }))
    .unwrap()
}

struct Synth {
    src: String,
    program: marigold_grammar::source_map::GeneratedProgram,
    body_at: usize,
}

fn synth(body: &str, crlf: bool) -> Synth {
    let mut src = format!("fn f(x: i32) -> i32 {{ {body} }}\nrange(0, 2).map(f).return");
    if crlf {
        src = src.replace('\n', "\r\n");
    }
    let program = marigold_generate(&src).unwrap_or_else(|e| panic!("{src:?}: {e:?}"));
    let body_at = program
        .rust
        .find(&format!("{{ {body} }}"))
        .expect("function text is verbatim")
        + 2;
    Synth {
        src,
        program,
        body_at,
    }
}

impl Synth {
    fn render(&self, diags: Vec<RustcDiagnostic>, o: &RenderOptions) -> Rendered {
        let is_gen = |f: &str| f == "gen.rs";
        let remapper = Remapper::new(&self.program, &self.src, &is_gen);
        let mapped: Vec<MappedDiagnostic> = diags.iter().map(|d| remapper.remap(d)).collect();
        let fx = Fx {
            name: "synthetic".into(),
            src: self.src.clone(),
            program: self.program.clone(),
            generated_file: "gen.rs".into(),
            prefix: String::new(),
            diags: vec![],
        };
        render_with(&fx, &mapped, o)
    }

    fn at(&self, from: &str, to: &str, label: Option<&str>) -> RustcDiagnostic {
        let body_start = self.body_at;
        let a = body_start
            + self.src[self.src.find('{').unwrap() + 2..]
                .find(from)
                .unwrap_or(0);
        let b = a + from.len() + to.len();
        gen_diag(
            &self.program.rust,
            a,
            b,
            label,
            "error",
            Some("E0308"),
            "mismatched types",
        )
    }
}

#[test]
fn t43_cjk_and_emoji_take_two_columns_and_combining_marks_none() {
    let s = synth("let a = \"日本語\"; let b: u8 = \"héllo\"; a", false);
    let hello = s.at("\"héllo\"", "", Some("expected `u8`"));
    let r = s.render(vec![hello], &opts(Detail::Snippet));
    let want = "error[E0308]: mismatched types\n --> prog.marigold:1:50 [d1]\n  |\n1 | fn f(x: i32) -> i32 { let a = \"日本語\"; let b: u8 = \"héllo\"; a }\n  |                                                     ^^^^^^^ expected `u8`\n";
    assert!(r.human.starts_with(want), "{}", r.human);
    let c = synth("let a = \"x\u{0301}日\"; let b: u8 = \"y\"; a", false);
    let y = c.at("\"y\"", "", None);
    let r = c.render(vec![y], &opts(Detail::Snippet));
    let marks: Vec<&str> = lines_of(&r.human)
        .into_iter()
        .filter(|l| l.trim_start().starts_with("| ") && l.contains('^'))
        .collect();
    assert_eq!(marks.len(), 1, "{}", r.human);
    let row = marks[0].trim_start().strip_prefix("| ").unwrap();
    let src_row = lines_of(&r.human)
        .into_iter()
        .find(|l| l.starts_with("1 | "))
        .unwrap()[4..]
        .to_string();
    assert_eq!(
        slice_cols(
            &src_row,
            row.find('^').unwrap(),
            row.rfind('^').unwrap() + 1
        ),
        "\"y\""
    );
}

#[test]
fn t44_tabs_are_four_columns_and_marks_line_up() {
    let s = synth("\tlet b: u8 = \"y\";\t b", false);
    let y = s.at("\"y\"", "", Some("here"));
    let r = s.render(vec![y], &opts(Detail::Snippet));
    let row = lines_of(&r.human)
        .into_iter()
        .find(|l| l.starts_with("1 | "))
        .unwrap()
        .to_string();
    assert!(!row.contains('\t'));
    assert!(row.contains("{     let b: u8 = \"y\";"), "{row:?}");
    let marks = lines_of(&r.human)
        .into_iter()
        .find(|l| l.contains("^^^"))
        .unwrap()
        .to_string();
    assert_eq!(
        slice_cols(
            &row,
            marks.find('^').unwrap(),
            marks.rfind('^').unwrap() + 1
        ),
        "\"y\""
    );
}

#[test]
fn t45_crlf_sources_show_clean_lines_and_the_marks_stop_before_the_carriage_return() {
    let s = synth("let b: u8 = \"y\"; b", true);
    let y = s.at("\"y\"", "", None);
    let r = s.render(vec![y], &opts(Detail::Snippet));
    assert!(!r.human.contains('\r'));
    assert!(
        r.human
            .contains("1 | fn f(x: i32) -> i32 { let b: u8 = \"y\"; b }\n"),
        "{}",
        r.human
    );
    assert_eq!(
        r.json["diagnostics"][0]["snippet"][0]["text"],
        "fn f(x: i32) -> i32 { let b: u8 = \"y\"; b }"
    );
}

#[test]
fn t46_control_characters_bidi_overrides_and_invisible_characters_are_made_visible() {
    let more = "\u{2028}\u{2029}\u{2066}\u{2069}\u{200e}\u{200f}\u{2060}\u{2064}\u{e0001}\u{e0041}\u{e007f}\u{61c}\u{206a}\u{206f}\u{fff9}\u{fffb}\u{ad}\u{180e}\u{2065}\u{e000}";
    let head = "\u{1b}[31m\u{202e}\u{200b}\u{7f}";
    let s = synth(&format!("let b: u8 = \"{head}{more}\"; b"), false);
    let diag = s.at(
        &format!("\"{head}{more}\""),
        "",
        Some(&format!("lbl\u{1b}[0m{more}")),
    );
    for color in [false, true] {
        let r = s.render(
            vec![diag.clone()],
            &opts(Detail::Raw).with_color(color).with_width(400),
        );
        let plain = strip_ansi(&r.human);
        assert!(
            plain.contains("\\u{1b}[31m\\u{202e}\\u{200b}\\u{7f}"),
            "{plain}"
        );
        assert!(plain.contains("lbl\\u{1b}[0m"), "{plain}");
        assert!(
            plain.contains("\\u{2028}\\u{2029}\\u{2066}\\u{2069}\\u{200e}\\u{200f}\\u{2060}\\u{2064}\\u{e0001}\\u{e0041}\\u{e007f}\\u{61c}\\u{206a}\\u{206f}\\u{fff9}\\u{fffb}\\u{ad}\\u{180e}\\u{2065}\\u{e000}"),
            "{plain}"
        );
        assert!(!plain.chars().any(hostile));
    }
}

#[test]
fn t47_long_lines_are_windowed_around_the_marks_with_ellipses_and_never_exceed_the_width() {
    let long = "let a = 1; ".repeat(60);
    let s = synth(&format!("{long}let b: u8 = \"y\"; b"), false);
    let diag = s.at("\"y\"", "", Some("expected `u8`"));
    for width in [60, 80, 200] {
        let r = s.render(vec![diag.clone()], &opts(Detail::Snippet).with_width(width));
        let row = lines_of(&r.human)
            .into_iter()
            .find(|l| l.starts_with("1 | "))
            .unwrap()
            .to_string();
        assert!(cols(&row) <= width, "{width}: {row:?}");
        assert!(
            row.contains("...") && row.contains("\"y\""),
            "{width}: {row:?}"
        );
    }
    let r = s.render(vec![diag.clone()], &opts(Detail::Snippet).with_width(80));
    let row = lines_of(&r.human)
        .into_iter()
        .find(|l| l.starts_with("1 | "))
        .unwrap()
        .to_string();
    assert!(row.starts_with("1 | ..."), "{row:?}");
}

#[test]
fn t48_overlapping_and_adjacent_spans_on_one_line_keep_every_label() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let base = s.at("\"y\"", "", Some("expected `u8`, found `&str`"));
    let a = s.body_at + s.src[s.src.find('{').unwrap() + 2..].find("let b").unwrap();
    let json_diag = json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [
            {"file_name": "gen.rs", "byte_start": a + 7, "byte_end": a + 9, "is_primary": false, "label": "expected due to this"},
            {"file_name": "gen.rs", "byte_start": a + 12, "byte_end": a + 15, "is_primary": true, "label": "found `&str`"},
            {"file_name": "gen.rs", "byte_start": a + 12, "byte_end": a + 15, "is_primary": true, "label": "found `&str`"},
            {"file_name": "gen.rs", "byte_start": a, "byte_end": a + 15, "is_primary": false, "label": "whole statement"}
        ],
        "children": [], "rendered": null
    });
    let _ = base;
    let r = s.render(
        vec![serde_json::from_value(json_diag).unwrap()],
        &opts(Detail::Snippet),
    );
    for label in ["expected due to this", "found `&str`", "whole statement"] {
        assert_eq!(r.human.matches(label).count(), 1, "{label}\n{}", r.human);
    }
    assert_eq!(
        r.json["diagnostics"][0]["snippet"][0]["annotations"]
            .as_array()
            .unwrap()
            .len(),
        3,
        "an identical annotation is shown once"
    );
}

#[test]
fn t49_zero_width_insertions_get_one_mark_even_at_the_end_of_the_line() {
    let s = synth("let a = 1; a", false);
    let at = s.body_at + "let a = 1; a".len();
    let d = gen_diag(
        &s.program.rust,
        at,
        at,
        Some("add `;` here"),
        "error",
        None,
        "expected `;`",
    );
    let r = s.render(vec![d], &opts(Detail::Snippet));
    let marks = lines_of(&r.human)
        .into_iter()
        .find(|l| l.contains('^'))
        .unwrap()
        .to_string();
    assert_eq!(marks.matches('^').count(), 1, "{marks:?}");
    assert!(marks.ends_with("add `;` here"));
}

#[test]
fn t50_a_hostile_display_name_and_a_hostile_message_are_neutralised() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let mut d = s.at("\"y\"", "", None);
    d.message = format!("bad \u{1b}[2J\u{202e} message {}", "m".repeat(5000));
    let is_gen = |f: &str| f == "gen.rs";
    let remapper = Remapper::new(&s.program, &s.src, &is_gen);
    let mapped = vec![remapper.remap(&d)];
    let name = format!("dir/\u{1b}[31m{}\u{202e}.marigold", "n".repeat(300));
    let ctx = ReportContext::new(&s.src, &name, &s.program, "");
    let report = Report::new(&ctx, &mapped);
    for detail in Detail::ALL.iter().copied() {
        let o = opts(detail);
        let human = report.render_human(&o);
        assert!(!human.chars().any(hostile), "{detail:?}");
        if detail >= Detail::Snippet {
            let header: Vec<&str> = human.lines().take_while(|l| !l.contains("--> ")).collect();
            assert!(
                header.len() <= 3,
                "{detail:?}: a header takes at most three lines: {header:?}"
            );
            assert!(
                header.last().is_some_and(|l| l.ends_with("...")),
                "{detail:?}: {header:?}"
            );
        }
        assert!(human.len() < 24 * 1024, "{detail:?}: {}", human.len());
        for line in human.lines() {
            assert!(
                cols(line) <= 80 || line.trim_start().starts_with("= more:"),
                "{line:?}"
            );
        }
        let json = report.json_string(&o);
        assert!(serde_json::from_str::<Value>(&json).is_ok());
        assert!(json.len() < 64 * 1024, "{detail:?}: {}", json.len());
    }
}

#[test]
fn t51_many_diagnostics_stay_inside_a_byte_budget_per_level() {
    let fx = load("remap", "f01_undefined_fn");
    let one = remap_all(&fx);
    let many: Vec<MappedDiagnostic> = (0..5000)
        .map(|i| {
            let mut d = one[0].clone();
            d.message = format!("cannot find value `undefined_fn` in this scope {i}");
            d
        })
        .collect();
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &many);
    let budget = [8 * 1024, 12 * 1024, 20 * 1024, 20 * 1024];
    for (detail, max) in Detail::ALL.iter().copied().zip(budget) {
        let o = opts(detail);
        let h = report.render_human(&o);
        assert!(h.len() <= max, "{detail:?}: {} bytes", h.len());
        let j = report.json_string(&o);
        assert!(j.len() <= max * 12, "{detail:?}: {} json bytes", j.len());
        assert_eq!(report.counts().errors, 5000);
    }
}

#[test]
fn t52_a_report_borrows_everything_and_can_render_twice_with_different_options() {
    let fx = load("remap", "f06_mismatched_variable_types");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let a = report.render_human(&opts(Detail::Summary));
    let b = report.render_human(&opts(Detail::Raw));
    let c = report.render_human(&opts(Detail::Summary));
    assert_eq!(a, c);
    assert_ne!(a, b);
}

#[test]
fn t53_oracle_rows_of_t4_agree_with_the_reported_primary_location() {
    let mut checked = 0;
    for name in std::fs::read_dir(tests_root().join("fixtures/remap"))
        .unwrap()
        .filter_map(|e| e.ok())
        .map(|e| e.file_name().to_str().unwrap().to_string())
        .filter(|n| n.starts_with(['f', 'i']))
    {
        let fx = load("remap", &name);
        let mapped = remap_all(&fx);
        let rows: Vec<Value> = read("remap", &name, "expected.jsonl")
            .lines()
            .map(|l| serde_json::from_str(l).unwrap())
            .collect();
        let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
        let report = Report::new(&ctx, &mapped);
        let j = report.json_value(&opts(Detail::Summary).with_show_noise(true).with_limit(100));
        for d in j["diagnostics"].as_array().unwrap() {
            let Some(loc) = d["location"].as_object() else {
                continue;
            };
            if loc["role"] != "primary" {
                continue;
            }
            let (s, e) = (
                loc["range"]["start"].as_u64().unwrap(),
                loc["range"]["end"].as_u64().unwrap(),
            );
            let found = rows.iter().any(|r| {
                r["role"] == "primary"
                    && r["range"] == json!([s, e])
                    && r["start_lc"]
                        == json!([loc["range"]["start_line"], loc["range"]["start_column"]])
                    && r["precision"] == loc["precision"]
            });
            assert!(
                found,
                "{name} {}: the oracle has no primary row {s}..{e}",
                d["id"]
            );
            checked += 1;
        }
    }
    assert!(checked >= 30, "{checked}");
}

fn synthetic_many(n: usize) -> (Synth, Vec<RustcDiagnostic>) {
    let s = synth("let a: u8 = \"x\"; let b: u8 = \"y\"; a", false);
    let one = s.at("\"x\"", "", Some("one"));
    let diags = (0..n).map(|i| {
        let mut d = one.clone();
        d.message = format!("m{i}");
        d
    });
    let diags = diags.collect();
    (s, diags)
}

#[test]
fn t54_json_for_a_garbage_input_is_still_valid() {
    let (s, mut diags) = synthetic_many(4);
    diags[0].spans[0].byte_start = 9_999_999;
    diags[0].spans[0].byte_end = 3;
    diags[1].spans.clear();
    diags[2].spans[0].file_name = "other.rs".into();
    for detail in Detail::ALL.iter().copied() {
        s.render(diags.clone(), &opts(detail).with_limit(10));
    }
}

fn arb_body() -> impl Strategy<Value = String> {
    let alphabet: Vec<char> =
        "abcxyz 0123()+-*;:,<>=!&|_\t日本語é\u{301}😀\u{1b}\u{7f}\u{202e}\u{200b}\u{feff}\u{3000}\u{2028}\u{2029}\u{2066}\u{2069}\u{200e}\u{200f}\u{2060}\u{e0001}\u{e0041}\u{e007f}\u{61c}\u{206a}\u{206f}\u{fff9}\u{fffb}\u{ad}\u{180e}\u{e000}\u{5b0}\u{64b}"
            .chars()
            .collect();
    proptest::collection::vec(proptest::sample::select(alphabet), 0..80)
        .prop_map(|c| c.into_iter().collect())
}

fn arb_options() -> impl Strategy<Value = RenderOptions> {
    (
        0usize..4,
        0usize..6,
        any::<bool>(),
        0usize..500,
        any::<bool>(),
        proptest::collection::vec(0usize..8, 0..3),
    )
        .prop_map(|(d, limit, color, width, noise, only)| {
            RenderOptions::default()
                .with_detail(Detail::ALL[d])
                .with_limit(limit)
                .with_color(color)
                .with_width(width)
                .with_show_noise(noise)
                .with_only(only.into_iter().map(|i| format!("d{i}")))
        })
}

fn proptest_cases() -> u32 {
    std::env::var("PROPTEST_CASES")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(96)
}

proptest! {
    #![proptest_config(ProptestConfig { cases: proptest_cases(), ..ProptestConfig::default() })]

    #[test]
    fn p01_any_diagnostics_over_any_function_text_render_valid_output(
        body in arb_body(),
        crlf in any::<bool>(),
        spans in proptest::collection::vec((0usize..400, 0usize..60, any::<bool>(), proptest::option::of("[ -~]{0,30}")), 0..6),
        o in arb_options(),
    ) {
        let src = format!("fn f(x: i32) -> i32 {{ {body} }}\nrange(0, 2).map(f).return");
        let src = if crlf { src.replace('\n', "\r\n") } else { src };
        let Ok(program) = marigold_generate(&src) else { return Ok(()); };
        let fn_at = program.rust.find("fn f(x: i32)").unwrap();
        let is_gen = |f: &str| f == "gen.rs";
        let remapper = Remapper::new(&program, &src, &is_gen);
        let mut diags = Vec::new();
        for group in spans.chunks(3) {
            let mut js: Vec<Value> = Vec::new();
            for (n, (at, len, primary, label)) in group.iter().enumerate() {
                let mut a = (fn_at + at).min(program.rust.len());
                while !program.rust.is_char_boundary(a) { a -= 1; }
                let mut b = (a + len).min(program.rust.len());
                while !program.rust.is_char_boundary(b) { b -= 1; }
                js.push(json!({"file_name": "gen.rs", "byte_start": a, "byte_end": b, "is_primary": n == 0 || *primary, "label": label}));
            }
            let child = json!({
                "message": "consider this\nsecond line \u{1b}[0m", "code": null, "level": "help",
                "spans": [{"file_name": "gen.rs", "byte_start": js[0]["byte_start"], "byte_end": js[0]["byte_end"], "is_primary": true,
                           "suggested_replacement": "x\ny", "suggestion_applicability": "MachineApplicable"}],
                "children": [], "rendered": null
            });
            diags.push(serde_json::from_value::<RustcDiagnostic>(json!({
                "message": "mismatched types", "code": {"code": "E0308"}, "level": if group[0].2 { "error" } else { "warning" },
                "spans": js, "children": [child, {"message": "a note", "level": "note", "spans": [], "children": []}],
                "rendered": "rendered \u{1b}[31mtext\n  --> gen.rs:1:1\n"
            })).unwrap());
        }
        let mapped: Vec<MappedDiagnostic> = diags.iter().map(|d| remapper.remap(d)).collect();
        let ctx = ReportContext::new(&src, NAME, &program, "");
        let report = Report::new(&ctx, &mapped);
        let human = report.render_human(&o);
        let json = report.json_value(&o);
        let e = expect(&src, &o);
        check_pair(&human, &json, &e).map_err(|m| TestCaseError::fail(format!("{m}\n{human}")))?;
        prop_assert_eq!(&human, &report.render_human(&o));
        prop_assert_eq!(&json, &report.json_value(&o));
        let ids: Vec<&str> = report.ids();
        let mut uniq = ids.clone();
        uniq.dedup();
        prop_assert_eq!(ids.len(), uniq.len());
        let plain = o.clone().with_color(false);
        if o.color {
            prop_assert_eq!(strip_ansi(&human), report.render_human(&plain));
        }
        let expanded = json["diagnostics"].as_array().unwrap().iter().filter(|d| d["disclosure"]["level"].as_u64() == Some(o.detail.number() as u64) && o.detail != Detail::Summary).count();
        let allowed = if o.only.is_empty() { o.limit } else { MAX_ONLY_EXPANDED };
        prop_assert!(expanded <= allowed);
    }

    #[test]
    fn p02_every_cited_position_slices_back_to_text_of_the_source(
        body in arb_body(),
        a in 0usize..60,
        len in 0usize..30,
    ) {
        let src = format!("fn f(x: i32) -> i32 {{ {body} }}\nrange(0, 2).map(f).return");
        let Ok(program) = marigold_generate(&src) else { return Ok(()); };
        let at = program.rust.find("{ ").unwrap() + 2;
        let mut s = (at + a).min(program.rust.len());
        while !program.rust.is_char_boundary(s) { s -= 1; }
        let mut e = (s + len).min(program.rust.len());
        while !program.rust.is_char_boundary(e) { e -= 1; }
        let d: RustcDiagnostic = serde_json::from_value(json!({
            "message": "m", "code": null, "level": "error",
            "spans": [{"file_name": "gen.rs", "byte_start": s, "byte_end": e, "is_primary": true}], "children": [], "rendered": null
        })).unwrap();
        let is_gen = |f: &str| f == "gen.rs";
        let mapped = vec![Remapper::new(&program, &src, &is_gen).remap(&d)];
        let ctx = ReportContext::new(&src, NAME, &program, "");
        let report = Report::new(&ctx, &mapped);
        let j = report.json_value(&opts(Detail::Snippet));
        for dg in j["diagnostics"].as_array().unwrap() {
            if let Some(loc) = dg["location"].as_object() {
                let r = &loc["range"];
                let (rs, re) = (r["start"].as_u64().unwrap() as usize, r["end"].as_u64().unwrap() as usize);
                prop_assert!(src.is_char_boundary(rs) && src.is_char_boundary(re) && rs <= re);
                let before = &src[..rs];
                prop_assert_eq!(r["start_line"].as_u64().unwrap() as usize, before.matches('\n').count() + 1);
                prop_assert_eq!(r["start_column"].as_u64().unwrap() as usize, before.rsplit('\n').next().unwrap().chars().count() + 1);
            }
        }
    }
}

#[test]
fn t55_a_second_order_input_the_ids_survive_dedup_in_any_rotation() {
    let (s, diags) = synthetic_many(6);
    let is_gen = |f: &str| f == "gen.rs";
    let remapper = Remapper::new(&s.program, &s.src, &is_gen);
    let mapped: Vec<MappedDiagnostic> = diags.iter().map(|d| remapper.remap(d)).collect();
    let ctx = ReportContext::new(&s.src, NAME, &s.program, "");
    let base = Report::new(&ctx, &mapped).ids().len();
    for k in 0..mapped.len() {
        let mut rotated = mapped.clone();
        rotated.rotate_left(k);
        let report = Report::new(&ctx, &rotated);
        assert_eq!(report.ids().len(), base);
        let titles: Vec<String> = report
            .json_value(&opts(Detail::Summary).with_limit(0).with_show_noise(true))["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .map(|d| d["rustc_message"].as_str().unwrap().to_string())
            .collect();
        let mut sorted = titles.clone();
        sorted.sort();
        assert_eq!(
            titles, sorted,
            "equal anchors are ordered by message, so rotation does not matter"
        );
    }
}

fn golden_dir() -> PathBuf {
    tests_root().join("golden_report")
}

struct Scenario {
    name: &'static str,
    dir: &'static str,
    fixture: &'static str,
    limit: usize,
    show_noise: bool,
    needs_default_features: bool,
}

const SCENARIOS: &[Scenario] = &[
    Scenario {
        name: "s01_undefined_function",
        dir: "remap",
        fixture: "f01_undefined_fn",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s02_second_stage_undefined",
        dir: "remap",
        fixture: "f02_second_stage_undefined",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s03_undefined_stream_variable",
        dir: "report",
        fixture: "n01_undefined_stream_variable",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s04_map_wrong_parameter_type",
        dir: "report",
        fixture: "n02_map_wrong_param_type",
        limit: 3,
        show_noise: false,
        needs_default_features: true,
    },
    Scenario {
        name: "s05_filter_returns_non_bool",
        dir: "report",
        fixture: "n03_filter_returns_non_bool",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s06_map_takes_two_arguments",
        dir: "report",
        fixture: "n04_map_two_params",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s07_stream_variable_items_not_copy",
        dir: "remap",
        fixture: "f06_mismatched_variable_types",
        limit: 1,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s08_type_error_with_hidden_warnings",
        dir: "remap",
        fixture: "f03_type_error_in_fn_body",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s09_moved_value_with_edit",
        dir: "remap",
        fixture: "f12_moved_value_clone_suggestion",
        limit: 3,
        show_noise: false,
        needs_default_features: true,
    },
    Scenario {
        name: "s10_into_edit",
        dir: "remap",
        fixture: "f13_into_suggestion",
        limit: 3,
        show_noise: false,
        needs_default_features: true,
    },
    Scenario {
        name: "s11_missing_semicolon_insertion",
        dir: "remap",
        fixture: "f16_missing_semicolon_zero_width",
        limit: 3,
        show_noise: false,
        needs_default_features: true,
    },
    Scenario {
        name: "s12_multi_line_span",
        dir: "remap",
        fixture: "f15_multiline_span",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s13_multibyte_function",
        dir: "remap",
        fixture: "f04_multibyte_fn",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s14_crlf_function",
        dir: "remap",
        fixture: "f05_crlf_fn",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s15_alternatives_are_choices",
        dir: "remap",
        fixture: "f17_alternative_suggestions",
        limit: 1,
        show_noise: true,
        needs_default_features: true,
    },
    Scenario {
        name: "s16_only_generated_warnings",
        dir: "remap",
        fixture: "f10_returning_stream_unused_must_use",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s17_user_warning_with_edit",
        dir: "remap",
        fixture: "f09_unused_warning_in_fn",
        limit: 3,
        show_noise: false,
        needs_default_features: true,
    },
    Scenario {
        name: "s18_inline_layout",
        dir: "remap",
        fixture: "i01_undefined_fn_inline",
        limit: 3,
        show_noise: false,
        needs_default_features: false,
    },
    Scenario {
        name: "s19_macro_call_site_and_repeats",
        dir: "remap",
        fixture: "f19_assert_macro_in_library_file",
        limit: 1,
        show_noise: false,
        needs_default_features: true,
    },
    Scenario {
        name: "s20_everything_shown",
        dir: "remap",
        fixture: "f12_moved_value_clone_suggestion",
        limit: 2,
        show_noise: true,
        needs_default_features: true,
    },
];

fn scenario_human(s: &Scenario) -> String {
    let fx = load(s.dir, s.fixture);
    let mapped = remap_all(&fx);
    let mut out = String::new();
    for detail in Detail::ALL.iter().copied() {
        let o = opts(detail)
            .with_limit(s.limit)
            .with_show_noise(s.show_noise);
        out.push_str(&format!(
            "=== detail={} limit={} show_noise={} width=80 ===\n",
            detail.name(),
            s.limit,
            s.show_noise
        ));
        out.push_str(&render_with(&fx, &mapped, &o).human);
    }
    out
}

fn scenario_json(s: &Scenario) -> String {
    let fx = load(s.dir, s.fixture);
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let mut out = String::new();
    for detail in Detail::ALL.iter().copied() {
        let o = opts(detail)
            .with_limit(s.limit)
            .with_show_noise(s.show_noise);
        out.push_str(&format!(
            "=== detail={} limit={} show_noise={} ===\n",
            detail.name(),
            s.limit,
            s.show_noise
        ));
        out.push_str(&report.json_string(&o));
    }
    out
}

#[derive(Debug, PartialEq, Eq)]
enum GoldenOutcome {
    Matched,
    Blessed(usize),
    Mismatch(Vec<String>),
}

fn check_goldens(dir: &Path, cases: &[(String, String)], bless: bool) -> GoldenOutcome {
    if bless {
        std::fs::create_dir_all(dir).unwrap();
        let mut keep = std::collections::BTreeSet::new();
        for (name, text) in cases {
            std::fs::write(dir.join(name), text).unwrap();
            keep.insert(name.clone());
        }
        for e in std::fs::read_dir(dir).unwrap().flatten() {
            let n = e.file_name().to_str().unwrap().to_string();
            if !keep.contains(&n) {
                std::fs::remove_file(e.path()).unwrap();
            }
        }
        return GoldenOutcome::Blessed(cases.len());
    }
    let mut bad = Vec::new();
    let mut expected = std::collections::BTreeSet::new();
    for (name, text) in cases {
        expected.insert(name.clone());
        match std::fs::read_to_string(dir.join(name)) {
            Ok(c) if &c == text => {}
            Ok(_) => bad.push(format!("{name}: differs")),
            Err(e) => bad.push(format!("{name}: {e}")),
        }
    }
    if let Ok(rd) = std::fs::read_dir(dir) {
        for e in rd.flatten() {
            let n = e.file_name().to_str().unwrap().to_string();
            if !expected.contains(&n) {
                bad.push(format!("{n}: stale golden"));
            }
        }
    }
    if bad.is_empty() {
        GoldenOutcome::Matched
    } else {
        GoldenOutcome::Mismatch(bad)
    }
}

fn golden_cases() -> Vec<(String, String)> {
    let mut v = Vec::new();
    for s in SCENARIOS {
        if s.needs_default_features && !DEFAULT_FEATURES {
            continue;
        }
        v.push((format!("{}.human.txt", s.name), scenario_human(s)));
        v.push((format!("{}.json.txt", s.name), scenario_json(s)));
    }
    v
}

#[test]
fn g01_goldens_match_byte_for_byte_and_bless_mode_fails_the_run() {
    let bless = std::env::var_os("MARIGOLD_BLESS_REPORT").is_some();
    let cases = golden_cases();
    let outcome = check_goldens(&golden_dir(), &cases, bless && DEFAULT_FEATURES);
    match outcome {
        GoldenOutcome::Matched => {}
        GoldenOutcome::Blessed(n) => panic!("blessed {n} goldens: review `git diff tests/golden_report` line by line against the oracle rows, then rerun WITHOUT MARIGOLD_BLESS_REPORT (blessing never passes)"),
        GoldenOutcome::Mismatch(bad) => {
            if DEFAULT_FEATURES {
                panic!("goldens differ: {bad:?}; do not bless to make this pass, read the diff");
            }
            let missing: Vec<&String> = bad.iter().filter(|b| !b.contains("stale golden")).collect();
            assert!(missing.is_empty(), "{missing:?}");
        }
    }
}

#[cfg(not(target_family = "wasm"))]
#[test]
fn g02_the_golden_checker_detects_a_changed_a_missing_and_a_stale_file_and_blessing_fails() {
    let dir = std::env::temp_dir().join(format!("marigold-report-golden-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    let cases = vec![
        ("a.txt".to_string(), "one\n".to_string()),
        ("b.txt".to_string(), "two\n".to_string()),
    ];
    assert!(
        matches!(check_goldens(&dir, &cases, false), GoldenOutcome::Mismatch(m) if m.len() == 2)
    );
    assert_eq!(check_goldens(&dir, &cases, true), GoldenOutcome::Blessed(2));
    assert_eq!(check_goldens(&dir, &cases, false), GoldenOutcome::Matched);
    std::fs::write(dir.join("a.txt"), "ONE\n").unwrap();
    std::fs::write(dir.join("stale.txt"), "x").unwrap();
    assert_eq!(
        check_goldens(&dir, &cases, false),
        GoldenOutcome::Mismatch(vec![
            "a.txt: differs".into(),
            "stale.txt: stale golden".into()
        ])
    );
    assert_eq!(check_goldens(&dir, &cases, true), GoldenOutcome::Blessed(2));
    assert!(!dir.join("stale.txt").exists());
    let _ = std::fs::remove_dir_all(&dir);
}

#[test]
fn g03_every_scenario_is_a_real_rustc_capture_and_the_set_covers_what_the_issue_asks_for() {
    assert!(SCENARIOS.len() >= 18);
    let mut names: Vec<&str> = SCENARIOS.iter().map(|s| s.name).collect();
    names.sort();
    names.dedup();
    assert_eq!(names.len(), SCENARIOS.len());
    for s in SCENARIOS {
        let layout: Value = serde_json::from_str(&read(s.dir, s.fixture, "layout.json")).unwrap();
        assert!(layout["generated_file"].as_str().is_some());
        let raw = read(s.dir, s.fixture, "bare.jsonl");
        assert!(
            raw.contains("\"$message_type\":\"diagnostic\"") || raw.contains("\"message\""),
            "{}",
            s.fixture
        );
    }
    let _ = &DEFAULT_FEATURES;
}

#[test]
fn g04_the_report_fixtures_were_generated_by_this_generator() {
    if !DEFAULT_FEATURES {
        return;
    }
    for (dir, name) in all_fixtures().into_iter().filter(|(d, _)| *d == "report") {
        let program = marigold_generate(&read(dir, &name, "program.marigold")).unwrap();
        assert_eq!(
            program.rust,
            read(dir, &name, "generated.rs.txt"),
            "{name}: fixture drifted from the generator; re-capture it with cargo"
        );
        let map: Value = serde_json::from_str(&read(dir, &name, "map.json")).unwrap();
        let want = map["segments"].as_array().unwrap();
        assert_eq!(program.map.segments().len(), want.len(), "{name}");
        for (s, w) in program.map.segments().iter().zip(want) {
            assert_eq!(
                (s.generated.start as u64, s.generated.end as u64),
                (
                    w["generated"]["start"].as_u64().unwrap(),
                    w["generated"]["end"].as_u64().unwrap()
                ),
                "{name}"
            );
            assert_eq!(
                (s.source.start as u64, s.source.end as u64),
                (
                    w["source"]["start"].as_u64().unwrap(),
                    w["source"]["end"].as_u64().unwrap()
                ),
                "{name}"
            );
        }
    }
}

#[test]
fn m01_the_human_validator_fails_when_a_mark_moves_a_number_changes_or_text_is_dropped() {
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    let o = opts(Detail::Snippet);
    let good = render_with(&fx, &mapped, &o);
    let e = expect(&fx.src, &o);
    assert!(check_pair(&good.human, &good.json, &e).is_ok());
    let corruptions: Vec<(&str, String)> = vec![
        (
            "mark moved right",
            good.human
                .replace("  |                  ^^^", "  |                   ^^^"),
        ),
        (
            "mark moved left",
            good.human
                .replace("  |                  ^^^", "  |                 ^^^"),
        ),
        (
            "mark shortened",
            good.human.replace("^^^^^^^^^^^^", "^^^^^^^^^^^"),
        ),
        (
            "cited column changed",
            good.human
                .replace("prog.marigold:1:18", "prog.marigold:1:19"),
        ),
        (
            "cited line changed",
            good.human
                .replace("prog.marigold:1:18", "prog.marigold:2:18"),
        ),
        (
            "source row altered",
            good.human.replace("range(0, 10)", "range(0, 11)"),
        ),
        (
            "source row renumbered",
            good.human.replace("\n1 | range", "\n2 | range"),
        ),
        (
            "an escape sequence",
            good.human.replace("1 error shown", "1 error \x1b[31mshown"),
        ),
        (
            "a carriage return",
            good.human.replace("1 error shown", "1 error shown\r"),
        ),
        ("id changed", good.human.replace("[d1]", "[d7]")),
        (
            "overlong line",
            good.human.replace("1 error shown", &"x".repeat(200)),
        ),
        ("no trailing newline", good.human.trim_end().to_string()),
        (
            "precision tag added",
            good.human.replace(
                "prog.marigold:1:18 [d1]",
                "prog.marigold:1:18 (whole construct) [d1]",
            ),
        ),
    ];
    for (what, bad) in corruptions {
        assert_ne!(
            bad, good.human,
            "{what}: the corruption did not change anything"
        );
        assert!(
            check_pair(&bad, &good.json, &e).is_err(),
            "validator accepted: {what}\n{bad}"
        );
    }
}

#[test]
fn m02_the_json_validator_fails_on_a_wrong_key_range_hint_or_order() {
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    let o = opts(Detail::Context);
    let good = render_with(&fx, &mapped, &o);
    let e = expect(&fx.src, &o);
    let edits: Vec<(&str, JsonEdit)> = vec![
        (
            "extra top key",
            Box::new(|v| {
                v["extra"] = json!(1);
            }),
        ),
        (
            "missing diag key",
            Box::new(|v| {
                v["diagnostics"][0]
                    .as_object_mut()
                    .unwrap()
                    .remove("snippet");
            }),
        ),
        (
            "range shifted",
            Box::new(|v| {
                v["diagnostics"][0]["location"]["range"]["start"] = json!(3);
            }),
        ),
        (
            "column wrong",
            Box::new(|v| {
                v["diagnostics"][0]["location"]["range"]["start_column"] = json!(19);
            }),
        ),
        (
            "hint command",
            Box::new(|v| {
                v["diagnostics"][0]["disclosure"]["next"][0]["command"] =
                    json!("marigold build --detail raw");
            }),
        ),
        (
            "hint level",
            Box::new(|v| {
                v["diagnostics"][0]["disclosure"]["next"][0]["detail"] = json!(1);
            }),
        ),
        (
            "version",
            Box::new(|v| {
                v["version"] = json!(2);
            }),
        ),
        (
            "duplicate id",
            Box::new(|v| {
                let d = v["diagnostics"][0].clone();
                v["diagnostics"].as_array_mut().unwrap().push(d);
            }),
        ),
        (
            "snippet text",
            Box::new(|v| {
                v["diagnostics"][0]["snippet"][0]["text"] = json!("range(0, 10)");
            }),
        ),
    ];
    for (what, edit) in edits {
        let mut bad = good.json.clone();
        edit(&mut bad);
        assert!(
            check_pair(&good.human, &bad, &e).is_err(),
            "validator accepted: {what}"
        );
    }
}

#[test]
fn m03_the_ansi_validator_fails_on_unbalanced_nested_and_unknown_sequences() {
    assert!(check_ansi("\x1b[1;31merror\x1b[0m: x\n").is_ok());
    assert!(check_ansi("\x1b[1;31merror: x\n").is_err());
    assert!(check_ansi("\x1b[1;31m\x1b[1;33mx\x1b[0m\n").is_err());
    assert!(check_ansi("\x1b[38;5;1mx\x1b[0m\n").is_err());
    assert!(check_ansi("x\x1b[0m\n").is_err());
    assert!(check_ansi("\x1bx\n").is_err());
}

#[test]
fn m04_the_width_table_of_the_validator_is_independent_and_the_documented_one() {
    assert_eq!(
        (
            width_of('a'),
            width_of('é'),
            width_of('日'),
            width_of('語'),
            width_of('\u{301}'),
            width_of('😀'),
            width_of('\u{3000}'),
            width_of('한')
        ),
        (1, 1, 2, 2, 0, 2, 2, 2)
    );
    assert_eq!(cols("日本語x\u{301}"), 7);
}

#[test]
fn t56_colour_pins_the_documented_sgr_codes_and_merges_neighbouring_runs() {
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    let o = opts(Detail::Snippet).with_color(true);
    let r = render_with(&fx, &mapped, &o);
    let want = "\x1b[1;31merror[E0425]\x1b[0m: function `undefined_fn` is not defined\n \x1b[1;34m-->\x1b[0m prog.marigold:1:18 [d1]\n  \x1b[1;34m|\x1b[0m\n1 \x1b[1;34m|\x1b[0m range(0, 10).map(undefined_fn).write_file(\"out.csv\", csv)\n  \x1b[1;34m|\x1b[0m                  \x1b[1;31m^^^^^^^^^^^^\x1b[0m not found in this scope\n  \x1b[1;34m=\x1b[0m in `.map(undefined_fn)` of the output stream at 1:1\n  \x1b[1;34m=\x1b[0m \x1b[1;32mhelp:\x1b[0m define `fn undefined_fn(...)` in this program, or fix the name used in\n          `.map(...)`\n  \x1b[1;34m=\x1b[0m \x1b[2mmore:\x1b[0m marigold build --only d1 --detail context\n\n1 error shown\n";
    assert_eq!(r.human, want);
    let w = render_fx(
        "remap",
        "f09_unused_warning_in_fn",
        &opts(Detail::Snippet).with_color(true),
    );
    assert!(
        w.human
            .starts_with("\x1b[1;33mwarning[unused_variables]\x1b[0m: unused variable: `unused`\n"),
        "{:?}",
        w.human
    );
    let seg = render_fx(
        "remap",
        "f06_mismatched_variable_types",
        &opts(Detail::Snippet).with_color(true),
    );
    assert!(
        seg.human.contains("\x1b[1;31m~~~~~~~~~~~~~~~~~\x1b[0m"),
        "{:?}",
        seg.human
    );
    let rel = render_fx(
        "report",
        "n02_map_wrong_param_type",
        &opts(Detail::Snippet).with_color(true),
    );
    assert!(
        rel.human
            .contains("\x1b[1;34m--------------------------\x1b[0m found signature defined here"),
        "{:?}",
        rel.human
    );
}

#[cfg(not(any(feature = "io", feature = "tokio", feature = "async-std")))]
mod edits {
    use super::*;

    type Case = (
        &'static str,
        &'static str,
        &'static str,
        (usize, usize, usize, usize),
        &'static str,
        &'static str,
    );

    fn edit_lines(h: &str) -> Vec<String> {
        h.lines()
            .filter(|l| l.trim_start().starts_with("= edit:"))
            .map(|l| l.trim().to_string())
            .collect()
    }

    #[test]
    fn t57_an_edit_is_offered_exactly_when_the_remapper_proved_it_and_names_the_exact_change() {
        let cases: [Case; 4] = [
            (
                "remap",
                "f13_into_suggestion",
                "= edit: one edit: insert `.into()` at 2:6",
                (2, 6, 2, 6),
                "",
                ".into()",
            ),
            (
                "remap",
                "f16_missing_semicolon_zero_width",
                "= edit: one edit: insert `;` at 2:18",
                (2, 18, 2, 18),
                "",
                ";",
            ),
            (
                "remap",
                "f12_moved_value_clone_suggestion",
                "= edit: one edit: insert `.clone()` at 3:14",
                (3, 14, 3, 14),
                "",
                ".clone()",
            ),
            (
                "remap",
                "f09_unused_warning_in_fn",
                "= edit: one edit: replace `unused` at 2:27 with `_unused`",
                (2, 27, 2, 33),
                "unused",
                "_unused",
            ),
        ];
        for (dir, name, line, (sl, sc, el, ec), old, replacement) in cases {
            let r = render_fx(dir, name, &opts(Detail::Context));
            assert_eq!(edit_lines(&r.human), [line], "{name}\n{}", r.human);
            let sug = &r.json["diagnostics"][0]["suggestions"];
            assert_eq!(sug.as_array().unwrap().len(), 1, "{name}");
            assert_eq!(sug[0]["applicable"], true);
            assert_eq!(sug[0]["applicability"], "MachineApplicable");
            let part = &sug[0]["parts"][0];
            assert_eq!(part["old"], old);
            assert_eq!(part["replacement"], replacement);
            let r = &part["range"];
            assert_eq!(
                (
                    r["start_line"].as_u64(),
                    r["start_column"].as_u64(),
                    r["end_line"].as_u64(),
                    r["end_column"].as_u64()
                ),
                (
                    Some(sl as u64),
                    Some(sc as u64),
                    Some(el as u64),
                    Some(ec as u64)
                ),
                "{name}"
            );
        }
    }

    #[test]
    fn t58_a_suggestion_that_is_not_applicable_is_never_offered_as_an_edit() {
        for (dir, name) in all_fixtures() {
            let fx = load(dir, &name);
            let mapped = remap_all(&fx);
            let r = render_with(
                &fx,
                &mapped,
                &opts(Detail::Context).with_show_noise(true).with_limit(100),
            );
            for d in r.json["diagnostics"].as_array().unwrap() {
                let sugs = d["suggestions"].as_array().unwrap();
                for s in sugs {
                    for p in s["parts"].as_array().unwrap() {
                        if s["applicable"] == false {
                            assert!(
                                p["range"].is_null() && p["old"].is_null(),
                                "{name}: an inapplicable suggestion carries a Marigold range"
                            );
                        } else {
                            assert!(!p["range"].is_null(), "{name}");
                        }
                    }
                }
            }
            let applicable: usize = r.json["diagnostics"]
                .as_array()
                .unwrap()
                .iter()
                .flat_map(|d| d["suggestions"].as_array().unwrap().iter())
                .filter(|s| s["applicable"] == true)
                .count();
            let shown = edit_lines(&r.human)
                .iter()
                .filter(|l| l.contains("one edit"))
                .count();
            let blocks = r.json["diagnostics"].as_array().unwrap().len();
            let _ = blocks;
            assert_eq!(
                shown, applicable,
                "{name}: edits shown must be exactly the applicable suggestions\n{}",
                r.human
            );
        }
    }

    #[test]
    fn t59_alternatives_are_choices_and_never_an_edit() {
        let r = render_fx(
            "remap",
            "f17_alternative_suggestions",
            &opts(Detail::Context).with_limit(2),
        );
        assert!(
            edit_lines(&r.human)
                .iter()
                .all(|l| l.contains("rustc's edit is for the generated Rust")),
            "{}",
            r.human
        );
        let sug = &r.json["diagnostics"][0]["suggestions"][0];
        assert_eq!(sug["applicable"], false);
        assert_eq!(sug["alternatives"], 2);
        assert_eq!(sug["parts"].as_array().unwrap().len(), 2);
        assert!(!r.human.contains("btree_map") && !r.human.contains("one edit"));
    }

    #[test]
    fn t60_a_multipart_edit_is_one_edit_with_all_its_parts_in_order() {
        let src = "fn f(x: i32) -> Option<i32> { x }\nrange(0, 3).map(f).return";
        let program = marigold_generate(src).unwrap();
        let x = program.rust.find("{ x }").unwrap() + 2;
        let is_gen = |f: &str| f == "gen.rs";
        let remapper = Remapper::new(&program, src, &is_gen);
        let d: RustcDiagnostic = serde_json::from_value(json!({
            "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
            "spans": [{"file_name": "gen.rs", "byte_start": x, "byte_end": x + 1, "is_primary": true, "label": "expected `Option<i32>`, found `i32`"}],
            "children": [{"message": "try wrapping the expression in `Some`", "level": "help", "children": [], "spans": [
                {"file_name": "gen.rs", "byte_start": x, "byte_end": x, "is_primary": true, "suggested_replacement": "Some(", "suggestion_applicability": "MachineApplicable"},
                {"file_name": "gen.rs", "byte_start": x + 1, "byte_end": x + 1, "is_primary": true, "suggested_replacement": ")", "suggestion_applicability": "MachineApplicable"}]}],
            "rendered": null
        })).unwrap();
        let mapped = vec![remapper.remap(&d)];
        let fx = Fx {
            name: "synthetic".into(),
            src: src.into(),
            program: program.clone(),
            generated_file: "gen.rs".into(),
            prefix: String::new(),
            diags: vec![],
        };
        let r = render_with(&fx, &mapped, &opts(Detail::Context));
        let flat = r.human.split_whitespace().collect::<Vec<_>>().join(" ");
        assert!(flat.contains("= edit: one edit with 2 parts, apply all or none: (1) insert `Some(` at 1:31; (2) insert `)` at 1:32;"), "{}", r.human);
        let parts = r.json["diagnostics"][0]["suggestions"][0]["parts"]
            .as_array()
            .unwrap();
        assert_eq!(parts.len(), 2);
        assert_eq!(
            (
                parts[0]["replacement"].as_str(),
                parts[1]["replacement"].as_str()
            ),
            (Some("Some("), Some(")"))
        );
        let mut broken = mapped.clone();
        broken[0].children[0].secondary[0]
            .suggestion
            .as_mut()
            .unwrap()
            .applicable_to_marigold = false;
        let r2 = render_with(&fx, &broken, &opts(Detail::Context));
        assert!(
            edit_lines(&r2.human)
                .iter()
                .all(|l| !l.contains("one edit")),
            "one inapplicable part makes the whole edit inapplicable\n{}",
            r2.human
        );
        assert_eq!(
            r2.json["diagnostics"][0]["suggestions"][0]["applicable"],
            false
        );
    }
}

#[test]
fn t61_a_name_that_does_not_match_the_text_keeps_rustcs_title() {
    let fx = load("remap", "f01_undefined_fn");
    let mut mapped = remap_all(&fx);
    mapped[0].message = "cannot find value `other_name` in this scope".to_string();
    let r = render_with(&fx, &mapped, &opts(Detail::Snippet));
    assert_eq!(
        r.json["diagnostics"][0]["title"],
        "cannot find value `other_name` in this scope"
    );
    assert_eq!(r.json["diagnostics"][0]["explanation"], Value::Null);
    mapped[0].message = "cannot find value `undefined_fn` in this scope".to_string();
    mapped[0].code = Some("E0599".to_string());
    let r = render_with(&fx, &mapped, &opts(Detail::Snippet));
    assert_eq!(
        r.json["diagnostics"][0]["explanation"],
        Value::Null,
        "the code is part of the evidence"
    );
    mapped[0].code = Some("E0425".to_string());
    mapped[0].level = marigold_grammar::rustc_json::Level::Warning;
    let r = render_with(&fx, &mapped, &opts(Detail::Snippet));
    assert_eq!(
        r.json["diagnostics"][0]["title"],
        "function `undefined_fn` is not defined"
    );
}

#[test]
fn t62_ids_and_order_do_not_depend_on_the_options() {
    let fx = load("remap", "f19_assert_macro_in_library_file");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let all = report.json_value(&opts(Detail::Summary).with_show_noise(true).with_limit(50));
    let base: Vec<(String, String)> = all["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| {
            (
                d["id"].as_str().unwrap().into(),
                d["rustc_message"].as_str().unwrap().into(),
            )
        })
        .collect();
    for detail in Detail::ALL.iter().copied() {
        for width in [60, 80, 200] {
            for limit in [0, 1, 5] {
                let j = report.json_value(
                    &opts(detail)
                        .with_width(width)
                        .with_limit(limit)
                        .with_show_noise(true),
                );
                let got: Vec<(String, String)> = j["diagnostics"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .map(|d| {
                        (
                            d["id"].as_str().unwrap().into(),
                            d["rustc_message"].as_str().unwrap().into(),
                        )
                    })
                    .collect();
                assert_eq!(got, base);
            }
        }
    }
    let only = report.json_value(&opts(Detail::Snippet).with_only(["d3", "d1"]));
    let got: Vec<&str> = only["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| d["id"].as_str().unwrap())
        .collect();
    assert_eq!(
        got,
        ["d1", "d3"],
        "ids are shown in canonical order whatever order they were asked in"
    );
}

#[test]
fn t63_rustcs_text_is_capped_and_says_so() {
    let fx = load("remap", "f01_undefined_fn");
    let mut mapped = remap_all(&fx);
    mapped[0].rendered = Some(format!("error[E0425]: x\n{}\n", "y".repeat(100_000)));
    let r = render_with(&fx, &mapped, &opts(Detail::Raw));
    assert!(
        r.human.contains("   | [truncated]"),
        "{}",
        &r.human[r.human.len().saturating_sub(300)..]
    );
    assert!(r.human.len() < MAX_RAW_BYTES + 4096, "{}", r.human.len());
    let shown = r.json["diagnostics"][0]["rendered"].as_str().unwrap();
    assert_eq!(shown.len(), MAX_RAW_BYTES);
}

#[test]
fn t64_counts_are_pluralised_and_ordered_errors_then_warnings_then_other() {
    let r = render_fx(
        "remap",
        "f19_assert_macro_in_library_file",
        &opts(Detail::Summary).with_show_noise(true),
    );
    assert!(
        r.human.contains("\n3 errors, 3 warnings shown\n"),
        "{}",
        r.human
    );
    let one = render_fx("remap", "f09_unused_warning_in_fn", &opts(Detail::Summary));
    assert!(
        one.human
            .contains("\n1 warning shown; hidden: 3 warnings from generated code\n"),
        "{}",
        one.human
    );
    let single = render_fx("remap", "f13_into_suggestion", &opts(Detail::Summary));
    assert!(
        single
            .human
            .contains("\n1 error shown; hidden: 3 warnings from generated code\n"),
        "{}",
        single.human
    );
}

#[test]
fn t65_a_window_never_starts_inside_a_wide_character_and_keeps_combining_marks_with_their_base() {
    let mut rendered = 0;
    for width in 60..=84usize {
        for lead in 0..4usize {
            for combining in [false, true] {
                let unit = if combining { "日\u{301}a" } else { "日a" };
                let body = format!(
                    "{}{}let b: u8 = \"y\"; b",
                    "a".repeat(lead),
                    unit.repeat(40)
                );
                let s = synth(&body, false);
                let y = s.at("\"y\"", "", Some("expected `u8`"));
                let r = s.render(vec![y], &opts(Detail::Snippet).with_width(width));
                let row = lines_of(&r.human)
                    .into_iter()
                    .find(|l| l.starts_with("1 | "))
                    .unwrap()
                    .to_string();
                assert!(row.starts_with("1 | ..."), "{width}/{lead}: {row:?}");
                assert!(
                    !row[7..].starts_with('\u{301}'),
                    "{width}/{lead}: a combining mark must not start the window: {row:?}"
                );
                rendered += 1;
            }
        }
    }
    assert_eq!(rendered, 25 * 4 * 2);
}

fn fx_with_diags(dir: &str, name: &str, edit: impl Fn(&str) -> String) -> Fx {
    let mut fx = load(dir, name);
    let text = edit(&read(dir, name, "bare.jsonl"));
    let parsed = marigold_grammar::rustc_json::parse_messages(&text);
    assert!(parsed.errors.is_empty(), "{:?}", parsed.errors);
    fx.diags = parsed.messages.into_iter().map(|m| m.diagnostic).collect();
    fx
}

fn synth_fx(s: &Synth) -> Fx {
    Fx {
        name: "synthetic".into(),
        src: s.src.clone(),
        program: s.program.clone(),
        generated_file: "gen.rs".into(),
        prefix: String::new(),
        diags: vec![],
    }
}

fn synth_map(s: &Synth, diags: &[RustcDiagnostic]) -> Vec<MappedDiagnostic> {
    let is_gen = |f: &str| f == "gen.rs";
    let remapper = Remapper::new(&s.program, &s.src, &is_gen);
    diags.iter().map(|d| remapper.remap(d)).collect()
}

fn many_errors(n: usize) -> (Fx, Vec<MappedDiagnostic>) {
    let s = synth("let b: u8 = \"y\"; b", false);
    let diags: Vec<RustcDiagnostic> = (0..n)
        .map(|i| {
            let at = s.body_at + 4;
            gen_diag(
                &s.program.rust,
                at,
                at + 1,
                Some("label"),
                "error",
                Some("E0308"),
                &format!("mismatched types {i}"),
            )
        })
        .collect();
    let mapped = synth_map(&s, &diags);
    (synth_fx(&s), mapped)
}

fn error_blocks(human: &str) -> Vec<&str> {
    human
        .split("\n\n")
        .filter(|b| b.starts_with("error"))
        .collect()
}

#[test]
fn r2_a1_each_echo_is_attributed_to_its_own_original() {
    let fx = load("report", "n05_two_stage_echoes");
    let mapped = remap_all(&fx);
    let hidden = render_with(
        &fx,
        &mapped,
        &opts(Detail::Context).with_limit(10).with_width(100),
    );
    let originals: Vec<&Value> = hidden.json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["level"] == "error")
        .collect();
    assert_eq!(originals.len(), 2, "{}", hidden.human);
    for d in &originals {
        assert_eq!(d["echoes"], 1, "{d}");
    }
    let blocks = error_blocks(&hidden.human);
    assert_eq!(blocks.len(), 2, "{}", hidden.human);
    for b in blocks {
        assert_eq!(
            b.matches("also reported 1 time inside generated code")
                .count(),
            1,
            "{b}"
        );
    }
    let shown = render_with(
        &fx,
        &mapped,
        &opts(Detail::Context)
            .with_limit(10)
            .with_show_noise(true)
            .with_width(100),
    );
    let with_loc: Vec<&Value> = shown.json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| d["level"] == "error" && d["location"]["role"] == "primary")
        .collect();
    assert_eq!(with_loc.len(), 2);
    for d in with_loc {
        assert_eq!(d["echoes"], 1, "{d}");
    }
}

#[test]
fn r2_a2_an_echo_that_cannot_be_matched_to_one_original_is_counted_but_not_claimed() {
    let fx = load("report", "n05_two_stage_echoes");
    let mut mapped = remap_all(&fx);
    for d in &mut mapped {
        if d.primary.as_ref().is_some_and(|p| p.marigold.is_none()) && d.code.is_some() {
            d.secondary.clear();
        }
    }
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    assert_eq!(report.counts().hidden_echo, 2);
    let o = opts(Detail::Context).with_limit(10);
    let human = report.render_human(&o);
    assert!(!human.contains("also reported"), "{human}");
    let json = report.json_value(&o);
    for d in json["diagnostics"].as_array().unwrap() {
        if d["level"] == "error" {
            assert_eq!(d["echoes"], 0, "{d}");
        }
    }
    assert!(
        human.contains("hidden:") && human.contains("2 errors repeated inside generated code"),
        "{human}"
    );
    let mut single = vec![mapped[0].clone(), mapped[2].clone()];
    single.retain(|d| d.code.is_some());
    let report = Report::new(&ctx, &single);
    let human = report.render_human(&o);
    assert_eq!(
        human
            .matches("also reported 1 time inside generated code")
            .count(),
        1,
        "a single candidate is unambiguous: {human}"
    );
}

#[test]
fn r2_a3_rule_help_names_the_function_of_the_stage_and_never_a_placeholder() {
    for (name, funcs) in [
        ("n02_map_wrong_param_type", vec!["shout"]),
        ("n03_filter_returns_non_bool", vec!["pick"]),
        ("n04_map_two_params", vec!["add"]),
        ("n05_two_stage_echoes", vec!["f", "g"]),
    ] {
        let fx = load("report", name);
        let mapped = remap_all(&fx);
        let r = render_with(&fx, &mapped, &opts(Detail::Context).with_limit(10));
        let mut seen = 0;
        for d in r.json["diagnostics"].as_array().unwrap() {
            let Some(e) = d["explanation"].as_object() else {
                continue;
            };
            let help = e["help"].as_str().unwrap();
            let line = d["location"]["range"]["start_line"].as_u64().unwrap() as usize;
            let stage_line = fx.src.lines().nth(line - 1).unwrap_or("").to_string();
            let named: Vec<&&str> = funcs
                .iter()
                .filter(|f| stage_line.contains(&format!("({f})")))
                .collect();
            assert_eq!(named.len(), 1, "{name}: {stage_line:?}");
            let f = named[0];
            assert!(help.contains(&format!("`{f}`")), "{name}: {help}");
            for other in funcs.iter().filter(|o| *o != f) {
                assert!(!help.contains(&format!("`{other}`")), "{name}: {help}");
            }
            if *f != "f" {
                assert!(
                    !help.contains("(f)") && !help.contains("`f`"),
                    "{name}: {help}"
                );
            }
            seen += 1;
        }
        assert!(seen >= 1, "{name}: no explanation seen\n{}", r.human);
    }
}

#[test]
fn r2_a4_the_filter_return_type_rule_needs_its_message_to_fire() {
    let fx = load("report", "n03_filter_returns_non_bool");
    let mapped = remap_all(&fx);
    let fires = render_with(&fx, &mapped, &opts(Detail::Snippet));
    assert_eq!(
        fires.json["diagnostics"][0]["explanation"]["rule"],
        "stage-function-return-type"
    );
    let mut other = mapped.clone();
    for d in &mut other {
        d.message = "the trait bound `Foo: Bar` is not satisfied".to_string();
    }
    let r = render_with(&fx, &other, &opts(Detail::Snippet));
    for d in r.json["diagnostics"].as_array().unwrap() {
        assert!(d["explanation"].is_null(), "{d}");
    }
    assert!(!r.human.contains("must return `bool`"), "{}", r.human);
}

#[test]
fn r2_b_the_hidden_echo_note_is_not_printed_when_the_echoes_are_shown() {
    let fx = load("report", "n05_two_stage_echoes");
    let mapped = remap_all(&fx);
    for detail in [Detail::Snippet, Detail::Context, Detail::Raw] {
        let o = opts(detail).with_limit(10).with_width(100);
        let hidden = render_with(&fx, &mapped, &o);
        assert_eq!(
            hidden.human.matches("also reported").count(),
            2,
            "{detail:?}"
        );
        let shown = render_with(&fx, &mapped, &o.clone().with_show_noise(true));
        assert!(
            !shown.human.contains("also reported") && !shown.human.contains("(hidden"),
            "{detail:?}\n{}",
            shown.human
        );
    }
}

fn only_and_its_echoes(human: &str, json: &Value, only: &[String], context: &str) {
    let shown = expanded_ids(human);
    assert_eq!(shown.first(), only.first(), "{context}\n{human}");
    for id in &shown[1..] {
        assert_eq!(
            json_diag(json, id)["echo_of"].as_str(),
            only.first().map(String::as_str),
            "{context}\n{human}"
        );
    }
}

fn check_hints(fx: &Fx, mapped: &[MappedDiagnostic], o: &RenderOptions) -> usize {
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, mapped);
    let human = report.render_human(o);
    let json = report.json_value(o);
    let base = o.command.clone();
    let before = expanded_ids(&human);
    let mut checked = 0;
    let apply = |p: &RenderOptions, why: &str, context: &str, from: Option<Detail>| {
        let again = report.render_human(p);
        let again_json = report.json_value(p);
        match why {
            "show hidden generated-code diagnostics" | "show_hidden" => {
                assert!(p.show_noise, "{context}");
                assert_eq!(
                    (p.detail, p.limit, &p.only),
                    (o.detail, o.limit, &o.only),
                    "{context}"
                );
                assert!(!again.contains("hidden:"), "{context}\n{again}");
                assert_eq!(again_json["counts"]["hidden_noise"], 0, "{context}");
                assert_eq!(again_json["counts"]["hidden_echo"], 0, "{context}");
            }
            "expand more diagnostics" | "expand_more" => {
                assert!(p.limit > o.limit, "{context}");
                assert_eq!(
                    (p.detail, p.show_noise, &p.only),
                    (o.detail, o.show_noise, &o.only),
                    "{context}"
                );
                assert!(
                    expanded_ids(&again).len() > before.len(),
                    "{context}\n{again}"
                );
            }
            "expand one diagnostic" => {
                assert_eq!(p.only.len(), 1, "{context}");
                assert_eq!(p.detail, Detail::Snippet, "{context}");
                assert_eq!(p.show_noise, o.show_noise, "{context}");
                only_and_its_echoes(&again, &again_json, &p.only, context);
            }
            "list them all" | "list_omitted" => {
                assert_eq!(p.detail, Detail::Summary, "{context}");
                assert_eq!(p.show_noise, o.show_noise, "{context}");
                assert!(!again.contains("... and "), "{context}\n{again}");
                assert_eq!(again_json["counts"]["omitted"], 0, "{context}");
            }
            "" | "expand" => {
                assert_eq!(p.only.len(), 1, "{context}");
                assert!(from.is_some_and(|f| p.detail > f), "{context}");
                assert_eq!(p.show_noise, o.show_noise, "{context}");
                only_and_its_echoes(&again, &again_json, &p.only, context);
                assert_eq!(
                    again_json["diagnostics"][0]["disclosure"]["level"],
                    p.detail.number(),
                    "{context}"
                );
            }
            other => panic!("{context}: hint with an unknown purpose {other:?}"),
        }
    };
    for (cmd, why) in human_hints(&human) {
        let context = format!("{} {o:?} hint {cmd:?} ({why})", fx.name);
        let p = options_from_command(&cmd, &base, o).unwrap_or_else(|e| panic!("{context}: {e}"));
        apply(&p, &why, &context, Some(o.detail));
        checked += 1;
    }
    let mut jhints: Vec<(&Value, Option<Detail>)> = json["disclosure"]["next"]
        .as_array()
        .unwrap()
        .iter()
        .map(|h| (h, None))
        .collect();
    for d in json["diagnostics"].as_array().unwrap() {
        let level = Detail::ALL[d["disclosure"]["level"].as_u64().unwrap() as usize];
        jhints.extend(
            d["disclosure"]["next"]
                .as_array()
                .unwrap()
                .iter()
                .map(|h| (h, Some(level))),
        );
    }
    for (h, from) in jhints {
        let cmd = h["command"].as_str().unwrap();
        let args: Vec<&str> = h["args"]
            .as_array()
            .unwrap()
            .iter()
            .map(|a| a.as_str().unwrap())
            .collect();
        assert_eq!(
            cmd,
            format!("{base} {}", args.join(" ")),
            "args and command agree"
        );
        let context = format!("{} {o:?} json hint {cmd:?}", fx.name);
        let p = options_from_command(cmd, &base, o).unwrap_or_else(|e| panic!("{context}: {e}"));
        apply(&p, h["why"].as_str().unwrap(), &context, from);
        checked += 1;
    }
    checked
}

#[test]
fn r2_c1_a_printed_hint_preserves_the_options_in_effect_and_does_what_it_says() {
    let (many_fx, many) = many_errors(30);
    let mut checked = 0;
    let cases: Vec<(Fx, Vec<MappedDiagnostic>)> = ["n05_two_stage_echoes"]
        .iter()
        .map(|n| ("report", *n))
        .chain([
            ("remap", "f06_mismatched_variable_types"),
            ("remap", "f03_type_error_in_fn_body"),
        ])
        .map(|(d, n)| {
            let fx = load(d, n);
            let mapped = remap_all(&fx);
            (fx, mapped)
        })
        .chain(std::iter::once((many_fx, many)))
        .collect();
    for (fx, mapped) in &cases {
        for detail in [Detail::Summary, Detail::Snippet, Detail::Context] {
            for show_noise in [false, true] {
                for limit in [0usize, 1, 2, 5] {
                    let o = opts(detail)
                        .with_limit(limit)
                        .with_show_noise(show_noise)
                        .with_command("marigold build --message-format json prog.marigold");
                    checked += check_hints(fx, mapped, &o);
                }
            }
        }
    }
    assert!(checked > 150, "{checked}");
}

#[test]
fn r2_c2_hints_keep_only_and_default_options_are_not_spelled_out() {
    let fx = load("remap", "f06_mismatched_variable_types");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let plain = report.render_human(&opts(Detail::Snippet).with_limit(1));
    assert!(
        plain.contains("more: marigold build --limit 4   (expand more diagnostics)"),
        "{plain}"
    );
    let ctxlvl = report.render_human(&opts(Detail::Context).with_limit(1));
    assert!(
        ctxlvl.contains(
            "more: marigold build --detail context --limit 4   (expand more diagnostics)"
        ),
        "{ctxlvl}"
    );
    let noisy = report.render_human(&opts(Detail::Snippet).with_limit(2).with_show_noise(true));
    assert!(
        noisy.contains("more: marigold build --limit 5 --show-noise   (expand more diagnostics)"),
        "{noisy}"
    );
    let only = report.render_human(&opts(Detail::Summary).with_only(["d1", "d3"]));
    assert!(only.contains("--only d1 --detail snippet"), "{only}");
}

#[test]
fn r2_d1_the_primary_mark_is_always_in_view_and_a_far_secondary_is_summarised() {
    let fx = load("report", "n07_long_line_far_secondary");
    let mapped = remap_all(&fx);
    let src_line = fx.src.lines().next().unwrap();
    let secondary_col = src_line.find("String").unwrap() + 1;
    for width in [60usize, 72, 80, 100, 120, 200, 400] {
        for detail in [Detail::Snippet, Detail::Context, Detail::Raw] {
            let r = render_with(&fx, &mapped, &opts(detail).with_width(width));
            let lines = lines_of(&r.human);
            let src_at = lines
                .iter()
                .position(|l| l.starts_with("1 | "))
                .expect(&r.human);
            let source = &lines[src_at][4..];
            let marks = lines[src_at + 1]
                .trim_start()
                .strip_prefix("| ")
                .unwrap_or("");
            let caret = marks
                .find('^')
                .unwrap_or_else(|| panic!("{width}: no primary mark\n{}", r.human));
            let run = marks[caret..].chars().take_while(|c| *c == '^').count();
            assert_eq!(
                &source[caret..caret + 1],
                "x",
                "{width}: the mark must sit under the primary text\n{}",
                r.human
            );
            assert!(run >= 1);
            let dash = marks.contains('-');
            let also = r.human.contains(&format!("at column {secondary_col}"));
            assert!(
                dash != also,
                "{width}: the far secondary is either marked or listed, not both or neither\n{}",
                r.human
            );
            if also {
                assert!(r.human.contains("expected due to this"), "{}", r.human);
            }
        }
    }
}

#[test]
fn r2_d2_a_huge_line_with_far_apart_spans_keeps_the_primary_and_lists_the_other() {
    let body = format!("let q: String = {}x; 0", "x + ".repeat(80));
    let s = synth(&body, false);
    let first = s.body_at + body.find("String").unwrap();
    let last = s.body_at + body.rfind('x').unwrap();
    let d: RustcDiagnostic = serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [
            {"file_name": "gen.rs", "byte_start": last, "byte_end": last + 1, "is_primary": true, "label": "expected `String`, found `i32`"},
            {"file_name": "gen.rs", "byte_start": first, "byte_end": first + 6, "is_primary": false, "label": "expected due to this"}
        ],
        "children": [], "rendered": null
    })).unwrap();
    for width in [60usize, 80, 400] {
        let r = s.render(vec![d.clone()], &opts(Detail::Snippet).with_width(width));
        assert!(r.human.contains('^'), "{width}\n{}", r.human);
        let col = s.src.find("String").unwrap() + 1;
        let listed = r.human.contains(&format!("at column {col}"));
        let marked = r.human.lines().any(|l| {
            l.trim_start()
                .strip_prefix("| ")
                .is_some_and(|m| m.trim_start().starts_with('-'))
        });
        assert!(listed != marked, "{width}\n{}", r.human);
        assert_eq!(listed, width < 400, "{width}\n{}", r.human);
    }
}

fn hostile_name() -> &'static str {
    "\u{1b}[31mX\u{1b}]0;pwned\u{7}\u{202e}\u{2028}\u{2029}\u{2066}\u{200e}\u{e0041}"
}

#[test]
fn r2_e1_a_hostile_type_name_in_a_rule_title_is_neutralised_at_every_level() {
    let hostile_json =
        "\\u001b[31mX\\u001b]0;pwned\\u0007\\u202e\\u2028\\u2029\\u2066\\u200e\\udb40\\udc41";
    let fx = fx_with_diags("report", "n06_copy_item_type", |raw| {
        raw.replace(
            "String: std::marker::Copy",
            &format!("{hostile_json}: std::marker::Copy"),
        )
    });
    let mapped = remap_all(&fx);
    assert!(mapped.iter().any(|d| d.message.contains('\u{1b}')));
    for detail in Detail::ALL.iter().copied() {
        for color in [false, true] {
            for width in [60usize, 400] {
                let o = opts(detail)
                    .with_limit(5)
                    .with_color(color)
                    .with_width(width);
                let r = render_with(&fx, &mapped, &o);
                for d in r.json["diagnostics"].as_array().unwrap() {
                    let text = d["title"].as_str().unwrap();
                    assert!(!text.chars().any(hostile), "{detail:?} title: {text:?}");
                    if let Some(help) = d["explanation"]["help"].as_str() {
                        assert!(!help.chars().any(hostile), "{detail:?}: {help:?}");
                    }
                }
                let plain = strip_ansi(&r.human);
                if width == 400 && detail != Detail::Summary {
                    assert!(
                        plain.contains("\\u{1b}[31mX\\u{1b}]0;pwned\\u{7}\\u{202e}\\u{2028}"),
                        "{detail:?} {width}\n{plain}"
                    );
                }
                assert!(!plain.chars().any(hostile), "{detail:?}\n{plain}");
                if color {
                    assert_eq!(
                        plain,
                        render_with(&fx, &mapped, &o.clone().with_color(false)).human,
                        "colour only adds escape sequences"
                    );
                }
            }
        }
    }
}

#[test]
fn r2_e2_a_hostile_command_is_neutralised_in_every_hint() {
    let (fx, mapped) = many_errors(30);
    let cmd = format!("marigold build {}", hostile_name());
    for detail in Detail::ALL.iter().copied() {
        for limit in [1usize, 5] {
            let o = opts(detail)
                .with_limit(limit)
                .with_command(&cmd)
                .with_show_noise(true);
            let r = render_with(&fx, &mapped, &o);
            assert!(r.human.contains("more: "), "{detail:?}\n{}", r.human);
            assert!(!r.human.chars().any(hostile), "{detail:?}\n{}", r.human);
        }
    }
}

#[test]
fn r2_e3_line_and_paragraph_separators_and_tag_characters_are_escaped_everywhere() {
    let s = synth("let b: u8 = \"a\u{2028}b\u{2029}c\u{e0041}\"; b", false);
    let mut d = s.at(
        "\"a\u{2028}b\u{2029}c\u{e0041}\"",
        "",
        Some("lbl\u{2028}x\u{2066}y"),
    );
    d.message = "bad\u{2028}message\u{2029}here\u{e0020}".to_string();
    for detail in Detail::ALL.iter().copied() {
        let r = s.render(vec![d.clone()], &opts(detail));
        assert!(!r.human.chars().any(hostile), "{detail:?}\n{}", r.human);
        assert!(r.human.contains("\\u{2028}"), "{detail:?}\n{}", r.human);
    }
}

#[test]
fn r2_f_a_context_source_that_differs_from_the_remappers_never_panics() {
    let fixtures = [
        ("report", "n05_two_stage_echoes"),
        ("report", "n02_map_wrong_param_type"),
        ("report", "n06_copy_item_type"),
        ("remap", "f01_undefined_fn"),
        ("remap", "f03_type_error_in_fn_body"),
    ];
    for (dir, name) in fixtures {
        let fx = load(dir, name);
        let mapped = remap_all(&fx);
        let half = (0..=fx.src.len() / 2)
            .rev()
            .find(|i| fx.src.is_char_boundary(*i))
            .unwrap();
        let wide: String = fx
            .src
            .chars()
            .map(|c| if c.is_ascii_alphabetic() { 'é' } else { c })
            .collect();
        let others = [
            String::new(),
            "x".to_string(),
            "日本語".repeat(40),
            "😀".repeat(30),
            fx.src[..half].to_string(),
            wide,
            "\r\n".repeat(50),
        ];
        for other in &others {
            let ctx = ReportContext::new(other, NAME, &fx.program, &fx.prefix);
            let report = Report::new(&ctx, &mapped);
            for detail in Detail::ALL.iter().copied() {
                let o = opts(detail).with_limit(10).with_show_noise(true);
                let human = report.render_human(&o);
                assert!(human.is_empty() || human.ends_with('\n'));
                let j = report.json_string(&o);
                serde_json::from_str::<Value>(&j).unwrap();
            }
        }
    }
}

#[test]
fn r2_h_an_edit_is_never_printed_as_a_truncated_literal() {
    if !DEFAULT_FEATURES {
        return;
    }
    let fx = load("remap", "f12_moved_value_clone_suggestion");
    let mut mapped = remap_all(&fx);
    let long = "abcdefghij".repeat(10);
    let set = |mapped: &mut Vec<MappedDiagnostic>, text: &str| {
        let mut n = 0;
        for d in mapped.iter_mut() {
            for c in &mut d.children {
                let spans = std::iter::once(&mut c.primary)
                    .flatten()
                    .chain(c.secondary.iter_mut());
                for s in spans {
                    if let Some(g) = s.suggestion.as_mut() {
                        g.replacement = text.to_string();
                        n += 1;
                    }
                }
            }
        }
        assert!(n > 0);
    };
    set(&mut mapped, &long);
    let r = render_with(&fx, &mapped, &opts(Detail::Context));
    let edit: Vec<&str> = r
        .human
        .lines()
        .filter(|l| l.contains("edit:") || l.starts_with("          "))
        .collect();
    let text = edit.join(" ");
    assert!(text.contains("100 characters"), "{}", r.human);
    assert!(
        !text.contains("...`") && !text.contains(&long[..30]),
        "{}",
        r.human
    );
    set(&mut mapped, "a\tb\nc");
    let r = render_with(&fx, &mapped, &opts(Detail::Context));
    assert!(!r.human.contains("a    b"), "{}", r.human);
    assert!(r.human.contains("5 characters"), "{}", r.human);
    set(&mut mapped, "short");
    let r = render_with(&fx, &mapped, &opts(Detail::Context));
    assert!(r.human.contains("`short`"), "{}", r.human);
}

#[test]
fn r2_i_the_json_schema_is_documented_in_the_module() {
    let text = std::fs::read_to_string(Path::new(env!("CARGO_MANIFEST_DIR")).join("src/report.rs"))
        .unwrap();
    let docs: String = text
        .lines()
        .take_while(|l| l.starts_with("//!") || l.is_empty())
        .collect::<Vec<_>>()
        .join("\n");
    let mut keys: Vec<&str> = Vec::new();
    for list in [
        JSON_TOP_KEYS,
        JSON_COUNTS_KEYS,
        JSON_DIAG_L0,
        JSON_DIAG_L1,
        JSON_DIAG_L2,
        JSON_DIAG_L3,
    ] {
        keys.extend_from_slice(list);
    }
    keys.extend([
        "why",
        "adds",
        "args",
        "command",
        "detail_name",
        "start_column",
        "end_column",
        "marks",
        "precision",
        "approximate",
        "role",
        "applicable",
        "alternatives",
        "same_cause_as",
        "next",
    ]);
    for k in keys {
        assert!(
            docs.contains(&format!("`{k}`")),
            "the module docs never explain the JSON key `{k}`"
        );
    }
    for word in [
        "occurrences",
        "entries",
        "`marigold build` and `marigold run` accept",
    ] {
        assert!(docs.contains(word), "the module docs must say {word:?}");
    }
    assert!(
        !docs.contains("not accepted by any"),
        "the flags are accepted by marigold build and marigold run now"
    );
    assert!(text.contains("# JSON") || docs.contains("# JSON"));
}

fn many_with_command(n: usize, command: &str) -> (Fx, Vec<MappedDiagnostic>, RenderOptions) {
    let (fx, mapped) = many_errors(n);
    (fx, mapped, opts(Detail::Snippet).with_command(command))
}

#[test]
fn r2_j_more_hints_are_never_truncated_at_any_width() {
    let command = "marigold build --message-format json --manifest-path /very/long/path/to/some/project/Cargo.toml prog.marigold";
    for width in [60usize, 72, 80] {
        let (fx, mapped, o) = many_with_command(40, command);
        for detail in [Detail::Summary, Detail::Snippet] {
            let o = o
                .clone()
                .with_width(width)
                .with_detail(detail)
                .with_limit(1);
            let r = render_with(&fx, &mapped, &o);
            let hints = human_hints(&r.human);
            assert!(hints.len() >= 2, "{width}\n{}", r.human);
            for (cmd, why) in &hints {
                assert!(
                    cmd.starts_with(command) && !cmd.contains("..."),
                    "{width}: {cmd:?}"
                );
                assert!(
                    !why.contains("...") && !why.is_empty() || cmd.contains("--only"),
                    "{width}: {why:?}"
                );
                options_from_command(cmd, command, &o).unwrap();
            }
            assert!(
                hints.iter().any(|(_, why)| why == "list them all"),
                "{width}\n{}",
                r.human
            );
            assert!(
                r.human.contains("... and 19 more diagnostics")
                    || r.human.contains("... and 20 more diagnostics"),
                "{}",
                r.human
            );
        }
    }
}

#[test]
fn r2_k1_child_notes_carry_the_precision_of_their_location() {
    if !DEFAULT_FEATURES {
        return;
    }
    let fx = load("remap", "f12_moved_value_clone_suggestion");
    let mapped = remap_all(&fx);
    let r = render_with(
        &fx,
        &mapped,
        &opts(Detail::Context)
            .with_limit(10)
            .with_show_noise(true)
            .with_width(100),
    );
    let notes: Vec<&Value> = r.json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .flat_map(|d| d["notes"].as_array().unwrap().iter())
        .filter(|n| n["location"]["approximate"] == true)
        .collect();
    assert!(
        !notes.is_empty(),
        "the fixture needs an approximate child location"
    );
    assert!(
        r.human
            .lines()
            .any(|l| l.contains("(at prog.marigold:") && l.contains("~)")),
        "{}",
        r.human
    );
}

#[test]
fn r2_k2_the_tilde_legend_is_printed_exactly_when_a_tilde_is_shown_at_any_level() {
    let mut shown = 0;
    let mut absent = 0;
    for (dir, name) in all_fixtures() {
        let fx = load(dir, name.as_str());
        let mapped = remap_all(&fx);
        for detail in Detail::ALL.iter().copied() {
            for limit in [0usize, 1, 3, 10] {
                let o = opts(detail).with_limit(limit).with_width(100);
                let r = render_with(&fx, &mapped, &o);
                let plain = &r.human;
                let legend = plain
                    .lines()
                    .any(|l| l.starts_with("~ marks an approximate position"));
                let body: String = plain
                    .lines()
                    .filter(|l| !l.starts_with("~ marks an approximate position"))
                    .collect::<Vec<_>>()
                    .join("\n");
                let tilde = approx_shown(&body);
                assert_eq!(
                    legend, tilde,
                    "{dir}/{name} {detail:?} limit {limit}\n{plain}"
                );
                if tilde {
                    shown += 1;
                } else {
                    absent += 1;
                }
            }
        }
    }
    assert!(shown > 20 && absent > 20, "{shown} {absent}");
}

fn bookkeeping(
    level: marigold_grammar::rustc_json::Level,
    message: &str,
    like: &MappedDiagnostic,
) -> MappedDiagnostic {
    let mut d = like.clone();
    d.level = level;
    d.message = message.to_string();
    d.code = None;
    d.primary = None;
    d.secondary.clear();
    d.children.clear();
    d.rendered = None;
    d
}

#[test]
fn r2_s1_counts_are_a_struct_ice_is_an_error_and_only_real_bookkeeping_is_meta() {
    use marigold_grammar::rustc_json::Level;
    let fx = load("remap", "f01_undefined_fn");
    let base = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let plain = Report::new(&ctx, &base).counts();
    assert_eq!((plain.errors, plain.warnings, plain.other), (1, 0, 0));
    let mut ice = base.clone();
    ice[0].level = Level::Ice;
    let c = Report::new(&ctx, &ice).counts();
    assert_eq!(c.errors, 1, "an internal compiler error is an error: {c:?}");
    let like = &base[0];
    let mut mixed = base.clone();
    mixed.push(bookkeeping(
        Level::Error,
        "aborting due to 1 previous error",
        like,
    ));
    mixed.push(bookkeeping(Level::Warning, "1 warning emitted", like));
    mixed.push(bookkeeping(
        Level::FailureNote,
        "For more information about this error",
        like,
    ));
    let c = Report::new(&ctx, &mixed).counts();
    assert_eq!(
        (c.errors, c.warnings, c.meta),
        (1, 0, plain.meta + 3),
        "{c:?}"
    );
    let mut real = base.clone();
    real.push(bookkeeping(Level::Error, "the program emitted", like));
    let c = Report::new(&ctx, &real).counts();
    assert_eq!(
        (c.errors, c.meta),
        (2, plain.meta),
        "an error is never bookkeeping: {c:?}"
    );
    let o = opts(Detail::Summary);
    let j = Report::new(&ctx, &mixed).json_value(&o);
    assert_eq!(j["counts"]["meta"], plain.meta + 3);
    let noisy = load("remap", "f03_type_error_in_fn_body");
    let mapped = remap_all(&noisy);
    let ctx = ReportContext::new(&noisy.src, NAME, &noisy.program, &noisy.prefix);
    let c = Report::new(&ctx, &mapped).counts();
    assert_eq!((c.errors, c.hidden_noise), (1, 3), "{c:?}");
    assert_eq!(c.warnings, 3);
    assert_eq!(c.hidden_echo, 0);
    assert!(format!("{:?}", Report::new(&ctx, &mapped)).contains("Report"));
    assert_eq!(Detail::ALL.len(), 4);
}

#[test]
fn r2_s2_a_whole_expression_location_is_drawn_and_reported_as_such() {
    use marigold_grammar::remap::Precision;
    let fx = load("remap", "f01_undefined_fn");
    let mut mapped = remap_all(&fx);
    mapped[0].primary.as_mut().unwrap().precision = Precision::Expression;
    let summary = render_with(&fx, &mapped, &opts(Detail::Summary));
    assert!(
        summary.human.contains(":1:") && summary.human.contains("~~ [d1]"),
        "{}",
        summary.human
    );
    assert!(
        summary.human.contains("~ marks an approximate position"),
        "{}",
        summary.human
    );
    let snippet = render_with(&fx, &mapped, &opts(Detail::Snippet));
    assert!(
        snippet.human.contains("(whole expression)"),
        "{}",
        snippet.human
    );
    assert!(
        snippet
            .human
            .lines()
            .any(|l| l.trim_start().starts_with("| ") && l.contains('~')),
        "{}",
        snippet.human
    );
    assert!(
        snippet.human.contains("~ marks an approximate position"),
        "{}",
        snippet.human
    );
    let d = &snippet.json["diagnostics"][0];
    assert_eq!(d["location"]["precision"], "expression");
    assert_eq!(d["location"]["approximate"], true);
    assert_eq!(d["snippet"][0]["annotations"][0]["marks"], "approximate");
}

#[test]
fn r2_s3_wide_emoji_before_the_error_keep_the_marks_aligned() {
    let fx = load("report", "n08_wide_emoji_before_error");
    let mapped = remap_all(&fx);
    for width in [60usize, 80, 120] {
        let r = render_with(&fx, &mapped, &opts(Detail::Snippet).with_width(width));
        let lines = lines_of(&r.human);
        let at = lines.iter().position(|l| l.starts_with("1 | ")).unwrap();
        let marks = lines[at + 1].trim_start().strip_prefix("| ").unwrap();
        let col = marks.find('^').unwrap();
        let shown = &lines[at][4..];
        let before: String = shown.chars().take_while(|_| true).collect();
        let upto = shown
            .char_indices()
            .scan(0usize, |acc, (i, c)| {
                let w = cols(&c.to_string());
                let here = *acc;
                *acc += w;
                Some((i, here))
            })
            .find(|(_, w)| *w >= col)
            .map(|(i, _)| i)
            .unwrap();
        assert!(
            before[upto..].starts_with('+') || before[upto..].starts_with('x'),
            "{width}: the caret is under {:?}\n{}",
            &before[upto..],
            r.human
        );
    }
}

#[test]
fn r2_s4_unknown_ids_and_an_empty_selection_still_get_a_footer() {
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let human = report.render_human(&opts(Detail::Snippet).with_only(["d9"]));
    let lines = lines_of(&human);
    assert_eq!(
        lines[0], "error: no diagnostic with id `d9` (ids run from d1 to d1)",
        "{human}"
    );
    assert_eq!(lines[1], "", "{human}");
    assert!(lines[2].starts_with("no diagnostics shown"), "{human}");
    let none: Vec<MappedDiagnostic> = vec![];
    let report = Report::new(&ctx, &none);
    let human = report.render_human(&opts(Detail::Snippet).with_only(["d1", "d1"]));
    assert!(
        human.starts_with(
            "error: no diagnostic with id `d1` (there are none)\n\nno diagnostics shown"
        ),
        "{human}"
    );
    assert_eq!(human.matches("no diagnostic with id").count(), 1, "{human}");
}

#[test]
fn r2_s5_level_zero_titles_are_cut_at_words_and_stay_distinguishable() {
    let fx = load("remap", "f06_mismatched_variable_types");
    let mapped = remap_all(&fx);
    let r = render_with(&fx, &mapped, &opts(Detail::Summary).with_width(80));
    let titles: Vec<String> = lines_of(&r.human)
        .into_iter()
        .filter(|l| l.contains(" --> "))
        .map(|l| {
            let start = l.find("]: ").unwrap() + 3;
            l[start..l.find(" --> ").unwrap()].to_string()
        })
        .collect();
    assert_eq!(titles.len(), 3, "{}", r.human);
    assert_ne!(titles[0], titles[1], "d1 and d2 must differ:\n{}", r.human);
    let full = [
        "items of stream variable `ys` are not Copy: `String`",
        "items of stream variable `ys` are not Copy",
        "items of stream variable `ys` are not Copy",
    ];
    for (shown, full) in titles.iter().zip(full) {
        if let Some((head, tail)) = shown.split_once("...") {
            let head = head.trim_end_matches(' ');
            assert!(
                full.starts_with(head) && full[head.len()..].starts_with(' '),
                "head of {shown:?} is not word-aligned in {full:?}"
            );
            if !tail.is_empty() {
                let tail = tail.trim_start_matches(' ');
                assert!(
                    full.ends_with(tail) && full[..full.len() - tail.len()].ends_with(' '),
                    "tail of {shown:?} is not word-aligned in {full:?}"
                );
            }
        } else {
            assert_eq!(shown, full);
        }
    }
}

#[test]
fn r2_s6_provenance_never_stutters() {
    for (dir, name) in all_fixtures() {
        let fx = load(dir, &name);
        let mapped = remap_all(&fx);
        let r = render_with(
            &fx,
            &mapped,
            &opts(Detail::Context).with_limit(50).with_show_noise(true),
        );
        assert!(
            !r.human.contains("mapped: not mapped"),
            "{name}\n{}",
            r.human
        );
    }
}

#[test]
fn r2_s7_a_help_that_introduces_a_list_carries_the_list() {
    let fx = load("remap", "f03_type_error_in_fn_body");
    let mapped = remap_all(&fx);
    let r = render_with(&fx, &mapped, &opts(Detail::Context).with_width(100));
    assert!(
        r.human.contains("`&i32` implements `Add<i32>`"),
        "{}",
        r.human
    );
    assert!(
        !r.human.contains("implement trait `Add<Rhs>`\n"),
        "{}",
        r.human
    );
}

#[test]
fn r2_s8_json_snippet_text_is_bounded_and_says_which_columns_it_holds() {
    let body = format!("let q: String = {}x; 0", "x + ".repeat(60_000));
    let s = synth(&body, false);
    let last = s.body_at + body.rfind('x').unwrap();
    let d: RustcDiagnostic = serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [{"file_name": "gen.rs", "byte_start": last, "byte_end": last + 1, "is_primary": true, "label": "here"}],
        "children": [], "rendered": null
    })).unwrap();
    let mapped = synth_map(&s, &[d]);
    let fx = synth_fx(&s);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let text = report.json_string(&opts(Detail::Snippet));
    assert!(
        text.len() < 16 * 1024,
        "{} bytes of JSON for one line",
        text.len()
    );
    let j: Value = serde_json::from_str(&text).unwrap();
    let line = &j["diagnostics"][0]["snippet"][0];
    let shown = line["text"].as_str().unwrap();
    let from = line["text_start_column"].as_u64().unwrap() as usize;
    let to = line["text_end_column"].as_u64().unwrap() as usize;
    let source_line = fx.src.lines().next().unwrap();
    let want: String = source_line.chars().skip(from - 1).take(to - from).collect();
    assert_eq!(shown, want);
    let ann = &line["annotations"][0];
    let col = ann["start_column"].as_u64().unwrap() as usize;
    assert!(
        from <= col && col <= to,
        "the annotation must lie in the shown text: {from} {col} {to}"
    );
    let short = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&short);
    let r = render_with(&short, &mapped, &opts(Detail::Snippet));
    assert!(r.json["diagnostics"][0]["snippet"][0]
        .get("text_start_column")
        .is_none());
}

fn plain_error(message: &str) -> RustcDiagnostic {
    serde_json::from_value(json!({
        "message": message, "code": {"code": "E0308"}, "level": "error",
        "spans": [], "children": [], "rendered": null
    }))
    .unwrap()
}

#[test]
fn r3_n03_an_echo_and_a_visible_diagnostic_with_the_same_text_are_never_merged() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 4;
    let original = gen_diag(
        &s.program.rust,
        at,
        at + 1,
        Some("label"),
        "error",
        Some("E0308"),
        "mismatched types",
    );
    let echo = gen_diag(
        &s.program.rust,
        0,
        1,
        None,
        "error",
        Some("E0308"),
        "mismatched types",
    );
    let located_nowhere = plain_error("mismatched types");
    let mapped = synth_map(&s, &[original, echo, located_nowhere]);
    let r = render_with(&synth_fx(&s), &mapped, &opts(Detail::Context).with_limit(5));
    let shown = r.json["diagnostics"].as_array().unwrap();
    assert_eq!(shown.len(), 2, "{}", r.human);
    assert_eq!(r.json["hidden"].as_array().unwrap().len(), 1, "{}", r.human);
    assert_eq!(r.json["hidden"][0]["reason"], "generated_echo");
    assert!(shown.iter().all(|d| d["repeats"] == 1), "{}", r.human);
    assert_eq!(
        shown
            .iter()
            .map(|d| d["echoes"].as_u64().unwrap())
            .sum::<u64>(),
        1,
        "{}",
        r.human
    );
}

#[test]
fn r3_n01_n02_diagnostics_that_differ_in_level_or_code_are_never_merged() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 4;
    let make = |level: &str, code: Option<&str>| {
        gen_diag(
            &s.program.rust,
            at,
            at + 1,
            Some("label"),
            level,
            code,
            "same words",
        )
    };
    let cases: [(&str, Vec<RustcDiagnostic>); 3] = [
        (
            "level",
            vec![make("error", Some("E0308")), make("warning", Some("E0308"))],
        ),
        (
            "code",
            vec![make("error", Some("E0308")), make("error", Some("E0277"))],
        ),
        (
            "code present",
            vec![make("error", Some("E0308")), make("error", None)],
        ),
    ];
    for (what, diags) in cases {
        let mapped = synth_map(&s, &diags);
        let r = render_with(&synth_fx(&s), &mapped, &opts(Detail::Summary).with_limit(5));
        assert_eq!(
            r.json["diagnostics"].as_array().unwrap().len(),
            2,
            "{what}\n{}",
            r.human
        );
        assert!(
            r.json["diagnostics"]
                .as_array()
                .unwrap()
                .iter()
                .all(|d| d["repeats"] == 1),
            "{what}"
        );
    }
}

#[test]
fn r3_n05_an_echo_that_rustc_repeated_counts_every_repeat_on_its_original() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 4;
    let original = gen_diag(
        &s.program.rust,
        at,
        at + 1,
        Some("label"),
        "error",
        Some("E0308"),
        "mismatched types",
    );
    let echo = gen_diag(
        &s.program.rust,
        0,
        1,
        None,
        "error",
        Some("E0308"),
        "mismatched types",
    );
    let mapped = synth_map(&s, &[original, echo.clone(), echo.clone(), echo]);
    let r = render_with(&synth_fx(&s), &mapped, &opts(Detail::Context).with_limit(5));
    assert_eq!(r.json["diagnostics"].as_array().unwrap().len(), 1);
    assert_eq!(r.json["diagnostics"][0]["echoes"], 3, "{}", r.human);
    assert_eq!(r.json["counts"]["hidden_echo"], 3);
    assert!(
        r.human.contains("repeated 3 times inside generated code") || r.human.contains("3 times"),
        "{}",
        r.human
    );
}

#[test]
fn r3_n04_only_errors_and_warnings_can_be_echoes() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 4;
    let original = gen_diag(
        &s.program.rust,
        at,
        at + 1,
        None,
        "note",
        None,
        "a plain note",
    );
    let same_words_in_glue = gen_diag(&s.program.rust, 0, 1, None, "note", None, "a plain note");
    let mapped = synth_map(&s, &[original, same_words_in_glue]);
    let r = render_with(&synth_fx(&s), &mapped, &opts(Detail::Summary).with_limit(5));
    assert_eq!(
        r.json["diagnostics"].as_array().unwrap().len(),
        2,
        "{}",
        r.human
    );
    assert!(r.json["hidden"].as_array().unwrap().is_empty());
}

#[test]
fn r3_n07_an_error_with_a_code_is_never_bookkeeping_whatever_it_says() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let mapped = synth_map(&s, &[plain_error("aborting due to 2 previous errors")]);
    let r = render_with(&synth_fx(&s), &mapped, &opts(Detail::Summary));
    assert_eq!(
        r.json["diagnostics"].as_array().unwrap().len(),
        1,
        "{}",
        r.human
    );
    assert_eq!(r.json["counts"]["meta"], 0);
}

#[test]
fn r3_n10_diagnostics_at_one_start_are_ordered_by_where_they_end() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 4;
    let short = gen_diag(
        &s.program.rust,
        at,
        at + 1,
        None,
        "error",
        Some("E0308"),
        "same words",
    );
    let long = gen_diag(
        &s.program.rust,
        at,
        at + 3,
        None,
        "error",
        Some("E0308"),
        "same words",
    );
    for diags in [
        vec![short.clone(), long.clone()],
        vec![long.clone(), short.clone()],
    ] {
        let mapped = synth_map(&s, &diags);
        let r = render_with(&synth_fx(&s), &mapped, &opts(Detail::Summary));
        let ends: Vec<u64> = r.json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .map(|d| d["location"]["range"]["end_column"].as_u64().unwrap())
            .collect();
        assert_eq!(ends.len(), 2, "{}", r.human);
        assert!(ends[0] < ends[1], "{ends:?}\n{}", r.human);
    }
}

#[test]
fn r3_n24_a_selection_that_is_cut_never_offers_to_expand_more_diagnostics() {
    let (fx, mapped) = many_errors(60);
    let ids: Vec<String> = (1..=55).map(|i| format!("d{i}")).collect();
    let r = render_with(
        &fx,
        &mapped,
        &opts(Detail::Snippet).with_only(ids).with_limit(1),
    );
    assert!(!r.human.contains("expand more diagnostics"), "{}", r.human);
    assert!(
        r.json["disclosure"]["next"]
            .as_array()
            .unwrap()
            .iter()
            .all(|h| h["why"] != "expand_more"),
        "{}",
        r.human
    );
}

fn with_edit(s: &Synth, from: usize, to: usize, replacement: &str) -> RustcDiagnostic {
    let at = s.body_at + 12;
    serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 3, "is_primary": true, "label": "here"}],
        "children": [{"message": "change it", "level": "help", "code": null,
            "spans": [{"file_name": "gen.rs", "byte_start": at + from, "byte_end": at + to,
                       "is_primary": true, "suggested_replacement": replacement,
                       "suggestion_applicability": "MachineApplicable"}],
            "children": []}],
        "rendered": null
    }))
    .unwrap()
}

#[test]
fn r3_n28_an_edit_says_whether_it_inserts_deletes_or_replaces() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let line = s.src.lines().next().unwrap();
    let col = |from: usize| line.find("\"y\"").unwrap() + from + 1;
    let cases = [
        (0, 3, "", format!("delete `\"y\"` at 1:{}", col(0))),
        (
            0,
            3,
            "5",
            format!("replace `\"y\"` at 1:{} with `5`", col(0)),
        ),
        (1, 1, "z", format!("insert `z` at 1:{}", col(1))),
        (1, 2, "", format!("delete `y` at 1:{}", col(1))),
    ];
    for (from, to, replacement, expected) in cases {
        let mapped = synth_map(&s, &[with_edit(&s, from, to, replacement)]);
        let r = render_with(
            &synth_fx(&s),
            &mapped,
            &opts(Detail::Context).with_width(120),
        );
        assert!(
            r.human.contains(&format!("= edit: one edit: {expected}")),
            "{expected}\n{}",
            r.human
        );
    }
}

#[test]
fn r3_n45_the_width_of_every_range_of_wide_characters_is_two_columns() {
    let wide: [u32; 36] = [
        0x1100, 0x115F, 0x2E80, 0x303E, 0x3041, 0x33FF, 0x3400, 0x4DBF, 0x4E00, 0x9FFF, 0xA000,
        0xA4CF, 0xAC00, 0xBA85, 0xD55C, 0xD7A3, 0xF900, 0xFAFF, 0xFE30, 0xFE6F, 0xFF00, 0xFF21,
        0xFF60, 0xFFE0, 0xFFE6, 0x1F300, 0x1F600, 0x1F64F, 0x1F900, 0x1F9FF, 0x20000, 0x2A6DF,
        0x3FFFD, 0x231A, 0x2614, 0x26A1,
    ];
    let narrow: [u32; 8] = [
        0x10FF, 0xD7A4, 0xFF61, 0xFFE7, 0x1F650, 0x1F8FF, 0x2600, 0x00E9,
    ];
    let zero: [u32; 5] = [0x300, 0x36F, 0x200D, 0xFE0F, 0x20D0];
    let cases = wide
        .iter()
        .map(|c| (*c, 2usize))
        .chain(narrow.iter().map(|c| (*c, 1)))
        .chain(zero.iter().map(|c| (*c, 0)));
    for (code, expected) in cases {
        let c = char::from_u32(code).unwrap();
        let s = synth(&format!("a{c}x"), false);
        let diag = s.at("x", "", Some("here"));
        let r = s.render(vec![diag], &opts(Detail::Snippet).with_width(200));
        let lines = lines_of(&r.human);
        let at = lines.iter().position(|l| l.starts_with("1 | ")).unwrap();
        let caret = lines[at + 1]
            .trim_start()
            .strip_prefix("| ")
            .unwrap()
            .find('^')
            .unwrap();
        let prefix = "fn f(x: i32) -> i32 { a".len();
        assert_eq!(caret, prefix + expected, "U+{code:X}\n{}", r.human);
    }
}

#[test]
fn r3_n50_the_same_rule_for_different_functions_is_not_the_same_cause() {
    let fx = load("report", "n05_two_stage_echoes");
    let mapped = remap_all(&fx);
    let r = render_with(
        &fx,
        &mapped,
        &opts(Detail::Context).with_limit(10).with_width(100),
    );
    let diagnostics = r.json["diagnostics"].as_array().unwrap();
    let rules: Vec<&Value> = diagnostics
        .iter()
        .filter(|d| d["level"] == "error")
        .map(|d| &d["explanation"]["rule"])
        .collect();
    assert_eq!(rules.len(), 2, "{}", r.human);
    assert_eq!(rules[0], rules[1], "one rule, two functions\n{}", r.human);
    assert!(
        diagnostics.iter().all(|d| d["same_cause_as"].is_null()),
        "{}",
        r.human
    );
    assert!(!r.human.contains("same cause as"), "{}", r.human);
}

#[test]
fn r3_n26_exactly_the_cap_of_selected_diagnostics_is_expanded() {
    let (fx, mapped) = many_errors(60);
    for (count, expanded) in [(50usize, 50usize), (51, 50), (49, 49)] {
        let ids: Vec<String> = (1..=count).map(|i| format!("d{i}")).collect();
        let r = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(ids));
        let levels: Vec<u64> = r.json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .map(|d| d["disclosure"]["level"].as_u64().unwrap())
            .collect();
        assert_eq!(levels.len(), count);
        assert_eq!(
            levels.iter().filter(|l| **l == 1).count(),
            expanded,
            "{count}"
        );
    }
}

fn with_notes(s: &Synth, n: usize) -> RustcDiagnostic {
    let at = s.body_at + 4;
    let children: Vec<Value> = (0..n)
        .map(|i| json!({"message": format!("note number {i}"), "level": "note", "code": null, "spans": [], "children": []}))
        .collect();
    serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 1, "is_primary": true, "label": "here"}],
        "children": children, "rendered": null
    }))
    .unwrap()
}

#[test]
fn r3_n30_notes_are_capped_at_exactly_the_limit() {
    let s = synth("let b: u8 = \"y\"; b", false);
    for (n, shown, hidden) in [
        (11usize, 11usize, 0usize),
        (12, 12, 0),
        (13, 12, 1),
        (20, 12, 8),
    ] {
        let mapped = synth_map(&s, &[with_notes(&s, n)]);
        let r = render_with(
            &synth_fx(&s),
            &mapped,
            &opts(Detail::Context).with_width(120),
        );
        let count = r
            .human
            .lines()
            .filter(|l| l.contains("= note: note number"))
            .count();
        assert_eq!(count, shown, "{n}\n{}", r.human);
        let more = r
            .human
            .lines()
            .find(|l| l.contains("hidden (long type names"));
        match hidden {
            0 => assert!(more.is_none(), "{n}\n{}", r.human),
            1 => assert!(more.unwrap().contains("1 more note hidden"), "{n}"),
            k => assert!(
                more.unwrap().contains(&format!("{k} more notes hidden")),
                "{n}\n{}",
                r.human
            ),
        }
    }
}

#[test]
fn r3_n37_a_name_that_is_only_part_of_an_identifier_is_not_evidence() {
    let titled = |name: &str| {
        let fx = fx_with_diags("report", "n01_undefined_stream_variable", |raw| {
            raw.replace(
                "cannot find value `xs`",
                &format!("cannot find value `{name}`"),
            )
        });
        let mapped = remap_all(&fx);
        let r = render_with(&fx, &mapped, &opts(Detail::Context).with_width(100));
        r.json["diagnostics"][0].clone()
    };
    let whole = titled("xs");
    assert_eq!(whole["explanation"]["rule"], "undefined-stream-variable");
    for part in ["x", "s", "xs.map", "inc"] {
        let d = titled(part);
        assert!(d["explanation"].is_null(), "{part}: {d}");
        assert_eq!(
            d["title"],
            format!("cannot find value `{part}` in this scope"),
            "{part}"
        );
    }
}

#[test]
fn r3_n39_n40_a_type_with_backticks_in_it_is_not_quoted_in_a_rule_title() {
    let fx = fx_with_diags("report", "n06_copy_item_type", |raw| {
        raw.replace(
            "`String: std::marker::Copy`",
            "`Str`ing: std::marker::Copy`",
        )
    });
    let mapped = remap_all(&fx);
    let r = render_with(&fx, &mapped, &opts(Detail::Context).with_width(100));
    let d = r.json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .find(|d| d["explanation"]["rule"] == "stream-variable-item-not-copy")
        .unwrap_or_else(|| panic!("{}", r.human));
    assert_eq!(
        d["title"], "items of stream variable `ys` are not Copy",
        "{}",
        r.human
    );
    let fx = fx_with_diags("report", "n03_filter_returns_non_bool", |raw| {
        raw.replace("but it resolves to `i32`\"", "but it resolves to `i`3`2`\"")
    });
    let mapped = remap_all(&fx);
    let r = render_with(&fx, &mapped, &opts(Detail::Context).with_width(100));
    let d = r.json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .find(|d| d["explanation"]["rule"] == "stage-function-return-type")
        .unwrap_or_else(|| panic!("{}", r.human));
    assert_eq!(
        d["title"],
        "expected `Ready<i32>` to be a future that resolves to `bool`, but it resolves to `i`3`2`",
        "{}",
        r.human
    );
}

#[test]
fn r3_n31_a_lint_switch_note_is_dropped_only_when_it_is_exactly_that() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 4;
    let notes = [
        ("`#[warn(unused_mut)]` on by default", false),
        ("`#[warn(unused_mut)]` is a lint", true),
        ("this lint is on by default", true),
        ("a plain note", true),
    ];
    let children: Vec<Value> = notes
        .iter()
        .map(|(m, _)| json!({"message": m, "level": "note", "code": null, "spans": [], "children": []}))
        .collect();
    let d: RustcDiagnostic = serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 1, "is_primary": true, "label": "here"}],
        "children": children, "rendered": null
    }))
    .unwrap();
    let mapped = synth_map(&s, &[d]);
    let r = render_with(
        &synth_fx(&s),
        &mapped,
        &opts(Detail::Context).with_width(200),
    );
    for (m, shown) in notes {
        assert_eq!(r.human.contains(m), shown, "{m}\n{}", r.human);
    }
}

#[test]
fn r3_n60_a_span_over_more_than_four_lines_shows_only_its_first_and_last_line() {
    let rows = |k: usize| {
        let body: Vec<String> = (0..k).map(|i| format!("let v{i} = {i};")).collect();
        let body = body.join("\n");
        let s = synth(&format!("{body} 0"), false);
        let first = "let v0 = 0;";
        let diag = s.at(&body, "", Some("spans lines"));
        let r = s.render(vec![diag], &opts(Detail::Snippet).with_width(120));
        let numbered = r
            .human
            .lines()
            .filter(|l| {
                l.split_once(" | ")
                    .is_some_and(|(n, _)| n.trim().parse::<usize>().is_ok())
            })
            .count();
        assert!(r.human.contains(first), "{}", r.human);
        numbered
    };
    assert_eq!(rows(3), 3);
    assert_eq!(rows(4), 4);
    assert_eq!(rows(5), 2);
    assert_eq!(rows(9), 2);
}

#[test]
fn r3_n62_a_long_file_name_is_cut_from_the_left_at_48_columns() {
    let fx = load("remap", "f01_undefined_fn");
    let mapped = remap_all(&fx);
    for (len, expected) in [(41usize, 41usize), (44, 44), (48, 48), (49, 48), (90, 48)] {
        let name = format!("{}x.marigold", "d".repeat(len - 10));
        assert_eq!(name.len(), len);
        let ctx = ReportContext::new(&fx.src, &name, &fx.program, &fx.prefix);
        let report = Report::new(&ctx, &mapped);
        let human = report.render_human(&opts(Detail::Snippet).with_width(200));
        let arrow = human.lines().find(|l| l.contains("--> ")).unwrap();
        let shown = arrow
            .split_once("--> ")
            .unwrap()
            .1
            .split(" [d")
            .next()
            .unwrap();
        let shown_name = shown
            .rsplit_once(':')
            .unwrap()
            .0
            .rsplit_once(':')
            .unwrap()
            .0;
        assert_eq!(shown_name.chars().count(), expected, "{len}: {arrow}");
        assert_eq!(shown_name.starts_with("..."), len > 48, "{len}: {arrow}");
    }
}

#[test]
fn r3_n65_a_carriage_return_in_rustcs_own_text_is_not_shown_as_an_escape() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 4;
    let d: RustcDiagnostic = serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 1, "is_primary": true, "label": "here"}],
        "children": [],
        "rendered": "error[E0308]: mismatched types\r\n --> gen.rs:1:1\r\n"
    }))
    .unwrap();
    let mapped = synth_map(&s, &[d]);
    let r = render_with(&synth_fx(&s), &mapped, &opts(Detail::Raw).with_width(120));
    assert!(
        r.human.contains("| error[E0308]: mismatched types\n"),
        "{}",
        r.human
    );
    assert!(!r.human.contains("\\u{d}"), "{}", r.human);
}

fn echo_diag(
    s: &Synth,
    primary: (usize, usize),
    secondaries: &[&str],
    glue: bool,
) -> RustcDiagnostic {
    let mut spans = vec![json!({
        "file_name": "gen.rs",
        "byte_start": primary.0, "byte_end": primary.1, "is_primary": true, "label": "p"
    })];
    for name in secondaries {
        let at = s.body_at + s.src[s.src.find('{').unwrap() + 2..].find(name).unwrap();
        spans.push(json!({
            "file_name": "gen.rs",
            "byte_start": at, "byte_end": at + name.len(), "is_primary": false,
            "label": format!("about {name}")
        }));
    }
    let _ = glue;
    serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": spans, "children": [], "rendered": null
    }))
    .unwrap()
}

fn echoes_per_original(originals: &[&[&str]], echo: &[&str], filler: usize) -> (Vec<u64>, u64) {
    let mut body = String::from("let s1 = 1; let s2 = 2; let s3 = 3; ");
    for i in 0..originals.len() + filler {
        body.push_str(&format!("let v{i} = {i}; "));
    }
    body.push('0');
    let s = synth(&body, false);
    let mut diags = Vec::new();
    for (i, secondaries) in originals.iter().enumerate() {
        let name = format!("v{i}");
        let at = s.body_at + s.src[s.src.find('{').unwrap() + 2..].find(&name).unwrap();
        diags.push(echo_diag(&s, (at, at + name.len()), secondaries, false));
    }
    diags.push(echo_diag(&s, (0, 1), echo, true));
    let mapped = synth_map(&s, &diags);
    let r = render_with(
        &synth_fx(&s),
        &mapped,
        &opts(Detail::Context).with_limit(20),
    );
    let per: Vec<u64> = r.json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| d["echoes"].as_u64().unwrap())
        .collect();
    (per, r.json["counts"]["hidden_echo"].as_u64().unwrap())
}

#[test]
fn r3_echoes_go_to_the_original_that_shares_the_most_secondary_spans() {
    let (per, hidden) = echoes_per_original(&[&["s1", "s2"], &["s1"]], &["s1", "s2"], 0);
    assert_eq!((per, hidden), (vec![1, 0], 1), "the better match wins");
    let (per, hidden) = echoes_per_original(&[&["s1"], &["s1"]], &["s1"], 0);
    assert_eq!((per, hidden), (vec![0, 0], 1), "a tie is not attributed");
    let (per, hidden) = echoes_per_original(&[&["s1"], &["s2"]], &["s2"], 0);
    assert_eq!((per, hidden), (vec![0, 1], 1), "only the sharing one");
    let (per, hidden) = echoes_per_original(&[&["s1"], &["s2"]], &["s3"], 0);
    assert_eq!(
        (per, hidden),
        (vec![0, 0], 1),
        "no shared span, two candidates"
    );
    let (per, hidden) = echoes_per_original(&[&[]], &[], 0);
    assert_eq!((per, hidden), (vec![1], 1), "a sole candidate takes it");
    let (per, hidden) = echoes_per_original(&[&[], &[]], &[], 0);
    assert_eq!(
        (per, hidden),
        (vec![0, 0], 1),
        "two candidates are ambiguous"
    );
}

#[test]
fn r3_a_crowded_bucket_of_originals_is_ambiguous_even_with_a_best_vote() {
    let mut originals: Vec<&[&str]> = vec![&["s1", "s2"]];
    for _ in 0..9 {
        originals.push(&["s1"]);
    }
    let (per, hidden) = echoes_per_original(&originals, &["s1", "s2"], 0);
    assert_eq!(per.iter().sum::<u64>(), 0, "{per:?}");
    assert_eq!(hidden, 1);
    let mut small: Vec<&[&str]> = vec![&["s1", "s2"]];
    for _ in 0..7 {
        small.push(&["s1"]);
    }
    let (per, hidden) = echoes_per_original(&small, &["s1", "s2"], 0);
    assert_eq!((per.iter().sum::<u64>(), hidden), (1, 1), "{per:?}");
}

#[test]
fn r3_r26_r27_a_tab_or_a_newline_alone_stops_an_edit_from_being_quoted() {
    if !DEFAULT_FEATURES {
        return;
    }
    let fx = load("remap", "f12_moved_value_clone_suggestion");
    for (text, words) in [
        ("a\tb", "3 characters"),
        ("a\nb", "3 characters"),
        ("ab", "`ab`"),
    ] {
        let mut mapped = remap_all(&fx);
        for d in mapped.iter_mut() {
            for c in &mut d.children {
                for s in c.primary.iter_mut().chain(c.secondary.iter_mut()) {
                    if let Some(g) = s.suggestion.as_mut() {
                        g.replacement = text.to_string();
                    }
                }
            }
        }
        let r = render_with(&fx, &mapped, &opts(Detail::Context));
        assert!(r.human.contains(words), "{text:?}\n{}", r.human);
        let flat = r.human.split_whitespace().collect::<Vec<_>>().join(" ");
        assert_eq!(
            flat.contains("the full text is in the JSON output"),
            words != "`ab`",
            "{text:?}\n{}",
            r.human
        );
    }
}

#[test]
fn r3_r24_a_title_with_one_long_word_is_cut_inside_the_word_not_at_the_first_space() {
    let long = "x".repeat(200);
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 4;
    let d = gen_diag(
        &s.program.rust,
        at,
        at + 1,
        None,
        "error",
        None,
        &format!("abcdefghij {long}"),
    );
    let r = s.render(vec![d], &opts(Detail::Summary));
    let first = r.human.lines().next().unwrap();
    assert!(first.starts_with("error: abcdefghij xxxxxx"), "{first}");
    assert!(first.contains("..."), "{first}");
}

#[test]
fn r3_r33_r36_json_snippet_text_is_cut_exactly_past_2000_characters_around_the_mark() {
    let prefix = "fn f(x: i32) -> i32 { ".chars().count();
    let suffix = " }".chars().count();
    let wide_filler = ["a", "é", "日"];
    for filler in wide_filler {
        for (total, ann_at) in [
            (1999usize, 1900usize),
            (2000, 1990),
            (2001, 30),
            (2001, 1990),
            (2500, 100),
            (2500, 250),
            (2500, 2400),
            (3000, 1500),
            (9000, 4000),
        ] {
            let pad_before = ann_at - prefix;
            let pad_after = total - ann_at - 1 - suffix;
            let body = format!("{}Q{}", filler.repeat(pad_before), filler.repeat(pad_after));
            let s = synth(&body, false);
            let at = s.body_at + body.find('Q').unwrap();
            let d: RustcDiagnostic = serde_json::from_value(json!({
                "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
                "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 1, "is_primary": true, "label": "here"}],
                "children": [], "rendered": null
            }))
            .unwrap();
            let mapped = synth_map(&s, &[d]);
            let fx = synth_fx(&s);
            let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
            let report = Report::new(&ctx, &mapped);
            let j = report.json_value(&opts(Detail::Snippet));
            let line = &j["diagnostics"][0]["snippet"][0];
            let source_line = fx.src.lines().next().unwrap();
            assert_eq!(source_line.chars().count(), total, "{filler} {total}");
            let col = line["annotations"][0]["start_column"].as_u64().unwrap() as usize;
            assert_eq!(col, ann_at + 1, "{filler} {total} {ann_at}");
            if total <= 2000 {
                assert_eq!(line["text"], source_line, "{filler} {total}");
                assert!(line.get("text_start_column").is_none(), "{filler} {total}");
            } else {
                let from = (col - 1).saturating_sub(200).min(total - 2000);
                assert_eq!(
                    line["text_start_column"],
                    from + 1,
                    "{filler} {total} {ann_at}"
                );
                assert_eq!(
                    line["text_end_column"],
                    from + 2001,
                    "{filler} {total} {ann_at}"
                );
                let want: String = source_line.chars().skip(from).take(2000).collect();
                assert_eq!(line["text"], want.as_str(), "{filler} {total} {ann_at}");
            }
        }
    }
}

#[test]
fn r3_r38_at_most_three_hidden_annotations_get_a_row_and_the_rest_are_counted() {
    let mut body = String::new();
    for i in 0..6 {
        body.push_str(&format!("let s{i} = {i}; "));
    }
    body.push_str(&"let filler = 0; ".repeat(40));
    body.push_str("let q: u8 = Q; 0");
    let s = synth(&body, false);
    for (k, rows, more) in [(1usize, 1usize, 0usize), (3, 3, 0), (4, 3, 1), (6, 3, 3)] {
        let mut spans = vec![json!({
            "file_name": "gen.rs",
            "byte_start": s.body_at + body.find('Q').unwrap(),
            "byte_end": s.body_at + body.find('Q').unwrap() + 1,
            "is_primary": true, "label": "primary here"
        })];
        for i in 0..k {
            let name = format!("s{i} = {i}");
            let at = s.body_at + body.find(&name).unwrap();
            spans.push(json!({
                "file_name": "gen.rs", "byte_start": at, "byte_end": at + name.len(),
                "is_primary": false, "label": format!("far {i}")
            }));
        }
        let d: RustcDiagnostic = serde_json::from_value(json!({
            "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
            "spans": spans, "children": [], "rendered": null
        }))
        .unwrap();
        let r = s.render(vec![d], &opts(Detail::Snippet).with_width(60));
        let also = r
            .human
            .lines()
            .filter(|l| l.contains("= also: at column"))
            .count();
        assert_eq!(also, rows, "{k}\n{}", r.human);
        let counted = r.human.lines().find(|l| l.contains("more out of view"));
        match more {
            0 => assert!(counted.is_none(), "{k}\n{}", r.human),
            n => assert!(
                counted.is_some_and(|l| l.contains(&format!("and {n} more out of view"))),
                "{k}\n{}",
                r.human
            ),
        }
    }
}

#[test]
fn r3_n32_a_secondary_joins_the_window_only_while_both_marks_fit_with_room_to_spare() {
    let width = 80usize;
    let mut results = Vec::new();
    for gap in 60usize..=76 {
        let body = format!("{}{}{}", "A", "a".repeat(gap - 1), "B") + &"c".repeat(150);
        let s = synth(&body, false);
        let first = s.body_at + body.find('A').unwrap();
        let second = s.body_at + body.find('B').unwrap();
        let d: RustcDiagnostic = serde_json::from_value(json!({
            "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
            "spans": [
                {"file_name": "gen.rs", "byte_start": second, "byte_end": second + 1, "is_primary": true, "label": "primary"},
                {"file_name": "gen.rs", "byte_start": first, "byte_end": first + 1, "is_primary": false, "label": "other"}
            ],
            "children": [], "rendered": null
        }))
        .unwrap();
        let r = s.render(vec![d], &opts(Detail::Snippet).with_width(width));
        let listed = r.human.contains("= also: at column");
        let drawn = r
            .human
            .lines()
            .any(|l| l.trim_start().starts_with("| ") && l.contains('-'));
        assert!(listed != drawn, "{gap}\n{}", r.human);
        results.push((gap + 1, drawn));
    }
    let fits = results.iter().filter(|(_, d)| *d).map(|(w, _)| *w).max();
    let not = results.iter().filter(|(_, d)| !*d).map(|(w, _)| *w).min();
    assert_eq!(
        (fits, not),
        (Some(70), Some(71)),
        "both marks fit together up to avail - 6 = 70 columns: {results:?}"
    );
}

#[test]
fn r3_r57_r59_bookkeeping_needs_the_right_level_and_a_bare_diagnostic() {
    use marigold_grammar::rustc_json::Level;
    let fx = load("remap", "f01_undefined_fn");
    let base = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let plain = Report::new(&ctx, &base).counts();
    let like = &base[0];
    let mut with_primary = like.clone();
    with_primary.level = Level::Warning;
    with_primary.message = "3 warnings emitted".to_string();
    with_primary.code = None;
    with_primary.rendered = None;
    let mut located_abort = like.clone();
    located_abort.level = Level::Warning;
    located_abort.message = "aborting due to 2 previous errors".to_string();
    located_abort.code = None;
    located_abort.rendered = None;
    let mut located_error = like.clone();
    located_error.message = "aborting due to 2 previous errors".to_string();
    located_error.code = None;
    located_error.rendered = None;
    let mut all = base.clone();
    all.push(located_error);
    let c = Report::new(&ctx, &all).counts();
    assert_eq!(
        (c.errors, c.meta),
        (plain.errors + 1, plain.meta),
        "a located error is never bookkeeping: {c:?}"
    );
    for (name, extra, other) in [
        ("a located warning that says emitted", with_primary, 1usize),
        ("a located warning that says aborting", located_abort, 1),
        (
            "a bare note that says aborting",
            bookkeeping(Level::Note, "aborting due to 2 previous errors", like),
            1,
        ),
        (
            "a bare help that says emitted",
            bookkeeping(Level::Help, "1 warning emitted", like),
            1,
        ),
    ] {
        let mut all = base.clone();
        all.push(extra);
        let c = Report::new(&ctx, &all).counts();
        assert_eq!(c.meta, plain.meta, "{name}: {c:?}");
        assert_eq!(
            c.warnings + c.other,
            plain.warnings + plain.other + other,
            "{name}: {c:?}"
        );
    }
}

fn call_end(text: &str, start: usize) -> usize {
    let mut depth = 0usize;
    for (i, c) in text[start..].char_indices() {
        match c {
            '(' => depth += 1,
            ')' => {
                depth -= 1;
                if depth == 0 {
                    return start + i + 1;
                }
            }
            _ => {}
        }
    }
    panic!("unbalanced");
}

#[test]
fn r3_n50_one_cause_per_stream_variable_not_one_for_the_rule() {
    let src = "fn name(x: i32) -> String { x.to_string() }\nys = range(0, 3).map(name)\nzs = range(0, 3).map(name)\nys.return\nys.return\nzs.return\nzs.return";
    let program = marigold_generate(src).unwrap();
    let needle = "MultiConsumerStream::new(";
    let starts: Vec<usize> = program.rust.match_indices(needle).map(|(i, _)| i).collect();
    assert_eq!(starts.len(), 2, "{}", program.rust);
    let mut diags = Vec::new();
    for start in &starts {
        let from = program.rust[..*start].rfind("::marigold").unwrap_or(*start);
        let end = call_end(&program.rust, *start + needle.len() - 1);
        diags.push(
            serde_json::from_value::<RustcDiagnostic>(json!({
                "message": "the trait bound `String: std::marker::Copy` is not satisfied",
                "code": {"code": "E0277"}, "level": "error",
                "spans": [{"file_name": "gen.rs", "byte_start": from, "byte_end": end, "is_primary": true,
                           "label": "the trait `std::marker::Copy` is not implemented for `String`"}],
                "children": [], "rendered": null
            }))
            .unwrap(),
        );
    }
    let is_gen = |f: &str| f == "gen.rs";
    let remapper = Remapper::new(&program, src, &is_gen);
    let mapped: Vec<MappedDiagnostic> = diags.iter().map(|d| remapper.remap(d)).collect();
    let ctx = ReportContext::new(src, NAME, &program, "");
    let report = Report::new(&ctx, &mapped);
    let j = report.json_value(&opts(Detail::Context).with_limit(5));
    let titles: Vec<&str> = j["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .map(|d| d["title"].as_str().unwrap())
        .collect();
    assert_eq!(
        titles,
        [
            "items of stream variable `ys` are not Copy: `String`",
            "items of stream variable `zs` are not Copy: `String`"
        ],
        "{}",
        report.render_human(&opts(Detail::Context))
    );
    assert!(
        j["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .all(|d| d["same_cause_as"].is_null()),
        "different variables are different causes"
    );
}

#[test]
fn r3_r19_a_tilde_that_is_only_in_a_child_note_still_gets_the_legend() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 12;
    let stage = s.program.rust.find(".map(").unwrap();
    let d: RustcDiagnostic = serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 3, "is_primary": true, "label": "here"}],
        "children": [{"message": "see the stage", "level": "note", "code": null,
            "spans": [{"file_name": "gen.rs", "byte_start": stage, "byte_end": stage + 5, "is_primary": true, "label": null}],
            "children": []}],
        "rendered": null
    }))
    .unwrap();
    let mapped = synth_map(&s, &[d]);
    let snippet = render_with(&synth_fx(&s), &mapped, &opts(Detail::Snippet));
    assert!(
        !snippet.human.contains('~'),
        "no approximate mark above the context level\n{}",
        snippet.human
    );
    let context = render_with(
        &synth_fx(&s),
        &mapped,
        &opts(Detail::Context).with_width(120),
    );
    assert!(
        context.human.contains("~)"),
        "the child note is approximate\n{}",
        context.human
    );
    assert!(
        context
            .human
            .lines()
            .any(|l| l.starts_with("~ marks an approximate position")),
        "{}",
        context.human
    );
}

fn set_replacement(mapped: &mut [MappedDiagnostic], text: &str) {
    let mut n = 0;
    for d in mapped.iter_mut() {
        for c in &mut d.children {
            for s in c.primary.iter_mut().chain(c.secondary.iter_mut()) {
                if let Some(g) = s.suggestion.as_mut() {
                    g.replacement = text.to_string();
                    n += 1;
                }
            }
        }
    }
    assert!(n > 0);
}

#[test]
fn r3_r25_r28_an_edit_is_quoted_up_to_forty_columns_and_counted_beyond() {
    if !DEFAULT_FEATURES {
        return;
    }
    let fx = load("remap", "f12_moved_value_clone_suggestion");
    let flat = |mapped: &[MappedDiagnostic]| {
        let r = render_with(&fx, mapped, &opts(Detail::Context).with_width(200));
        r.human.split_whitespace().collect::<Vec<_>>().join(" ")
    };
    for (text, expect) in [
        ("x".repeat(40), format!("`{}`", "x".repeat(40))),
        ("x".repeat(41), "41 characters".to_string()),
        ("日".repeat(20), format!("`{}`", "日".repeat(20))),
        ("日".repeat(21), "21 characters".to_string()),
        ("\u{7}".to_string(), "1 character".to_string()),
    ] {
        let mut mapped = remap_all(&fx);
        set_replacement(&mut mapped, &text);
        let human = flat(&mapped);
        assert!(human.contains(&expect), "{text:?}\n{human}");
        assert!(!human.contains(" 1 characters"), "{human}");
    }
}

#[test]
fn r3_r31_a_quoted_type_is_kept_up_to_120_bytes() {
    for (len, quoted) in [(120usize, true), (121, false)] {
        let ty = "T".repeat(len);
        let fx = fx_with_diags("report", "n06_copy_item_type", |raw| {
            raw.replace(
                "String: std::marker::Copy",
                &format!("{ty}: std::marker::Copy"),
            )
        });
        let mapped = remap_all(&fx);
        let r = render_with(&fx, &mapped, &opts(Detail::Snippet).with_width(200));
        let title = r.json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .find(|d| d["explanation"]["rule"] == "stream-variable-item-not-copy")
            .map(|d| d["title"].as_str().unwrap().to_string())
            .unwrap_or_else(|| panic!("{}", r.human));
        assert_eq!(title.contains(&ty), quoted, "{len}: {title}");
    }
}

#[test]
fn r3_r37_n58_children_belong_to_the_context_level_and_unmapped_labels_are_capped_at_four() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 12;
    let spans: Vec<Value> = (0..7)
        .map(|i| json!({"file_name": "lib.rs", "byte_start": 0, "byte_end": 1, "is_primary": i == 0, "label": format!("type {i}")}))
        .collect();
    let d: RustcDiagnostic = serde_json::from_value(json!({
        "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
        "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 3, "is_primary": true, "label": "here"}],
        "children": [{"message": "these types implement it", "level": "help", "code": null, "spans": spans, "children": []}],
        "rendered": null
    }))
    .unwrap();
    let mapped = synth_map(&s, &[d]);
    let snippet = render_with(
        &synth_fx(&s),
        &mapped,
        &opts(Detail::Snippet).with_width(200),
    );
    assert!(!snippet.human.contains("these types"), "{}", snippet.human);
    assert!(
        !snippet.human.contains("= generated Rust"),
        "{}",
        snippet.human
    );
    let context = render_with(
        &synth_fx(&s),
        &mapped,
        &opts(Detail::Context).with_width(200),
    );
    let flat = context
        .human
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ");
    assert!(
        flat.contains("these types implement it: type 0; type 1; type 2; type 3 (and 3 more)"),
        "{}",
        context.human
    );
}

fn json_diag<'a>(j: &'a Value, id: &str) -> &'a Value {
    j["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .find(|d| d["id"] == id)
        .unwrap_or_else(|| panic!("no {id} in {j:#}"))
}

#[test]
fn r4_a1_only_with_show_noise_shows_the_echoes_of_the_selected_diagnostics_and_names_their_original(
) {
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let both = render_with(
        &fx,
        &mapped,
        &opts(Detail::Snippet)
            .with_only(["d1"])
            .with_show_noise(true),
    );
    assert_eq!(expanded_ids(&both.human), ["d1", "d2"], "{}", both.human);
    assert!(
        both.human
            .contains("= note: repeat of d1 (the same error reported inside generated code)"),
        "{}",
        both.human
    );
    assert!(!both.human.contains("also reported"), "{}", both.human);
    assert!(!both.human.contains("hidden;"), "{}", both.human);
    assert!(!both.human.contains("see --show-noise"), "{}", both.human);
    assert!(both.human.contains("2 errors shown"), "{}", both.human);
    assert_eq!(both.json["hidden"], json!([]));
    assert_eq!(both.json["counts"]["shown"], 2);
    assert_eq!(json_diag(&both.json, "d2")["echo_of"], "d1");
    assert_eq!(json_diag(&both.json, "d1")["echo_of"], Value::Null);
    assert_eq!(json_diag(&both.json, "d1")["echoes"], 1);
    let only = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d1"]));
    assert_eq!(expanded_ids(&only.human), ["d1"], "{}", only.human);
    assert!(
        only.human.contains(
            "= note: also reported 1 time inside generated code (hidden; use --show-noise)"
        ),
        "{}",
        only.human
    );
    let d2 = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d2"]));
    assert!(d2.human.contains("= note: repeat of d1"), "{}", d2.human);
    let all = render_with(&fx, &mapped, &opts(Detail::Snippet).with_show_noise(true));
    assert_eq!(expanded_ids(&all.human), ["d1", "d2"], "{}", all.human);
    assert!(
        all.human
            .contains("  | ^^^^^^^^^^^^^^^^^^^^^^^^^^ found signature defined here\n"),
        "a location taken from a related span is drawn as the main mark\n{}",
        all.human
    );
    assert_eq!(
        all.human.matches("repeat of d1").count(),
        1,
        "{}",
        all.human
    );
    assert!(!all.human.contains("also reported"), "{}", all.human);
    let summary = render_with(
        &fx,
        &mapped,
        &opts(Detail::Summary)
            .with_only(["d1"])
            .with_show_noise(true),
    );
    assert_eq!(summary.json["counts"]["shown"], 2);
    let twice = render_with(
        &fx,
        &mapped,
        &opts(Detail::Snippet)
            .with_only(["d1", "d2"])
            .with_show_noise(true),
    );
    assert_eq!(expanded_ids(&twice.human), ["d1", "d2"], "{}", twice.human);
    assert_eq!(twice.json["counts"]["shown"], 2);
    let other = render_with(
        &fx,
        &mapped,
        &opts(Detail::Snippet)
            .with_only(["d2"])
            .with_show_noise(true),
    );
    assert_eq!(expanded_ids(&other.human), ["d2"], "{}", other.human);
}

#[test]
fn r4_a2_an_echo_that_cannot_be_attributed_names_no_original() {
    let (per, hidden) = echoes_per_original(&[&["s1"], &["s1"]], &["s1"], 0);
    assert_eq!((per, hidden), (vec![0, 0], 1));
    let body = "let s1 = 1; let v0 = 0; let v1 = 1; 0";
    let s = synth(body, false);
    let diags = vec![
        echo_diag(&s, (s.body_at + 16, s.body_at + 18), &["s1"], false),
        echo_diag(&s, (s.body_at + 28, s.body_at + 30), &["s1"], false),
        echo_diag(&s, (0, 1), &["s1"], true),
    ];
    let mapped = synth_map(&s, &diags);
    let r = render_with(
        &synth_fx(&s),
        &mapped,
        &opts(Detail::Snippet).with_show_noise(true).with_limit(10),
    );
    assert_eq!(expanded_ids(&r.human).len(), 3, "{}", r.human);
    assert!(!r.human.contains("repeat of"), "{}", r.human);
    for d in r.json["diagnostics"].as_array().unwrap() {
        assert_eq!(d["echo_of"], Value::Null, "{d}");
    }
}

#[test]
fn r4_b_unknown_ids_name_the_listed_range_and_count_the_hidden_ones_apart() {
    let para = |human: &str| -> String {
        human
            .split("\n\n")
            .next()
            .unwrap()
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ")
    };
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let r = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d9"]));
    assert_eq!(
        para(&r.human),
        "error: no diagnostic with id `d9` (ids run from d1 to d1; 1 more is hidden, see --show-noise)",
        "{}",
        r.human
    );
    let f3 = load("remap", "f03_type_error_in_fn_body");
    let m3 = remap_all(&f3);
    let r = render_with(&f3, &m3, &opts(Detail::Snippet).with_only(["d9"]));
    assert_eq!(
        para(&r.human),
        "error: no diagnostic with id `d9` (ids run from d1 to d1; 2 more are hidden, see --show-noise)",
        "{}",
        r.human
    );
    let noise: Vec<MappedDiagnostic> = m3.iter().skip(1).cloned().collect();
    let ctx = ReportContext::new(&f3.src, NAME, &f3.program, &f3.prefix);
    let report = Report::new(&ctx, &noise);
    let human = report.render_human(&opts(Detail::Snippet).with_only(["d9"]));
    assert!(
        para(&human).contains("(none is listed by default; 2 more are hidden, see --show-noise)"),
        "{human}"
    );
    for line in human.lines() {
        assert!(cols(line) <= 80, "{line:?}");
    }
}

#[test]
fn r4_c_a_hostile_unknown_id_is_neutralised_in_every_output() {
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    let id = "\u{1b}[31mX\u{202e}\u{e0041}\u{2028}\u{85}\u{7f}";
    for detail in Detail::ALL.iter().copied() {
        for color in [false, true] {
            let o = opts(detail).with_only([id, "d1"]).with_color(color);
            let r = render_with(&fx, &mapped, &o);
            let plain = strip_ansi(&r.human);
            let words = plain.split_whitespace().collect::<Vec<_>>().join(" ");
            assert!(
                words.contains(
                    "no diagnostic with id `\\u{1b}[31mX\\u{202e}\\u{e0041}\\u{2028}\\u{85}\\u{7f}`"
                ),
                "{detail:?}\n{plain}"
            );
            assert!(!plain.chars().any(hostile), "{detail:?}");
            assert_eq!(r.json["unknown_ids"], json!([id]));
            let text = report.json_string(&o);
            assert!(!text.chars().any(hostile), "{text}");
            let parsed: Value = serde_json::from_str(&text).unwrap();
            assert_eq!(parsed["unknown_ids"], json!([id]));
        }
    }
}

#[test]
fn r4_d_json_text_has_no_raw_invisible_character_and_round_trips_exactly() {
    let command = "marigold build \u{85}\u{2028}\u{202e}\u{7f}\u{1b}\u{61c}\u{e0041} f.mg";
    let s = synth("let b: u8 = \"y\u{202e}\u{2029}\u{9f}\"; b", false);
    let diag = s.at(
        "\"y\u{202e}\u{2029}\u{9f}\"",
        "",
        Some("l\u{2028}\u{7f}bl\u{85}"),
    );
    let mapped = synth_map(&s, &[diag]);
    let fx = synth_fx(&s);
    let ctx = ReportContext::new(&fx.src, NAME, &fx.program, &fx.prefix);
    let report = Report::new(&ctx, &mapped);
    for detail in Detail::ALL.iter().copied() {
        let o = opts(detail).with_command(command).with_limit(0);
        let text = report.json_string(&o);
        assert!(
            !text.chars().any(hostile),
            "{detail:?}: a raw invisible character in the JSON text"
        );
        let parsed: Value = serde_json::from_str(&text).unwrap();
        assert_eq!(parsed, report.json_value(&o), "{detail:?}");
        let mut hints = 0;
        let mut visit = |h: &Value| {
            let args: Vec<&str> = h["args"]
                .as_array()
                .unwrap()
                .iter()
                .map(|a| a.as_str().unwrap())
                .collect();
            assert_eq!(
                h["command"].as_str().unwrap(),
                format!("{command} {}", args.join(" ")),
                "{detail:?}"
            );
            hints += 1;
        };
        for h in parsed["disclosure"]["next"].as_array().unwrap() {
            visit(h);
        }
        for d in parsed["diagnostics"].as_array().unwrap() {
            for h in d["disclosure"]["next"].as_array().unwrap() {
                visit(h);
            }
        }
        assert!(hints > 0, "{detail:?}");
    }
    let o = opts(Detail::Context).with_command(command);
    let parsed: Value = serde_json::from_str(&report.json_string(&o)).unwrap();
    let label = parsed["diagnostics"][0]["snippet"][0]["annotations"][0]["label"]
        .as_str()
        .unwrap();
    assert_eq!(label, "l\u{2028}\u{7f}bl\u{85}");
}

#[test]
fn r4_e_every_class_of_invisible_character_is_escaped_in_the_human_output() {
    let escaped = [
        0x61Cu32, 0x206A, 0x206B, 0x206F, 0x2065, 0xFFF9, 0xFFFA, 0xFFFB, 0xAD, 0x180E, 0x600,
        0x8E2, 0x110BD, 0x1D173, 0xE000, 0xF8FF, 0xF0000, 0x10FFFD, 0x2060, 0x200B, 0xFEFF,
    ];
    for code in escaped {
        let c = char::from_u32(code).unwrap();
        let text = format!("\"{c}y{c}\"");
        let s = synth(&format!("let b: u8 = {text}; b"), false);
        let diag = s.at(&text, "", Some(&format!("lbl{c}")));
        let r = s.render(vec![diag], &opts(Detail::Raw).with_width(200));
        let escape = format!("\\u{{{code:x}}}");
        assert!(
            r.human.contains(&escape),
            "U+{code:X} is not escaped\n{}",
            r.human
        );
        assert!(!r.human.contains(c), "U+{code:X} is shown raw\n{}", r.human);
        let source_row = r.human.lines().find(|l| l.starts_with("1 | ")).unwrap();
        assert!(
            source_row.contains(&format!("{escape}y{escape}")),
            "{source_row}"
        );
        let marks = r.human.lines().nth(4).unwrap();
        assert!(marks.contains('^'), "{}", r.human);
    }
    for code in [0x200Cu32, 0x200D] {
        let c = char::from_u32(code).unwrap();
        let s = synth(&format!("let b: u8 = \"a{c}b\"; b"), false);
        let diag = s.at(&format!("\"a{c}b\""), "", Some("here"));
        let r = s.render(vec![diag], &opts(Detail::Snippet).with_width(200));
        assert!(r.human.contains(c), "U+{code:X} is a joiner and stays");
    }
}

#[test]
fn r4_f_a_long_message_wraps_around_escapes_never_through_them() {
    let whole = |line: &str| {
        let mut rest = line;
        while let Some(i) = rest.find("\\u{") {
            let tail = &rest[i + 3..];
            match tail.find('}') {
                Some(j) if j > 0 && j <= 8 && tail[..j].bytes().all(|b| b.is_ascii_hexdigit()) => {
                    rest = &tail[j + 1..];
                }
                _ => return false,
            }
        }
        true
    };
    let fx = load("remap", "f01_undefined_fn");
    let base = remap_all(&fx);
    let mut checked = 0;
    for lead in 0..24usize {
        for tags in ["\u{e0041}\u{e0042}\u{e0043}", "\u{10ffff}\u{1b}\u{e000}"] {
            let mut mapped = base.clone();
            mapped[0].message = format!("{}{tags}{tags}{tags} end", "a".repeat(lead));
            mapped[0].code = None;
            for width in [60usize, 61, 63, 67, 72, 80] {
                let r = render_with(&fx, &mapped, &opts(Detail::Context).with_width(width));
                for line in r.human.lines() {
                    assert!(whole(line), "{width}/{lead}: {line:?}\n{}", r.human);
                    checked += 1;
                }
            }
        }
    }
    assert!(checked > 1000, "{checked}");
}

#[test]
fn r4_g_the_tilde_legend_is_printed_when_any_expanded_block_drew_a_tilde() {
    let s = synth("x + 1", false);
    let rust = &s.program.rust;
    let at = rust.find(".map(").unwrap();
    let approx = gen_diag(
        rust,
        at,
        at + 5,
        Some("seg"),
        "error",
        Some("E0308"),
        "mismatched types",
    );
    let exact = gen_diag(
        rust,
        s.body_at,
        s.body_at + 1,
        Some("exact"),
        "warning",
        Some("unused"),
        "unused thing",
    );
    let mapped = synth_map(&s, &[approx, exact]);
    let fx = synth_fx(&s);
    let legend = "~ marks an approximate position";
    for width in [60usize, 80] {
        let o = opts(Detail::Snippet).with_width(width);
        let r = render_with(&fx, &mapped, &o);
        assert_eq!(expanded_ids(&r.human), ["d1", "d2"], "{}", r.human);
        assert!(
            r.human.lines().any(|l| l.starts_with(legend)),
            "{width}: an earlier expanded block drew a tilde\n{}",
            r.human
        );
        let at_tilde = r.human.find("~~").unwrap();
        let at_caret = r.human.rfind('^').unwrap();
        assert!(at_tilde < at_caret, "d1 is drawn before d2\n{}", r.human);
        let last = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d2"]));
        assert!(!last.human.contains(legend), "{}", last.human);
        let collapsed = render_with(&fx, &mapped, &opts(Detail::Snippet).with_limit(1));
        assert!(collapsed.human.contains(legend), "{}", collapsed.human);
    }
}

#[test]
fn r4_h_the_tilde_legend_is_wrapped_never_cut() {
    let fx = load("remap", "f02_second_stage_undefined");
    let mapped = remap_all(&fx);
    let wide = render_with(&fx, &mapped, &opts(Detail::Snippet).with_width(100)).human;
    let one = "~ marks an approximate position: the whole construct (~~: the whole expression)";
    assert!(wide.lines().any(|l| l == one), "{wide}");
    for width in [60usize, 64, 70, 79] {
        let r = render_with(&fx, &mapped, &opts(Detail::Snippet).with_width(width));
        let lines = lines_of(&r.human);
        let at = lines
            .iter()
            .position(|l| l.starts_with("~ marks"))
            .unwrap_or_else(|| panic!("{width}\n{}", r.human));
        let mut joined = lines[at].to_string();
        let mut next = at + 1;
        while next < lines.len()
            && (lines[next].starts_with("  (")
                || lines[next].starts_with("  ") && !lines[next].contains("more:"))
        {
            joined.push(' ');
            joined.push_str(lines[next].trim());
            next += 1;
        }
        assert_eq!(joined, one, "{width}\n{}", r.human);
        assert!(
            !r.human.contains("...") || !joined.contains("..."),
            "{width}"
        );
        assert!(lines[at..next].iter().all(|l| cols(l) <= width), "{width}");
    }
}

#[test]
fn r4_i_a_child_note_at_a_whole_expression_ends_in_two_tildes() {
    if !DEFAULT_FEATURES {
        return;
    }
    use marigold_grammar::remap::Precision;
    fn walk(d: &mut MappedDiagnostic, n: &mut usize) {
        for c in &mut d.children {
            for s in c.primary.iter_mut().chain(c.secondary.iter_mut()) {
                if s.precision == Precision::Segment {
                    s.precision = Precision::Expression;
                    *n += 1;
                }
            }
            walk(c, n);
        }
    }
    let fx = load("remap", "f12_moved_value_clone_suggestion");
    let mut mapped = remap_all(&fx);
    let mut n = 0;
    for d in mapped.iter_mut() {
        walk(d, &mut n);
    }
    assert!(n > 0);
    let r = render_with(
        &fx,
        &mapped,
        &opts(Detail::Context)
            .with_limit(10)
            .with_show_noise(true)
            .with_width(100),
    );
    assert!(
        r.human
            .lines()
            .any(|l| l.contains("(at prog.marigold:") && l.contains("~~)")),
        "{}",
        r.human
    );
}

#[test]
fn r4_j_an_internal_compiler_error_says_so_and_is_drawn_like_an_error() {
    use marigold_grammar::rustc_json::Level;
    let fx = load("report", "n02_map_wrong_param_type");
    let mut mapped = remap_all(&fx);
    mapped[0].level = Level::Ice;
    let plain = render_with(&fx, &mapped, &opts(Detail::Snippet)).human;
    assert!(
        plain.starts_with("internal compiler error[E0631]: type mismatch"),
        "{plain}"
    );
    let colour = render_with(&fx, &mapped, &opts(Detail::Snippet).with_color(true)).human;
    assert!(
        colour.starts_with("\x1b[1;31minternal compiler error[E0631]\x1b[0m: type mismatch"),
        "{colour:?}"
    );
    let summary = render_with(&fx, &mapped, &opts(Detail::Summary)).human;
    assert!(
        summary.starts_with("internal compiler error[E0631]"),
        "{summary}"
    );
}

#[test]
fn r4_k_byte_caps_cut_exactly_at_their_limits() {
    let fx = load("remap", "f01_undefined_fn");
    let mut mapped = remap_all(&fx);
    for (n, kept) in [
        (16 * 1024 - 1, 16 * 1024 - 1),
        (16 * 1024, 16 * 1024),
        (16 * 1024 + 1, 16 * 1024),
    ] {
        mapped[0].rendered = Some("r".repeat(n));
        let r = render_with(&fx, &mapped, &opts(Detail::Raw));
        let text = r.json["diagnostics"][0]["rendered"].as_str().unwrap();
        assert_eq!(text.len(), kept, "{n}");
    }
    mapped[0].rendered = None;
    mapped[0].code = None;
    for (n, truncated) in [(2047usize, false), (2048, false), (2049, true)] {
        mapped[0].message = "m".repeat(n);
        let r = render_with(&fx, &mapped, &opts(Detail::Context).with_width(100));
        assert_eq!(r.human.contains("[truncated]"), truncated, "{n}");
    }
    let mut mapped = remap_all(&fx);
    for (n, cut) in [(511usize, false), (512, false), (513, true)] {
        mapped[0].primary.as_mut().unwrap().label = Some("z".repeat(n));
        let r = render_with(&fx, &mapped, &opts(Detail::Snippet).with_width(100));
        assert_eq!(r.human.matches('z').count(), n.min(512), "{n}\n{}", r.human);
        assert_eq!(
            r.human.lines().any(|l| l.ends_with("zzz...")),
            cut,
            "{n}\n{}",
            r.human
        );
    }
}

#[test]
fn r4_l_a_title_is_capped_at_1024_bytes_before_it_is_shortened_to_the_line() {
    let fx = load("remap", "f01_undefined_fn");
    let mut mapped = remap_all(&fx);
    mapped[0].code = None;
    let words: Vec<String> = (0..400).map(|i| format!("{i:03}")).collect();
    mapped[0].message = words.join(" ");
    let r = render_with(&fx, &mapped, &opts(Detail::Snippet).with_width(MAX_WIDTH));
    let lines = lines_of(&r.human);
    let end = lines.iter().position(|l| l.starts_with(" --> ")).unwrap();
    assert_eq!(end, 3, "{}", r.human);
    let header = lines[..end]
        .iter()
        .map(|l| l.trim())
        .collect::<Vec<_>>()
        .join(" ");
    assert!(header.starts_with("error: 000 001 002"), "{header}");
    assert!(header.ends_with("254 255 ..."), "{header}");
    let j = &r.json["diagnostics"][0]["title"];
    assert_eq!(j.as_str().unwrap().len(), 1599);
}

#[test]
fn r4_m_echoes_are_attributed_by_the_secondary_spans_they_share_up_to_the_documented_caps() {
    type Sec<'a> = (&'a str, &'a str, usize);
    let run = |originals: &[Vec<Sec<'_>>], echo: &[Sec<'_>]| -> (Vec<u64>, u64) {
        let mut body = String::new();
        for i in 1..=24 {
            body.push_str(&format!("let k{i:02} = {i}; "));
        }
        for i in 0..originals.len() {
            body.push_str(&format!("let p{i:02} = 0; "));
        }
        body.push('0');
        let s = synth(&body, false);
        let find =
            |name: &str| s.body_at + s.src[s.src.find('{').unwrap() + 2..].find(name).unwrap();
        let spans = |primary: (usize, usize), secs: &[Sec<'_>]| {
            let mut v = vec![json!({
                "file_name": "gen.rs", "byte_start": primary.0, "byte_end": primary.1,
                "is_primary": true, "label": "p"
            })];
            for (name, label, len) in secs {
                let at = find(name);
                v.push(json!({
                    "file_name": "gen.rs", "byte_start": at, "byte_end": at + len,
                    "is_primary": false, "label": label
                }));
            }
            v
        };
        let mut diags: Vec<RustcDiagnostic> = Vec::new();
        for (i, secs) in originals.iter().enumerate() {
            let at = find(&format!("p{i:02}"));
            diags.push(
                serde_json::from_value(json!({
                    "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
                    "spans": spans((at, at + 3), secs), "children": [], "rendered": null
                }))
                .unwrap(),
            );
        }
        diags.push(
            serde_json::from_value(json!({
                "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
                "spans": spans((0, 1), echo), "children": [], "rendered": null
            }))
            .unwrap(),
        );
        let mapped = synth_map(&s, &diags);
        let r = render_with(
            &synth_fx(&s),
            &mapped,
            &opts(Detail::Context).with_limit(30),
        );
        let per: Vec<u64> = r.json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .map(|d| d["echoes"].as_u64().unwrap())
            .collect();
        (per, r.json["counts"]["hidden_echo"].as_u64().unwrap())
    };
    let names: Vec<String> = (1..=17).map(|i| format!("k{i:02}")).collect();
    let echo: Vec<Sec<'_>> = names.iter().map(|n| (n.as_str(), "l", 3)).collect();
    let (per, hidden) = run(&[vec![("k01", "l", 3)], vec![("k17", "l", 3)]], &echo);
    assert_eq!(
        (per, hidden),
        (vec![1, 0], 1),
        "only the first 16 secondaries of an echo count"
    );
    let (per, _) = run(&[vec![("k16", "l", 3)], vec![("k17", "l", 3)]], &echo);
    assert_eq!(per, vec![1, 0], "the 16th still counts, the 17th does not");
    let (per, _) = run(
        &[vec![("k01", "l", 3)], vec![("k02", "l", 3)]],
        &[("k01", "l", 3), ("k02", "l", 3)],
    );
    assert_eq!(per, vec![0, 0], "a tie is not attributed");
    let crowd = |n: usize| -> Vec<Vec<Sec<'static>>> {
        (0..n)
            .map(|i| {
                if i == 0 {
                    vec![("k01", "l", 3), ("k02", "l", 3)]
                } else {
                    vec![("k01", "l", 3)]
                }
            })
            .collect()
    };
    let echo2: Vec<Sec<'_>> = vec![("k01", "l", 3), ("k02", "l", 3)];
    let (per, _) = run(&crowd(8), &echo2);
    assert_eq!(per[0], 1, "eight originals fit a bucket: {per:?}");
    assert_eq!(per.iter().sum::<u64>(), 1);
    let (per, hidden) = run(&crowd(9), &echo2);
    assert_eq!(
        per.iter().sum::<u64>(),
        0,
        "nine originals are ambiguous: {per:?}"
    );
    assert_eq!(hidden, 1);
    let (per, _) = run(
        &[vec![("k01", "l", 3)], vec![("k02", "l", 3)]],
        &[("k01", "l", 3), ("k01", "l", 3), ("k02", "l", 3)],
    );
    assert_eq!(per, vec![0, 0], "a span listed twice votes once");
    let (per, _) = run(
        &[vec![("k01", "a", 3)], vec![("k01", "b", 3)]],
        &[("k01", "a", 3)],
    );
    assert_eq!(per, vec![1, 0], "the label is part of the key");
    let (per, _) = run(
        &[vec![("k01", "a", 3)], vec![("k01", "a", 4)]],
        &[("k01", "a", 3)],
    );
    assert_eq!(per, vec![1, 0], "the end of the range is part of the key");
}

#[test]
fn r4_n_rustcs_library_paths_lose_their_commit_hash_from_seven_hex_digits() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let name = |hash: &str| format!("/rustc/{hash}/library/core/src/option.rs");
    for (hash, shown) in [
        ("abcdef", false),
        ("abcdef1", true),
        ("0123456789abcdef0123456789abcdef01234567", true),
        ("abcdefg", false),
    ] {
        let d: RustcDiagnostic = serde_json::from_value(json!({
            "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
            "spans": [{"file_name": name(hash), "byte_start": 0, "byte_end": 1, "is_primary": true,
                       "label": "x", "line_start": 7, "column_start": 3}],
            "children": [], "rendered": null
        }))
        .unwrap();
        let mapped = synth_map(&s, &[d]);
        let r = render_with(
            &synth_fx(&s),
            &mapped,
            &opts(Detail::Context).with_width(200),
        );
        let text = r.human.replace('\n', " ");
        assert_eq!(
            text.contains("rustc:library/core/src/option.rs:7:3"),
            shown,
            "{hash}\n{}",
            r.human
        );
        assert_eq!(text.contains(&name(hash)), !shown, "{hash}\n{}", r.human);
    }
}

#[test]
fn r4_o_a_selection_lists_at_most_twenty_collapsed_diagnostics_after_the_expanded_ones() {
    let (fx, mapped) = many_errors(100);
    let ids: Vec<String> = (1..=100).map(|i| format!("d{i}")).collect();
    for width in [60usize, 80] {
        let r = render_with(
            &fx,
            &mapped,
            &opts(Detail::Snippet)
                .with_only(ids.clone())
                .with_width(width),
        );
        assert_eq!(r.json["counts"]["shown"], 70);
        assert_eq!(r.json["counts"]["omitted"], 30);
        assert_eq!(expanded_ids(&r.human).len(), 50, "{width}");
        assert_eq!(
            r.human
                .lines()
                .filter(|l| l.starts_with("error[") && l.contains(" --> "))
                .count(),
            20,
            "{width}"
        );
        assert!(
            r.human.contains("... and 30 more selected diagnostics"),
            "{}",
            r.human
        );
    }
}

#[test]
fn r4_p_a_rule_needs_the_name_to_be_what_the_span_covers() {
    use marigold_grammar::remap::Precision;
    let fx = load("remap", "f02_second_stage_undefined");
    let mut mapped = remap_all(&fx);
    let with = render_with(&fx, &mapped, &opts(Detail::Snippet));
    assert_eq!(
        with.json["diagnostics"][0]["explanation"]["rule"],
        "undefined-function"
    );
    assert_eq!(
        mapped[0].primary.as_ref().unwrap().precision,
        Precision::Segment
    );
    mapped[0].primary.as_mut().unwrap().precision = Precision::Exact;
    let without = render_with(&fx, &mapped, &opts(Detail::Snippet));
    assert_eq!(
        without.json["diagnostics"][0]["explanation"],
        Value::Null,
        "an exact span that is longer than the name is not that name"
    );
    assert!(
        without
            .human
            .starts_with("error[E0425]: cannot find function `also_missing` in this scope"),
        "{}",
        without.human
    );
}

#[test]
fn r4_q_an_edit_with_a_long_old_text_or_a_backtick_is_not_quoted() {
    let long = "x".repeat(50);
    let s = synth(&format!("let b: u8 = \"{long}\"; b"), false);
    let line = s.src.lines().next().unwrap();
    let col = line.find('"').unwrap() + 1;
    let render = |from: usize, to: usize, replacement: &str| {
        let mapped = synth_map(&s, &[with_edit(&s, from, to, replacement)]);
        render_with(
            &synth_fx(&s),
            &mapped,
            &opts(Detail::Context).with_width(200),
        )
        .human
    };
    let h = render(0, 52, "5");
    assert!(
        h.contains(&format!(
            "= edit: one edit: replace 52 characters at 1:{col} with `5` (the full text is in the JSON output)"
        )),
        "{h}"
    );
    let h = render(1, 4, "a`b");
    assert!(
        h.contains(&format!(
            "= edit: one edit: replace `xxx` at 1:{} with 3 characters (the full text is in the JSON output)",
            col + 1
        )),
        "{h}"
    );
    let h = render(1, 4, "ab");
    assert!(
        h.contains(&format!(
            "= edit: one edit: replace `xxx` at 1:{} with `ab`",
            col + 1
        )) && !h.contains("the full text"),
        "{h}"
    );
}

#[test]
fn r4_r_the_related_header_fits_a_narrow_line_whatever_the_name() {
    let fx = load("report", "n02_map_wrong_param_type");
    let mapped = remap_all(&fx);
    let names = [
        "prog.marigold".to_string(),
        "/home/user/verylongdir/x30/prog.marigold".to_string(),
        format!("/{}/prog.marigold", "d".repeat(70)),
        format!("{}/prog.marigold", "\u{1f680}".repeat(20)),
        "x".repeat(200),
    ];
    for name in &names {
        let ctx = ReportContext::new(&fx.src, name, &fx.program, &fx.prefix);
        let report = Report::new(&ctx, &mapped);
        for detail in [Detail::Summary, Detail::Snippet, Detail::Context] {
            for width in [60usize, 61, 70] {
                let o = opts(detail).with_width(width).with_only(["d1", "d2"]);
                let human = report.render_human(&o);
                for line in human.lines() {
                    assert!(
                        cols(line) <= width
                            || line.trim_start().starts_with("= more:")
                            || line.starts_with("more: "),
                        "{detail:?} {width} {name}: {line:?}\n{human}"
                    );
                }
                assert!(human.contains("(related"), "{human}");
            }
        }
    }
}

#[test]
fn r4_s_same_cause_and_echo_links_are_in_the_json_from_level_one_and_the_hints_say_so() {
    let fx = load("remap", "f06_mismatched_variable_types");
    let mapped = remap_all(&fx);
    let snippet = render_with(&fx, &mapped, &opts(Detail::Snippet).with_limit(5));
    let d2 = json_diag(&snippet.json, "d2");
    assert_eq!(d2["same_cause_as"], "d1");
    assert!(
        snippet.human.contains("same cause as d1"),
        "{}",
        snippet.human
    );
    assert_eq!(json_diag(&snippet.json, "d1")["same_cause_as"], Value::Null);
    let summary = render_with(&fx, &mapped, &opts(Detail::Summary).with_limit(5));
    let hints = summary.json["diagnostics"][0]["disclosure"]["next"]
        .as_array()
        .unwrap();
    let adds = |level: usize| -> Vec<String> {
        hints[level - 1]["adds"]
            .as_array()
            .unwrap()
            .iter()
            .map(|a| a.as_str().unwrap().to_string())
            .collect()
    };
    for key in ["same_cause_as", "echoes", "echo_of", "explanation"] {
        assert!(adds(1).contains(&key.to_string()), "{key}: {:?}", adds(1));
        assert!(!adds(2).contains(&key.to_string()), "{key}: {:?}", adds(2));
    }
    for level in [1usize, 2, 3] {
        for key in adds(level) {
            let expected = expected_diag_keys(level as u64);
            let previous = expected_diag_keys(level as u64 - 1);
            assert!(
                expected.contains(&key) && !previous.contains(&key),
                "level {level} claims to add {key:?}"
            );
        }
    }
}

#[test]
fn r4_t_the_module_docs_tell_the_caller_what_it_must_supply() {
    let text = source_of_module();
    let docs: String = text
        .lines()
        .take_while(|l| l.starts_with("//!") || l.is_empty())
        .map(|l| l.trim_start_matches("//!"))
        .collect::<Vec<_>>()
        .join(" ")
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ");
    for needle in [
        "# What the caller supplies",
        "--format json",
        "shell quoting",
        "absolute path",
        "normalise",
        "parse_messages",
        "exit code",
        "comma-separated",
        "--detail <name>",
        "set of rule ids is open",
        "`undefined-function`",
        "`undefined-stream-variable`",
        "`stage-function-argument-type`",
        "`stage-function-argument-count`",
        "`stage-function-return-type`",
        "`stream-variable-item-not-copy`",
        "`echo_of`",
        "`echoes`",
    ] {
        assert!(
            docs.contains(needle),
            "the module docs never say {needle:?}"
        );
    }
    let production = text.split("#[cfg(test)]\nmod tests").next().unwrap();
    let mut ids = 0;
    for line in production.lines() {
        if let Some(rest) = line.trim_start().strip_prefix("id: \"") {
            let id = rest.split('"').next().unwrap();
            assert!(
                docs.contains(&format!("`{id}`")),
                "rule id {id} is undocumented"
            );
            ids += 1;
        }
    }
    assert!(ids >= 6, "{ids}");
    let counts = production
        .split("pub fn counts(&self)")
        .next()
        .unwrap()
        .rsplit("/// ")
        .take(8)
        .collect::<Vec<_>>()
        .join("");
    assert!(
        counts.contains("parse_messages") || counts.contains("ParsedMessages"),
        "counts() must say that parse errors are not part of it: {counts}"
    );
    let command_doc = production
        .split("pub command: String")
        .next()
        .unwrap()
        .rsplit("/// ")
        .take(8)
        .collect::<Vec<_>>()
        .join("");
    assert!(
        command_doc.contains("--format json") && command_doc.contains("quot"),
        "RenderOptions::command must say what it has to hold: {command_doc}"
    );
    assert!(
        !docs.contains("JSON escapes them"),
        "that claim is wrong for json_value"
    );
}

#[test]
fn r4_u_combining_marks_of_every_script_take_no_column() {
    for (text, columns) in [
        ("\u{5E9}\u{5B8}\u{5C1}\u{5DC}\u{5D5}\u{5B9}\u{5DD}", 4usize),
        (
            "\u{645}\u{64E}\u{631}\u{652}\u{62D}\u{64E}\u{628}\u{64B}\u{627}",
            5,
        ),
        ("\u{E01}\u{E47}\u{E01}\u{E31}", 2),
        ("\u{928}\u{94D}\u{926}", 2),
        ("e\u{483}\u{591}\u{610}\u{65F}\u{93C}x", 2),
    ] {
        let s = synth(&format!("let b: u8 = \"{text}x\"; b"), false);
        let diag = s.at("x\"", "", Some("here"));
        let r = s.render(vec![diag], &opts(Detail::Snippet).with_width(200));
        let lines = lines_of(&r.human);
        let at = lines.iter().position(|l| l.starts_with("1 | ")).unwrap();
        let marks = lines[at + 1].trim_start().strip_prefix("| ").unwrap();
        let caret = marks.find('^').unwrap();
        let prefix = "fn f(x: i32) -> i32 { let b: u8 = \"".len();
        assert_eq!(caret, prefix + columns, "{text:?}\n{}", r.human);
    }
}

fn titles_at_level_zero(messages: &[String], width: usize) -> Vec<String> {
    let fx = load("remap", "f01_undefined_fn");
    let base = remap_all(&fx);
    let mapped: Vec<MappedDiagnostic> = messages
        .iter()
        .map(|m| {
            let mut d = base[0].clone();
            d.message = m.clone();
            d.code = None;
            d
        })
        .collect();
    let r = render_with(&fx, &mapped, &opts(Detail::Summary).with_width(width));
    lines_of(&r.human)
        .into_iter()
        .filter(|l| l.contains(" --> "))
        .map(|l| {
            let start = l.find(": ").unwrap() + 2;
            l[start..l.find(" --> ").unwrap()].to_string()
        })
        .collect()
}

#[test]
fn r4_v_titles_that_share_their_first_28_columns_keep_their_ends_and_others_their_starts() {
    let common = format!("{}abc", "abcdefg ".repeat(3));
    assert_eq!(common.len(), 27);
    let tail = " long long long long long tail";
    let at28 = titles_at_level_zero(
        &[format!("{common}X{tail}1"), format!("{common}Y{tail}2")],
        80,
    );
    for t in &at28 {
        assert!(t.ends_with("...") && !t.contains(" ... "), "{t}");
        assert!(t.starts_with(&common[..24]), "{t}");
    }
    assert_ne!(at28[0], at28[1]);
    let at29 = titles_at_level_zero(
        &[format!("{common}qX{tail}1"), format!("{common}qY{tail}2")],
        80,
    );
    for (t, last) in at29.iter().zip(["tail1", "tail2"]) {
        assert!(t.contains(" ... ") && t.ends_with(last), "{t}");
    }
    assert_ne!(at29[0], at29[1]);
}

#[test]
fn r4_w_a_help_lists_its_unmapped_labels_from_the_second_one_up_to_four() {
    let s = synth("let b: u8 = \"y\"; b", false);
    let at = s.body_at + 12;
    let render = |labels: usize| -> String {
        let spans: Vec<Value> = (0..labels)
            .map(|i| json!({"file_name": "lib.rs", "byte_start": 0, "byte_end": 1, "is_primary": i == 0, "label": format!("type {i}")}))
            .collect();
        let d: RustcDiagnostic = serde_json::from_value(json!({
            "message": "mismatched types", "code": {"code": "E0308"}, "level": "error",
            "spans": [{"file_name": "gen.rs", "byte_start": at, "byte_end": at + 3, "is_primary": true, "label": "here"}],
            "children": [{"message": "these types implement it", "level": "help", "code": null, "spans": spans, "children": []}],
            "rendered": null
        }))
        .unwrap();
        let mapped = synth_map(&s, &[d]);
        let r = render_with(
            &synth_fx(&s),
            &mapped,
            &opts(Detail::Context).with_width(200),
        );
        r.human.split_whitespace().collect::<Vec<_>>().join(" ")
    };
    assert!(!render(0).contains("implement it:"), "{}", render(0));
    assert!(!render(1).contains("implement it:"), "{}", render(1));
    assert!(
        render(2).contains("implement it: type 0; type 1 "),
        "{}",
        render(2)
    );
    assert!(
        render(4).contains("implement it: type 0; type 1; type 2; type 3 ")
            && !render(4).contains("(and"),
        "{}",
        render(4)
    );
    assert!(render(5).contains("type 3 (and 1 more)"), "{}", render(5));
}

#[test]
fn r4_x_an_echo_names_its_own_original_not_the_first_diagnostic() {
    let fx = load("report", "n05_two_stage_echoes");
    let mapped = remap_all(&fx);
    let r = render_with(
        &fx,
        &mapped,
        &opts(Detail::Snippet).with_show_noise(true).with_limit(20),
    );
    let pairs: Vec<(String, String)> = r.json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|d| {
            d["echo_of"]
                .as_str()
                .map(|o| (d["id"].as_str().unwrap().to_string(), o.to_string()))
        })
        .collect();
    assert_eq!(
        pairs,
        [
            ("d5".to_string(), "d1".to_string()),
            ("d6".to_string(), "d2".to_string())
        ]
    );
    let d6 = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d6"]));
    assert!(d6.human.contains("= note: repeat of d2 ("), "{}", d6.human);
    assert!(!d6.human.contains("repeat of d1"), "{}", d6.human);
}

fn echo_pairs(j: &Value) -> Vec<(String, String)> {
    j["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter_map(|d| {
            d["echo_of"]
                .as_str()
                .map(|o| (d["id"].as_str().unwrap().to_string(), o.to_string()))
        })
        .collect()
}

fn pair(a: &str, b: &str) -> (String, String) {
    (a.to_string(), b.to_string())
}

#[test]
fn r5_a_only_with_show_noise_shows_the_echoes_of_the_selected_originals_and_no_other_echo() {
    let fx = load("report", "n05_two_stage_echoes");
    let mapped = remap_all(&fx);
    let all = render_with(
        &fx,
        &mapped,
        &opts(Detail::Snippet).with_show_noise(true).with_limit(20),
    );
    assert_eq!(
        echo_pairs(&all.json),
        [pair("d5", "d1"), pair("d6", "d2")],
        "{}",
        all.human
    );
    for (only, echo, other) in [("d1", "d5", "d6"), ("d2", "d6", "d5")] {
        let r = render_with(
            &fx,
            &mapped,
            &opts(Detail::Snippet)
                .with_only([only])
                .with_show_noise(true),
        );
        assert_eq!(expanded_ids(&r.human), [only, echo], "{}", r.human);
        let ids: Vec<&str> = r.json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .map(|d| d["id"].as_str().unwrap())
            .collect();
        assert_eq!(ids, [only, echo], "{}", r.human);
        assert!(!r.human.contains(other), "{}", r.human);
    }
}

#[test]
fn r5_b_an_echo_names_its_original_whatever_the_order_of_rustcs_stream() {
    let fx = load("report", "n05_two_stage_echoes");
    let base = remap_all(&fx);
    let n = base.len();
    let mut orders: Vec<Vec<usize>> = vec![(0..n).rev().collect()];
    for k in 1..n {
        orders.push((0..n).map(|i| (i + k) % n).collect());
    }
    for order in orders {
        let mapped: Vec<MappedDiagnostic> = order.iter().map(|&i| base[i].clone()).collect();
        let r = render_with(
            &fx,
            &mapped,
            &opts(Detail::Snippet).with_show_noise(true).with_limit(20),
        );
        assert_eq!(
            echo_pairs(&r.json),
            [pair("d5", "d1"), pair("d6", "d2")],
            "{order:?}\n{}",
            r.human
        );
        let d6 = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d6"]));
        assert!(d6.human.contains("= note: repeat of d2 ("), "{order:?}");
        let d5 = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d5"]));
        assert!(d5.human.contains("= note: repeat of d1 ("), "{order:?}");
    }
}

#[test]
fn r5_c_an_echo_with_secondary_spans_of_its_own_is_not_claimed_by_a_lone_original() {
    let (per, hidden) = echoes_per_original(&[&["s1"]], &["s3"], 0);
    assert_eq!((per, hidden), (vec![0], 1), "the spans contradict");
    let (per, hidden) = echoes_per_original(&[&[]], &["s3"], 0);
    assert_eq!(
        (per, hidden),
        (vec![0], 1),
        "the echo has spans, the original none"
    );
    let (per, hidden) = echoes_per_original(&[&["s1"]], &["s1"], 0);
    assert_eq!((per, hidden), (vec![1], 1), "a shared span");
    let (per, hidden) = echoes_per_original(&[&["s1"]], &[], 0);
    assert_eq!((per, hidden), (vec![1], 1), "an echo without spans");
}

#[test]
fn r5_d_with_show_noise_no_id_is_called_hidden() {
    let fx = load("report", "n05_two_stage_echoes");
    let mapped = remap_all(&fx);
    let flat = |h: &str| h.split_whitespace().collect::<Vec<_>>().join(" ");
    let on = render_with(
        &fx,
        &mapped,
        &opts(Detail::Snippet)
            .with_only(["d9"])
            .with_show_noise(true),
    );
    let text = flat(&on.human);
    assert!(text.contains("(ids run from d1 to d6)"), "{}", on.human);
    assert!(!text.contains("hidden"), "{}", on.human);
    let off = render_with(&fx, &mapped, &opts(Detail::Snippet).with_only(["d9"]));
    assert!(
        flat(&off.human).contains("(ids run from d1 to d4; 2 more are hidden, see --show-noise)"),
        "{}",
        off.human
    );
}

#[test]
fn r5_e_a_hint_for_one_diagnostic_keeps_show_noise_when_the_run_had_it() {
    let fx = load("report", "n05_two_stage_echoes");
    let mapped = remap_all(&fx);
    for detail in [Detail::Summary, Detail::Snippet, Detail::Context] {
        let on = render_with(
            &fx,
            &mapped,
            &opts(detail).with_show_noise(true).with_command("cmd"),
        );
        let off = render_with(&fx, &mapped, &opts(detail).with_command("cmd"));
        let deeper = detail.deeper().unwrap();
        let want = format!(
            "more: cmd --only d1 --detail {} --show-noise",
            deeper.name()
        );
        assert!(on.human.contains(&want), "{detail:?}\n{}", on.human);
        let plain = format!("more: cmd --only d1 --detail {}", deeper.name());
        assert!(
            off.human
                .lines()
                .any(|l| l.contains(&plain) && !l.contains("--show-noise")),
            "{detail:?}\n{}",
            off.human
        );
        assert!(!off
            .human
            .contains("--only d1 --detail snippet --show-noise"));
        for (r, noise) in [(&on, true), (&off, false)] {
            for d in r.json["diagnostics"].as_array().unwrap() {
                for h in d["disclosure"]["next"].as_array().unwrap() {
                    let args: Vec<&str> = h["args"]
                        .as_array()
                        .unwrap()
                        .iter()
                        .map(|a| a.as_str().unwrap())
                        .collect();
                    assert_eq!(args.last() == Some(&"--show-noise"), noise, "{args:?}");
                    assert!(
                        h["command"].as_str().unwrap().ends_with(&args.join(" ")),
                        "{h}"
                    );
                }
            }
        }
    }
}
