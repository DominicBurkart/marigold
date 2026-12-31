#![allow(dead_code)]

use marigold_grammar::diagnostics::ByteRange;
use marigold_grammar::remap::{MappedDiagnostic, Remapper};
use marigold_grammar::rustc_json::{parse_messages, RustcDiagnostic};
use marigold_grammar::source_map::{GeneratedProgram, Segment, SegmentKind, SourceMap};
use serde_json::Value;
use std::path::{Path, PathBuf};

pub fn tests_root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests")
}

pub fn kind_of(s: &str) -> SegmentKind {
    match s {
        "struct" => SegmentKind::Struct,
        "enum" => SegmentKind::Enum,
        "function" => SegmentKind::Function,
        "stream_variable" => SegmentKind::StreamVariable,
        "stream_variable_runner" => SegmentKind::StreamVariableRunner,
        "returning_stream" => SegmentKind::ReturningStream,
        "non_returning_stream" => SegmentKind::NonReturningStream,
        "input_range" => SegmentKind::InputRange,
        "input_read_file" => SegmentKind::InputReadFile,
        "input_select_all" => SegmentKind::InputSelectAll,
        "input_variable" => SegmentKind::InputVariable,
        "select_all_branch" => SegmentKind::SelectAllBranch,
        "stream_map" => SegmentKind::StreamMap,
        "stream_filter" => SegmentKind::StreamFilter,
        "stream_filter_map" => SegmentKind::StreamFilterMap,
        "stream_permutations" => SegmentKind::StreamPermutations,
        "stream_permutations_with_replacement" => SegmentKind::StreamPermutationsWithReplacement,
        "stream_combinations" => SegmentKind::StreamCombinations,
        "stream_keep_first_n" => SegmentKind::StreamKeepFirstN,
        "stream_fold" => SegmentKind::StreamFold,
        "stream_ok" => SegmentKind::StreamOk,
        "stream_ok_or_panic" => SegmentKind::StreamOkOrPanic,
        "output_write_file" => SegmentKind::OutputWriteFile,
        "function_signature" => SegmentKind::FunctionSignature,
        "function_body" => SegmentKind::FunctionBody,
        "struct_field" => SegmentKind::StructField,
        "enum_variant" => SegmentKind::EnumVariant,
        other => panic!("unknown segment kind {other}"),
    }
}

pub struct Fx {
    pub name: String,
    pub src: String,
    pub program: GeneratedProgram,
    pub generated_file: String,
    pub prefix: String,
    pub diags: Vec<RustcDiagnostic>,
}

pub fn read(dir: &str, name: &str, file: &str) -> String {
    std::fs::read_to_string(
        tests_root()
            .join("fixtures")
            .join(dir)
            .join(name)
            .join(file),
    )
    .unwrap_or_else(|e| panic!("{dir}/{name}/{file}: {e}"))
}

pub fn load(dir: &str, name: &str) -> Fx {
    let layout: Value = serde_json::from_str(&read(dir, name, "layout.json")).unwrap();
    let map: Value = serde_json::from_str(&read(dir, name, "map.json")).unwrap();
    let range = |v: &Value| ByteRange {
        start: v["start"].as_u64().unwrap() as usize,
        end: v["end"].as_u64().unwrap() as usize,
    };
    let segments = map["segments"]
        .as_array()
        .unwrap()
        .iter()
        .map(|s| {
            Segment::new(
                range(&s["generated"]),
                range(&s["source"]),
                kind_of(s["kind"].as_str().unwrap()),
                s["expr_index"].as_u64().unwrap() as usize,
                s["name"].as_str().map(str::to_string),
            )
        })
        .collect();
    let parsed = parse_messages(&read(dir, name, "bare.jsonl"));
    assert!(parsed.errors.is_empty(), "{name}: {:?}", parsed.errors);
    Fx {
        name: name.to_string(),
        src: read(dir, name, "program.marigold"),
        program: GeneratedProgram::new(
            read(dir, name, "generated.rs.txt"),
            SourceMap::new(segments),
        ),
        generated_file: layout["generated_file"].as_str().unwrap().to_string(),
        prefix: layout["prefix"].as_str().unwrap().to_string(),
        diags: parsed.messages.into_iter().map(|m| m.diagnostic).collect(),
    }
}

pub fn remap_all(fx: &Fx) -> Vec<MappedDiagnostic> {
    let is_generated = |f: &str| f == fx.generated_file;
    let remapper = Remapper::new(&fx.program, &fx.src, &is_generated).with_prefix(&fx.prefix);
    fx.diags.iter().map(|d| remapper.remap(d)).collect()
}

pub fn width_of(c: char) -> usize {
    const TABLE: &[(u32, u32, usize)] = &[
        (0x0300, 0x036F, 0),
        (0x1AB0, 0x1AFF, 0),
        (0x1DC0, 0x1DFF, 0),
        (0x200C, 0x200D, 0),
        (0x20D0, 0x20FF, 0),
        (0xFE00, 0xFE0F, 0),
        (0xFE20, 0xFE2F, 0),
        (0x1100, 0x115F, 2),
        (0x2E80, 0x303E, 2),
        (0x3041, 0x33FF, 2),
        (0x3400, 0x4DBF, 2),
        (0x4E00, 0x9FFF, 2),
        (0xA000, 0xA4CF, 2),
        (0xAC00, 0xD7A3, 2),
        (0xF900, 0xFAFF, 2),
        (0xFE30, 0xFE6F, 2),
        (0xFF00, 0xFF60, 2),
        (0xFFE0, 0xFFE6, 2),
        (0x1F300, 0x1F64F, 2),
        (0x1F900, 0x1F9FF, 2),
        (0x20000, 0x3FFFD, 2),
        (0x231A, 0x231B, 2),
        (0x2329, 0x232A, 2),
        (0x23E9, 0x23EC, 2),
        (0x23F0, 0x23F0, 2),
        (0x23F3, 0x23F3, 2),
        (0x25FD, 0x25FE, 2),
        (0x2614, 0x2615, 2),
        (0x2648, 0x2653, 2),
        (0x267F, 0x267F, 2),
        (0x2693, 0x2693, 2),
        (0x26A1, 0x26A1, 2),
        (0x26AA, 0x26AB, 2),
        (0x26BD, 0x26BE, 2),
        (0x26C4, 0x26C5, 2),
        (0x26CE, 0x26CE, 2),
        (0x26D4, 0x26D4, 2),
        (0x26EA, 0x26EA, 2),
        (0x26F2, 0x26F3, 2),
        (0x26F5, 0x26F5, 2),
        (0x26FA, 0x26FA, 2),
        (0x26FD, 0x26FD, 2),
        (0x2705, 0x2705, 2),
        (0x270A, 0x270B, 2),
        (0x2728, 0x2728, 2),
        (0x274C, 0x274C, 2),
        (0x274E, 0x274E, 2),
        (0x2753, 0x2755, 2),
        (0x2757, 0x2757, 2),
        (0x2795, 0x2797, 2),
        (0x27B0, 0x27B0, 2),
        (0x27BF, 0x27BF, 2),
        (0x2B1B, 0x2B1C, 2),
        (0x2B50, 0x2B50, 2),
        (0x2B55, 0x2B55, 2),
        (0xA960, 0xA97C, 2),
        (0xFE10, 0xFE19, 2),
        (0x16FE0, 0x16FE4, 2),
        (0x16FF0, 0x16FF1, 2),
        (0x17000, 0x187F7, 2),
        (0x18800, 0x18CD5, 2),
        (0x18D00, 0x18D08, 2),
        (0x1AFF0, 0x1AFFE, 2),
        (0x1B000, 0x1B2FB, 2),
        (0x1F004, 0x1F004, 2),
        (0x1F0CF, 0x1F0CF, 2),
        (0x1F18E, 0x1F18E, 2),
        (0x1F191, 0x1F19A, 2),
        (0x1F200, 0x1F202, 2),
        (0x1F210, 0x1F23B, 2),
        (0x1F240, 0x1F248, 2),
        (0x1F250, 0x1F251, 2),
        (0x1F260, 0x1F265, 2),
        (0x1F680, 0x1F6C5, 2),
        (0x1F6CC, 0x1F6CC, 2),
        (0x1F6D0, 0x1F6D2, 2),
        (0x1F6D5, 0x1F6D7, 2),
        (0x1F6DC, 0x1F6DF, 2),
        (0x1F6EB, 0x1F6EC, 2),
        (0x1F6F4, 0x1F6FC, 2),
        (0x1F7E0, 0x1F7EB, 2),
        (0x1F7F0, 0x1F7F0, 2),
        (0x1FA70, 0x1FA7C, 2),
        (0x1FA80, 0x1FA88, 2),
        (0x1FA90, 0x1FABD, 2),
        (0x1FABF, 0x1FAC5, 2),
        (0x1FACE, 0x1FADB, 2),
        (0x1FAE0, 0x1FAE8, 2),
        (0x1FAF0, 0x1FAF8, 2),
    ];
    let cp = c as u32;
    TABLE
        .iter()
        .find(|(lo, hi, _)| *lo <= cp && cp <= *hi)
        .map_or(1, |t| t.2)
}

pub fn cols(s: &str) -> usize {
    s.chars().map(width_of).sum()
}

pub fn hostile(c: char) -> bool {
    let cp = c as u32;
    cp < 0x20 && c != '\n'
        || cp == 0x7f
        || (0x80..=0x9f).contains(&cp)
        || matches!(cp, 0x61c | 0x200b | 0x200e | 0x200f | 0x2028 | 0x2029 | 0x202a..=0x202e | 0x2060..=0x2064 | 0x2066..=0x206f | 0xfeff | 0xfff9..=0xfffb | 0xe0001 | 0xe0020..=0xe007f)
}

pub fn strip_ansi(s: &str) -> String {
    let mut out = String::new();
    let mut chars = s.chars().peekable();
    while let Some(c) = chars.next() {
        if c == '\x1b' && chars.peek() == Some(&'[') {
            chars.next();
            for d in chars.by_ref() {
                if d == 'm' {
                    break;
                }
            }
        } else {
            out.push(c);
        }
    }
    out
}

pub fn expected_display(line: &str) -> String {
    let mut out = String::new();
    for c in line.trim_end_matches('\r').chars() {
        if c == '\t' {
            out.push_str("    ");
        } else if hostile(c) {
            out.push_str(&format!("\\u{{{:x}}}", c as u32));
        } else {
            out.push(c);
        }
    }
    out
}

pub fn src_lines(src: &str) -> Vec<&str> {
    src.split('\n').collect()
}

pub fn slice_cols(text: &str, from: usize, to: usize) -> String {
    let mut out = String::new();
    let mut at = 0;
    let mut base_kept = from == 0;
    for c in text.chars() {
        let w = width_of(c);
        let keep = if w == 0 {
            base_kept && at <= to
        } else {
            let k = at >= from && at + w <= to;
            base_kept = k;
            k
        };
        if keep {
            out.push(c);
        }
        at += w;
    }
    out
}

fn is_sgr_ok(code: &str) -> bool {
    matches!(code, "0" | "1;31" | "1;33" | "1;34" | "1;36" | "1;32" | "2")
}

pub fn check_ansi(out: &str) -> Result<(), String> {
    let mut chars = out.char_indices().peekable();
    let mut open = false;
    while let Some((i, c)) = chars.next() {
        if c == '\n' {
            if open {
                return Err(format!("unclosed colour at byte {i}"));
            }
        } else if c == '\x1b' {
            if chars.peek().map(|p| p.1) != Some('[') {
                return Err(format!("bare ESC at {i}"));
            }
            chars.next();
            let mut code = String::new();
            loop {
                match chars.next() {
                    Some((_, 'm')) => break,
                    Some((_, d)) => code.push(d),
                    None => return Err("unterminated SGR".into()),
                }
            }
            if !is_sgr_ok(&code) {
                return Err(format!("SGR {code:?} not in the allowed set"));
            }
            if code == "0" {
                if !open {
                    return Err(format!("reset without open at {i}"));
                }
                open = false;
            } else {
                if open {
                    return Err(format!("nested SGR at {i}"));
                }
                open = true;
            }
        }
    }
    if open {
        return Err("colour left open at end".into());
    }
    Ok(())
}

pub struct Expect<'a> {
    pub src: &'a str,
    pub name: &'a str,
    pub width: usize,
    pub color: bool,
    pub command: &'a str,
}

pub fn basic(out: &str, e: &Expect<'_>) -> Result<String, String> {
    let plain = if e.color {
        check_ansi(out)?;
        strip_ansi(out)
    } else {
        if out.contains('\x1b') {
            return Err("ESC in colourless output".into());
        }
        out.to_string()
    };
    if !plain.is_empty() && !plain.ends_with('\n') {
        return Err("output does not end with a newline".into());
    }
    if plain.contains('\r') {
        return Err("carriage return in output".into());
    }
    if let Some(c) = plain.chars().find(|&c| hostile(c)) {
        return Err(format!("hostile character U+{:04X} in output", c as u32));
    }
    let mut in_raw = false;
    for line in plain.lines() {
        let t = line.trim_start();
        if t.starts_with("= rustc said") {
            in_raw = true;
        } else if t.starts_with("= ") {
            in_raw = false;
        }
        let exempt = t.starts_with("= more: ")
            || t.starts_with("more: ")
            || t.starts_with("... and ")
            || (in_raw && t.starts_with("| "));
        if !exempt && cols(line) > e.width {
            return Err(format!(
                "line of {} columns exceeds {}: {line:?}",
                cols(line),
                e.width
            ));
        }
    }
    Ok(plain)
}

pub fn cited(line: &str, name: &str) -> Option<(usize, usize)> {
    let at = line.find("--> ")? + 4;
    let after = &line[at..];
    let colon = after.find(':')?;
    let printed = &after[..colon];
    let same = printed == name
        || printed
            .strip_prefix("...")
            .is_some_and(|tail| name.ends_with(tail));
    if !same {
        return None;
    }
    let rest = after[colon..].strip_prefix(':')?;
    let l: String = rest.chars().take_while(|c| c.is_ascii_digit()).collect();
    let rest = rest[l.len()..].strip_prefix(':')?;
    let c: String = rest.chars().take_while(|c| c.is_ascii_digit()).collect();
    Some((l.parse().ok()?, c.parse().ok()?))
}

fn mark_runs(row: &str, expected: usize) -> Vec<(char, usize, usize)> {
    let body = match row.trim_start().strip_prefix("| ") {
        Some(b) => b,
        None => return Vec::new(),
    };
    let mut runs = Vec::new();
    let mut at = 0;
    let mut it = body.chars().peekable();
    while runs.len() < expected {
        match it.peek().copied() {
            Some(' ') => {
                it.next();
                at += 1;
            }
            Some(c) if matches!(c, '^' | '~' | '-') => {
                let from = at;
                while it.peek() == Some(&c) {
                    it.next();
                    at += 1;
                }
                runs.push((c, from, at));
            }
            _ => break,
        }
    }
    runs
}

pub fn display_width_of(line: &str) -> usize {
    expected_display_prefix(line, usize::MAX)
}

pub fn display_col(line: &str, char_col: usize) -> usize {
    expected_display_prefix(line, char_col - 1)
}

fn expected_display_prefix(line: &str, nchars: usize) -> usize {
    line.trim_end_matches('\r')
        .chars()
        .take(nchars)
        .map(|c| {
            if c == '\t' {
                4
            } else if hostile(c) {
                format!("\\u{{{:x}}}", c as u32).len()
            } else {
                width_of(c)
            }
        })
        .sum()
}

pub fn expected_cover(line: &str, start_col: usize, end_col: Option<usize>) -> String {
    let chars: Vec<char> = line.trim_end_matches('\r').chars().collect();
    let from = start_col - 1;
    let to = end_col.map_or(chars.len(), |e| e - 1).min(chars.len());
    let part: String = chars[from.min(chars.len())..to.max(from.min(chars.len()))]
        .iter()
        .collect();
    expected_display(&part)
}

pub fn check_pair(human: &str, json: &Value, e: &Expect<'_>) -> Result<(), String> {
    let plain = basic(human, e)?;
    check_json(json, e)?;
    let lines: Vec<&str> = plain.lines().collect();
    let src_lines = src_lines(e.src);
    let diags = json["diagnostics"].as_array().unwrap();
    let mut arrow_at: Vec<(usize, String)> = Vec::new();
    for (i, l) in lines.iter().enumerate() {
        if l.contains("--> ") && l.ends_with(']') {
            if let Some(open) = l.rfind(" [d") {
                let tag = &l[open + 2..l.len() - 1];
                let id = tag.split(' ').next().unwrap().to_string();
                arrow_at.push((i, id));
            }
        }
    }
    let ids_human: Vec<&str> = arrow_at.iter().map(|a| a.1.as_str()).collect();
    let ids_json: Vec<&str> = diags.iter().map(|d| d["id"].as_str().unwrap()).collect();
    if ids_human != ids_json {
        return Err(format!("human shows {ids_human:?}, JSON has {ids_json:?}"));
    }
    for (d, (at, id)) in diags.iter().zip(&arrow_at) {
        let line = lines[*at];
        let level = d["disclosure"]["level"].as_u64().unwrap();
        match d["location"].as_object() {
            Some(loc) => {
                let sl = loc["range"]["start_line"].as_u64().unwrap();
                let sc = loc["range"]["start_column"].as_u64().unwrap();
                let (l, c) =
                    cited(line, e.name).ok_or_else(|| format!("{id}: no location in {line:?}"))?;
                if (l as u64, c as u64) != (sl, sc) {
                    return Err(format!("{id}: human cites {l}:{c}, JSON {sl}:{sc}"));
                }
                let tilde = {
                    let at = line.find("--> ").unwrap() + 4 + e.name.len();
                    let rest = &line[at..];
                    let rest = rest
                        .trim_start_matches(':')
                        .trim_start_matches(|c: char| c.is_ascii_digit())
                        .trim_start_matches(':')
                        .trim_start_matches(|c: char| c.is_ascii_digit());
                    rest.chars().take_while(|c| *c == '~').count()
                };
                let seg = line.contains("(whole construct") || tilde == 1;
                let expr = line.contains("whole expression") || tilde == 2;
                let want = loc["precision"].as_str().unwrap();
                if seg != (want == "segment") || expr != (want == "expression") {
                    return Err(format!("{id}: precision {want} but line is {line:?}"));
                }
                let related = line[line.find("--> ").unwrap()..].contains("related");
                if related != (loc["role"] != "primary") {
                    return Err(format!("{id}: role {} but line is {line:?}", loc["role"]));
                }
            }
            None => {
                if !line.contains("(no source location:") && !line.contains("(no location)") {
                    return Err(format!("{id}: unmapped but line is {line:?}"));
                }
            }
        }
        if level >= 1 {
            check_block(&lines, *at, d, &src_lines)?;
        }
    }
    Ok(())
}

fn check_block(lines: &[&str], arrow: usize, d: &Value, src_lines: &[&str]) -> Result<(), String> {
    let id = d["id"].as_str().unwrap();
    let mut end = arrow + 1;
    while end < lines.len() && !lines[end].is_empty() {
        end += 1;
    }
    let block = &lines[arrow + 1..end];
    let mut json_lines: std::collections::BTreeMap<u64, Vec<&Value>> =
        std::collections::BTreeMap::new();
    for s in d["snippet"].as_array().unwrap() {
        json_lines.insert(
            s["line"].as_u64().unwrap(),
            s["annotations"].as_array().unwrap().iter().collect(),
        );
    }
    let mut seen: Vec<u64> = Vec::new();
    let mut i = 0;
    let mut in_generated = false;
    while i < block.len() {
        let t = block[i].trim_start();
        if t.starts_with("= generated Rust:") {
            in_generated = true;
        } else if t.starts_with("= ") {
            in_generated = false;
        }
        let digits: String = t.chars().take_while(|c| c.is_ascii_digit()).collect();
        if !in_generated && !digits.is_empty() && t[digits.len()..].starts_with(" | ") {
            let n: u64 = digits.parse().unwrap();
            if n == 0 || n as usize > src_lines.len() {
                return Err(format!("{id}: source row {n} does not exist"));
            }
            seen.push(n);
            let shown = &t[digits.len() + 3..];
            let want = expected_display(src_lines[n as usize - 1]);
            let core = shown.strip_prefix("...").unwrap_or(shown);
            let windowed_left = core.len() != shown.len();
            let core2 = core.strip_suffix("...").unwrap_or(core);
            let windowed = windowed_left || core2.len() != core.len();
            if !want.contains(core2) {
                return Err(format!("{id}: row {n} {shown:?} is not part of {want:?}"));
            }
            if !windowed && shown != want {
                return Err(format!("{id}: row {n} {shown:?} != {want:?}"));
            }
            let anns = json_lines.get(&n).cloned().unwrap_or_default();
            let mut j = i + 1;
            if !anns.is_empty() {
                let row = block
                    .get(j)
                    .copied()
                    .filter(|r| r.trim_start().starts_with("| "))
                    .ok_or_else(|| format!("{id}: no mark row under line {n}"))?;
                let text = src_lines[n as usize - 1];
                let mut expected: std::collections::BTreeSet<usize> =
                    std::collections::BTreeSet::new();
                for a in &anns {
                    let sc = a["start_column"].as_u64().unwrap() as usize;
                    let ec = a["end_column"].as_u64().unwrap() as usize;
                    let el = a["end_line"].as_u64().unwrap();
                    let from = display_col(text, sc);
                    let to = if el != n {
                        display_width_of(text.trim_end().trim_end_matches('\r'))
                    } else {
                        display_col(text, ec)
                    };
                    let to = to.max(from + 1);
                    expected.extend(from..to);
                }
                let marks_body = row.trim_start().strip_prefix("| ").unwrap();
                let lead = if windowed_left { 3 } else { 0 };
                let shown_cols = cols(core2);
                let mark_cols: std::collections::BTreeSet<usize> = {
                    let mut set = std::collections::BTreeSet::new();
                    let mut at = 0;
                    for c in marks_body.chars() {
                        if matches!(c, '^' | '~' | '-') {
                            set.insert(at);
                        }
                        at += 1;
                    }
                    set
                };
                let offsets: Vec<usize> = if windowed {
                    let total = cols(&want);
                    (0..=total.saturating_sub(shown_cols))
                        .filter(|o| slice_cols(&want, *o, *o + shown_cols) == core2)
                        .collect()
                } else {
                    vec![0]
                };
                let primary_cols: Vec<std::collections::BTreeSet<usize>> = anns
                    .iter()
                    .filter(|a| a["role"] == "primary")
                    .filter(|a| {
                        d["location"]
                            .as_object()
                            .filter(|l| l["role"] == "primary")
                            .is_none_or(|l| {
                                let r = &l["range"];
                                r["start_line"] == n
                                    && a["start_column"] == r["start_column"]
                                    && a["end_column"] == r["end_column"]
                            })
                    })
                    .map(|a| {
                        let sc = a["start_column"].as_u64().unwrap() as usize;
                        let ec = a["end_column"].as_u64().unwrap() as usize;
                        let el = a["end_line"].as_u64().unwrap();
                        let from = display_col(text, sc);
                        let to = if el != n {
                            display_width_of(text.trim_end().trim_end_matches('\r'))
                        } else {
                            display_col(text, ec)
                        };
                        (from..to.max(from + 1)).collect()
                    })
                    .collect();
                let ok = offsets.iter().any(|o| {
                    let primary_in_view = primary_cols
                        .iter()
                        .all(|cols| cols.iter().any(|c| *c >= *o && *c <= *o + shown_cols));
                    let want_marks: std::collections::BTreeSet<usize> = expected
                        .iter()
                        .filter(|c| {
                            **c >= *o
                                && (**c < *o + shown_cols
                                    || (**c == *o + shown_cols && *o + shown_cols == cols(&want)))
                        })
                        .map(|c| c - o + lead)
                        .collect();
                    let hi = want_marks.iter().max().map_or(0, |m| m + 1);
                    let got_in_region: std::collections::BTreeSet<usize> =
                        mark_cols.iter().copied().filter(|c| *c <= hi).collect();
                    primary_in_view && want_marks == got_in_region
                });
                if !ok {
                    return Err(format!("{id}: line {n}: marks {:?} do not match the annotation columns {:?} (row {row:?}, shown {shown:?}, windowed {windowed})", mark_cols, expected));
                }
                j += 1;
            }
            i = j;
            continue;
        }
        i += 1;
    }
    for n in json_lines.keys() {
        if !seen.contains(n) {
            return Err(format!(
                "{id}: JSON snippet line {n} is not shown in the block"
            ));
        }
    }
    if let Some(loc) = d["location"].as_object().filter(|l| l["role"] == "primary") {
        let r = &loc["range"];
        let line = r["start_line"].as_u64().unwrap();
        let tied = d["snippet"].as_array().unwrap().iter().any(|s| {
            s["line"] == line
                && s["annotations"].as_array().unwrap().iter().any(|a| {
                    a["role"] == "primary"
                        && a["start_column"] == r["start_column"]
                        && a["end_line"] == r["end_line"]
                        && a["end_column"] == r["end_column"]
                })
        });
        if !tied {
            return Err(format!(
                "{id}: no primary snippet annotation matches location.range {r}"
            ));
        }
    }
    Ok(())
}

pub fn check_json(v: &Value, e: &Expect<'_>) -> Result<(), String> {
    if keys(v) != JSON_TOP_KEYS {
        return Err(format!("top-level keys {:?}", keys(v)));
    }
    if v["version"] != 1 {
        return Err("version".into());
    }
    if keys(&v["counts"]) != JSON_COUNTS_KEYS {
        return Err(format!("counts keys {:?}", keys(&v["counts"])));
    }
    let level = v["detail"]["level"].as_u64().unwrap();
    let mut last = 0u64;
    let mut seen = std::collections::BTreeSet::new();
    for d in v["diagnostics"].as_array().unwrap() {
        let dl = d["disclosure"]["level"].as_u64().unwrap();
        if dl > level {
            return Err("diagnostic expanded deeper than requested".into());
        }
        let want = expected_diag_keys(dl);
        if keys(d) != want {
            return Err(format!(
                "diag keys at level {dl}: {:?} != {want:?}",
                keys(d)
            ));
        }
        let id = d["id"].as_str().unwrap();
        let n: u64 = id
            .strip_prefix('d')
            .and_then(|x| x.parse().ok())
            .ok_or("id shape")?;
        if !seen.insert(n) {
            return Err(format!("duplicate id {id}"));
        }
        if n <= last && last != 0 {
            return Err(format!("ids not ascending at {id}"));
        }
        last = n;
        if let Some(loc) = d["location"].as_object() {
            let r = &loc["range"];
            check_range(r, e.src)?;
        }
        for h in d["disclosure"]["next"].as_array().unwrap() {
            let args: Vec<&str> = h["args"]
                .as_array()
                .unwrap()
                .iter()
                .map(|a| a.as_str().unwrap())
                .collect();
            let cmd = format!("{} {}", e.command, args.join(" "));
            if h["command"] != cmd.as_str() {
                return Err(format!("hint command {:?} != {cmd:?}", h["command"]));
            }
            if args.len() != 4 || args[0] != "--only" || args[1] != id || args[2] != "--detail" {
                return Err(format!("hint args {args:?}"));
            }
            let want_detail = h["detail"].as_u64().unwrap();
            if want_detail <= dl
                || h["detail_name"]
                    != ["summary", "snippet", "context", "raw"][want_detail as usize]
                || args[3] != h["detail_name"].as_str().unwrap()
            {
                return Err(format!("hint level {want_detail} for a diagnostic at {dl}"));
            }
        }
        if dl < 3 && d["disclosure"]["next"].as_array().unwrap().len() as u64 != 3 - dl {
            return Err(format!("{id}: wrong number of hints at level {dl}"));
        }
        if dl == 3 && !d["disclosure"]["next"].as_array().unwrap().is_empty() {
            return Err("hints at the deepest level".into());
        }
        if dl >= 1 {
            for s in d["snippet"].as_array().unwrap() {
                let line = s["line"].as_u64().unwrap() as usize;
                let src = src_lines(e.src);
                if line == 0 || line > src.len() {
                    return Err(format!("{id}: snippet line {line} does not exist"));
                }
                let full = src[line - 1].trim_end_matches('\r');
                match (s.get("text_start_column"), s.get("text_end_column")) {
                    (None, None) => {
                        if s["text"] != full {
                            return Err(format!(
                                "{id}: snippet line {line} text does not match the source"
                            ));
                        }
                    }
                    (Some(from), Some(to)) => {
                        let (from, to) = (
                            from.as_u64().unwrap() as usize,
                            to.as_u64().unwrap() as usize,
                        );
                        let want: String = full.chars().skip(from - 1).take(to - from).collect();
                        if full.chars().count() <= 2000 || s["text"] != want.as_str() {
                            return Err(format!(
                                "{id}: snippet line {line}: a cut text must be the stated columns of a long line"
                            ));
                        }
                    }
                    _ => return Err(format!("{id}: snippet line {line}: half a column range")),
                }
                for a in s["annotations"].as_array().unwrap() {
                    let sc = a["start_column"].as_u64().unwrap();
                    let ec = a["end_column"].as_u64().unwrap();
                    let el = a["end_line"].as_u64().unwrap() as usize;
                    if sc == 0 || el < line || (el == line && ec < sc) {
                        return Err(format!("{id}: annotation {a}"));
                    }
                }
            }
        }
    }
    for h in v["disclosure"]["next"].as_array().unwrap() {
        let args: Vec<&str> = h["args"]
            .as_array()
            .unwrap()
            .iter()
            .map(|a| a.as_str().unwrap())
            .collect();
        if h["command"] != format!("{} {}", e.command, args.join(" ")).as_str() {
            return Err("top-level hint command".into());
        }
    }
    Ok(())
}

pub fn expected_diag_keys(level: u64) -> Vec<String> {
    let mut want: Vec<&str> = JSON_DIAG_L0.to_vec();
    if level >= 1 {
        want.extend_from_slice(JSON_DIAG_L1);
    }
    if level >= 2 {
        want.extend_from_slice(JSON_DIAG_L2);
    }
    if level >= 3 {
        want.extend_from_slice(JSON_DIAG_L3);
    }
    let mut w: Vec<String> = want.into_iter().map(str::to_string).collect();
    w.sort();
    w
}

pub fn check_range(r: &Value, src: &str) -> Result<(), String> {
    let start = r["start"].as_u64().unwrap() as usize;
    let end = r["end"].as_u64().unwrap() as usize;
    if start > end || end > src.len() || !src.is_char_boundary(start) || !src.is_char_boundary(end)
    {
        return Err(format!(
            "range {r} is not a char-aligned range of the source"
        ));
    }
    let pos = |off: usize| {
        let before = &src[..off];
        let line = before.matches('\n').count() + 1;
        let col = before.rsplit('\n').next().unwrap().chars().count() + 1;
        (line as u64, col as u64)
    };
    let (sl, sc) = pos(start);
    let (el, ec) = pos(end);
    if (sl, sc, el, ec)
        != (
            r["start_line"].as_u64().unwrap(),
            r["start_column"].as_u64().unwrap(),
            r["end_line"].as_u64().unwrap(),
            r["end_column"].as_u64().unwrap(),
        )
    {
        return Err(format!(
            "range {r} has positions {sl}:{sc}-{el}:{ec} by the independent count"
        ));
    }
    Ok(())
}

pub const JSON_TOP_KEYS: &[&str] = &[
    "counts",
    "detail",
    "diagnostics",
    "disclosure",
    "file",
    "hidden",
    "unknown_ids",
    "version",
];
pub const JSON_COUNTS_KEYS: &[&str] = &[
    "errors",
    "filtered",
    "hidden_echo",
    "hidden_noise",
    "meta",
    "omitted",
    "other",
    "shown",
    "warnings",
];
pub const JSON_DIAG_L0: &[&str] = &[
    "code",
    "disclosure",
    "id",
    "level",
    "location",
    "repeats",
    "rustc_message",
    "title",
    "unmapped",
];
pub const JSON_DIAG_L1: &[&str] = &["construct", "explanation", "snippet"];
pub const JSON_DIAG_L2: &[&str] = &[
    "echoes",
    "generated",
    "notes",
    "provenance",
    "related",
    "same_cause_as",
    "suggestions",
];
pub const JSON_DIAG_L3: &[&str] = &["rendered"];

pub fn keys(v: &Value) -> Vec<String> {
    let mut k: Vec<String> = v.as_object().unwrap().keys().cloned().collect();
    k.sort();
    k
}

pub fn options_from_command(
    command: &str,
    base: &str,
    like: &marigold_grammar::report::RenderOptions,
) -> Result<marigold_grammar::report::RenderOptions, String> {
    use marigold_grammar::report::{Detail, RenderOptions};
    let rest = command
        .strip_prefix(base)
        .ok_or_else(|| format!("{command:?} does not start with {base:?}"))?;
    let mut o = RenderOptions::default()
        .with_width(like.width)
        .with_color(like.color)
        .with_command(base);
    let mut tokens = rest.split_whitespace();
    while let Some(t) = tokens.next() {
        match t {
            "--only" => {
                let v = tokens.next().ok_or("--only needs ids")?;
                o = o.with_only(v.split(',').map(str::to_string).collect::<Vec<_>>());
            }
            "--detail" => {
                let v = tokens.next().ok_or("--detail needs a value")?;
                o = o.with_detail(Detail::parse(v).ok_or_else(|| format!("bad detail {v:?}"))?);
            }
            "--limit" => {
                let v = tokens.next().ok_or("--limit needs a value")?;
                o = o.with_limit(v.parse().map_err(|_| format!("bad limit {v:?}"))?);
            }
            "--show-noise" => o = o.with_show_noise(true),
            other => return Err(format!("unknown argument {other:?} in {command:?}")),
        }
    }
    Ok(o)
}

pub fn human_hints(human: &str) -> Vec<(String, String)> {
    let mut out = Vec::new();
    for line in human.lines() {
        let t = line.trim_start();
        let t = t.strip_prefix("= ").unwrap_or(t);
        if t.starts_with("... and ") {
            if let Some((_, cmd)) = t
                .split_once(" diagnostics: ")
                .or_else(|| t.split_once(" diagnostic: "))
            {
                out.push((cmd.to_string(), "list them all".to_string()));
            }
        } else if let Some(rest) = t.strip_prefix("more: ") {
            match rest.rfind("   (") {
                Some(i) => out.push((
                    rest[..i].to_string(),
                    rest[i + 4..].trim_end_matches(')').to_string(),
                )),
                None => out.push((rest.to_string(), String::new())),
            }
        }
    }
    out
}

pub fn expanded_ids(human: &str) -> Vec<String> {
    human
        .lines()
        .filter(|l| l.trim_start().starts_with("--> ") && l.ends_with(']'))
        .filter_map(|l| {
            let open = l.rfind(" [d")?;
            Some(l[open + 2..l.len() - 1].split(' ').next()?.to_string())
        })
        .collect()
}

pub fn approx_shown(plain: &str) -> bool {
    plain.lines().any(|l| {
        let t = l.trim_start();
        if let Some(body) = t.strip_prefix("| ") {
            let run: String = body
                .trim_start()
                .chars()
                .take_while(|c| matches!(c, '^' | '~' | '-'))
                .collect();
            return run.contains('~');
        }
        if t.contains(" --> ") && t.ends_with(']') {
            let at = t.find(" --> ").unwrap() + 5;
            let loc = t[at..].split(' ').next().unwrap_or("");
            return loc.ends_with('~');
        }
        t.split_whitespace()
            .any(|w| w.ends_with("~)") && w.contains(':'))
    })
}
