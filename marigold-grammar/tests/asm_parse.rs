use marigold_grammar::asm::{parse, AsmListing, Dialect, NoteKind, MAX_NOTES};
use proptest::prelude::*;
use serde_json::Value;
use std::path::{Path, PathBuf};

fn fixtures() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/asm")
}

fn fixture_names() -> Vec<String> {
    let mut names: Vec<String> = std::fs::read_dir(fixtures())
        .unwrap()
        .filter_map(|e| {
            let n = e.unwrap().file_name().into_string().unwrap();
            n.strip_suffix(".s").map(str::to_string)
        })
        .collect();
    names.sort();
    names
}

fn kind_name(kind: NoteKind) -> String {
    serde_json::to_value(kind)
        .unwrap()
        .as_str()
        .unwrap()
        .to_string()
}

fn loc_of(l: &marigold_grammar::asm::AsmLoc) -> Value {
    let mut flags = serde_json::Map::new();
    if !l.is_stmt {
        flags.insert("is_stmt".into(), Value::Bool(false));
    }
    if l.prologue_end {
        flags.insert("prologue_end".into(), Value::Bool(true));
    }
    if l.epilogue_begin {
        flags.insert("epilogue_begin".into(), Value::Bool(true));
    }
    if l.basic_block {
        flags.insert("basic_block".into(), Value::Bool(true));
    }
    if l.discriminator != 0 {
        flags.insert("discriminator".into(), l.discriminator.into());
    }
    if l.isa != 0 {
        flags.insert("isa".into(), l.isa.into());
    }
    serde_json::json!([l.file, l.line, l.column, Value::Object(flags)])
}

fn check_case(case: &Value) -> Result<(), String> {
    let name = case["name"].as_str().unwrap();
    let input = case["input"].as_str().unwrap();
    let listing = parse(input);
    let mut problems = Vec::new();

    let rows: Vec<Value> = listing
        .rows
        .iter()
        .map(|r| {
            serde_json::json!([
                r.text,
                r.symbol.map(|i| listing.symbols[i].name.clone()),
                r.loc.as_ref().map(loc_of),
            ])
        })
        .collect();
    if Value::Array(rows.clone()) != case["rows"] {
        problems.push(format!(
            "rows:\n  got  {}\n  want {}",
            Value::Array(rows),
            case["rows"]
        ));
    }

    let mut files = serde_json::Map::new();
    for f in &listing.files {
        files.insert(f.id.to_string(), serde_json::json!([f.path, f.md5]));
    }
    if Value::Object(files.clone()) != case["files"] {
        problems.push(format!(
            "files: got {} want {}",
            Value::Object(files),
            case["files"]
        ));
    }

    let want_symbols = case["symbols"].as_array().unwrap();
    if !want_symbols.is_empty() {
        let got: Vec<&str> = listing.symbols.iter().map(|s| s.name.as_str()).collect();
        let want: Vec<&str> = want_symbols.iter().map(|v| v.as_str().unwrap()).collect();
        if got != want {
            problems.push(format!("symbols: got {got:?} want {want:?}"));
        }
    }

    let stats = serde_json::to_value(&listing.stats).unwrap();
    for (k, v) in case["stats"].as_object().unwrap() {
        if &stats[k] != v {
            problems.push(format!("stats.{k}: got {} want {v}", stats[k]));
        }
    }

    if let Some(notes) = case.get("notes") {
        let got: Vec<String> = listing.notes.iter().map(|n| kind_name(n.kind)).collect();
        let want: Vec<String> = notes
            .as_array()
            .unwrap()
            .iter()
            .map(|v| v.as_str().unwrap().to_string())
            .collect();
        if got != want {
            problems.push(format!("notes: got {got:?} want {want:?}"));
        }
    }

    let dialect = serde_json::to_value(listing.dialect).unwrap();
    if dialect != case["dialect"] {
        problems.push(format!("dialect: got {dialect} want {}", case["dialect"]));
    }

    check_invariants(input, &listing, &mut problems);
    if problems.is_empty() {
        Ok(())
    } else {
        Err(format!("{name}: {}", problems.join("\n")))
    }
}

fn is_section_directive(line: &str) -> bool {
    let t = line.trim();
    [
        "section",
        "text",
        "data",
        "bss",
        "pushsection",
        "popsection",
        "previous",
        "subsection",
    ]
    .iter()
    .any(|d| {
        t.strip_prefix('.')
            .and_then(|r| r.strip_prefix(d))
            .is_some_and(|r| r.is_empty() || r.starts_with([' ', '\t']))
    })
}

fn check_invariants(input: &str, listing: &AsmListing<'_>, problems: &mut Vec<String>) {
    let lines: Vec<&str> = input.split('\n').collect();
    let mut previous = 0;
    let mut per_symbol = vec![0usize; listing.symbols.len()];
    for (i, row) in listing.rows.iter().enumerate() {
        if row.line <= previous || row.line > lines.len() {
            problems.push(format!(
                "row {i}: line {} not increasing/in range",
                row.line
            ));
            return;
        }
        previous = row.line;
        let text = lines[row.line - 1]
            .trim_end_matches('\r')
            .trim_matches([' ', '\t']);
        if !text.ends_with(row.text) || row.text.is_empty() || row.text.starts_with([' ', '\t']) {
            problems.push(format!(
                "row {i}: text {:?} is not the end of line {}: {:?}",
                row.text, row.line, text
            ));
        }
        if let Some(s) = row.symbol {
            per_symbol[s] += 1;
            if listing.symbols[s].line > row.line {
                problems.push(format!("row {i}: symbol defined after its row"));
            }
        }
        if let Some(loc) = &row.loc {
            if loc.directive_line >= row.line {
                problems.push(format!("row {i}: .loc line after row"));
                continue;
            }
            let Some(directive) = loc_text(lines[loc.directive_line - 1]) else {
                let directive = lines[loc.directive_line - 1].trim();
                problems.push(format!(
                    "row {i}: directive_line {} is {directive:?}",
                    loc.directive_line
                ));
                continue;
            };
            let _ = directive;
            let between = &lines[loc.directive_line..row.line - 1];
            if !between.iter().any(|l| is_section_directive(l)) {
                let last = (0..row.line - 1)
                    .rev()
                    .find(|&k| loc_text(lines[k]).is_some_and(ok_loc_line))
                    .map(|k| k + 1);
                if last != Some(loc.directive_line) {
                    problems.push(format!(
                        "row {i}: attributed to the .loc at line {} but the latest one in the same section is at {last:?}",
                        loc.directive_line
                    ));
                }
            }
        }
    }
    for (s, sym) in listing.symbols.iter().enumerate() {
        if sym.instructions != per_symbol[s] {
            problems.push(format!(
                "symbol {s}: instructions {} != rows {}",
                sym.instructions, per_symbol[s]
            ));
        }
    }
    let with_symbol: usize = per_symbol.iter().sum();
    if listing.stats.instructions != listing.rows.len() || with_symbol > listing.rows.len() {
        problems.push("stats.instructions disagrees with rows".to_string());
    }
    if listing.notes.len() > MAX_NOTES || listing.notes.len() > listing.stats.notes_total {
        problems.push("notes cap".to_string());
    }
    for pair in listing.files.windows(2) {
        if pair[0].id >= pair[1].id {
            problems.push("files not strictly ascending".to_string());
        }
    }
}

fn after_label(t: &str) -> Option<&str> {
    if let Some(body) = t.strip_prefix('"') {
        let bytes = body.as_bytes();
        let mut i = 0;
        while i < bytes.len() {
            match bytes[i] {
                b'\\' => i += 2,
                b'"' => return body[i + 1..].strip_prefix(':'),
                _ => i += 1,
            }
        }
        return None;
    }
    let end = t.find([' ', '\t', '"', ':'])?;
    (end > 0).then(|| t[end..].strip_prefix(':')).flatten()
}

fn loc_text(line: &str) -> Option<&str> {
    let mut t = line.trim_end_matches('\r').trim_matches([' ', '\t']);
    while !t.starts_with(['.', '#', '@', ';']) && !t.starts_with("//") {
        let Some(rest) = after_label(t) else { break };
        t = rest.trim_matches([' ', '\t']);
    }
    matches!(t.split([' ', '\t']).next(), Some(".loc" | ".cv_loc")).then_some(t)
}

fn ok_loc_line(t: &str) -> bool {
    let mut it = t.split_whitespace().skip(1);
    if t.starts_with(".cv_loc") {
        let _ = it.next();
    }
    let digits = |s: Option<&str>| {
        s.is_some_and(|s| {
            !s.is_empty() && s.bytes().all(|b| b.is_ascii_digit()) && s.parse::<u32>().is_ok()
        })
    };
    let (file, line) = (it.next(), it.next());
    if !(digits(file) && digits(line)) {
        return false;
    }
    match it.next() {
        Some(c) if c.bytes().all(|b| b.is_ascii_digit()) => digits(Some(c)),
        _ => true,
    }
}

#[test]
fn hand_written_adversarial_cases() {
    let text = std::fs::read_to_string(fixtures().join("adversarial.json")).unwrap();
    let cases: Vec<Value> = serde_json::from_str(&text).unwrap();
    assert!(cases.len() >= 60, "the table lost cases: {}", cases.len());
    let failures: Vec<String> = cases.iter().filter_map(|c| check_case(c).err()).collect();
    assert!(
        failures.is_empty(),
        "{} of {} cases failed:\n{}",
        failures.len(),
        cases.len(),
        failures.join("\n\n")
    );
}

fn canonical_row(r: &marigold_grammar::asm::AsmRow<'_>) -> String {
    let loc = match &r.loc {
        None => "null".to_string(),
        Some(l) => format!(
            "[{},{},{},{},{},{},{},{},{},{}]",
            l.file,
            l.line,
            l.column,
            u8::from(l.is_stmt),
            u8::from(l.prologue_end),
            u8::from(l.epilogue_begin),
            u8::from(l.basic_block),
            l.discriminator,
            l.isa,
            l.directive_line
        ),
    };
    format!("[{},{},{}]", r.line, r.symbol.map_or(-1, |s| s as i64), loc)
}

fn canonical_rows(listing: &AsmListing<'_>) -> String {
    let rows: Vec<String> = listing.rows.iter().map(canonical_row).collect();
    format!("[{}]", rows.join(","))
}

fn fnv64(bytes: &[u8]) -> u64 {
    let mut h: u64 = 0xcbf2_9ce4_8422_2325;
    for &b in bytes {
        h = (h ^ u64::from(b)).wrapping_mul(0x0100_0000_01b3);
    }
    h
}

#[test]
fn fixtures_agree_with_the_independent_python_parser() {
    let names = fixture_names();
    assert!(names.len() >= 25, "{} fixtures", names.len());
    let mut full = 0;
    for name in &names {
        let text = std::fs::read_to_string(fixtures().join(format!("{name}.s"))).unwrap();
        let oracle: Value = serde_json::from_str(
            &std::fs::read_to_string(fixtures().join(format!("oracle/{name}.json"))).unwrap(),
        )
        .unwrap();
        let listing = parse(&text);

        let files: Vec<Value> = listing
            .files
            .iter()
            .map(|f| serde_json::json!({"id": f.id, "dir": f.dir, "name": f.name, "path": f.path, "md5": f.md5}))
            .collect();
        assert_eq!(Value::Array(files), oracle["files"], "{name}: file table");
        let symbols: Vec<Value> = listing
            .symbols
            .iter()
            .map(|s| serde_json::json!([s.name, s.line]))
            .collect();
        assert_eq!(Value::Array(symbols), oracle["symbols"], "{name}: symbols");
        let stats = serde_json::to_value(&listing.stats).unwrap();
        for k in [
            "lines",
            "instructions",
            "locs",
            "bad_locs",
            "bad_files",
            "conflicting_files",
        ] {
            assert_eq!(stats[k], oracle["stats"][k], "{name}: stats.{k}");
        }
        assert_eq!(
            serde_json::to_value(listing.dialect).unwrap(),
            oracle["dialect"],
            "{name}: dialect"
        );

        let canon = canonical_rows(&listing);
        assert_eq!(
            listing.rows.len() as u64,
            oracle["rows_count"].as_u64().unwrap(),
            "{name}: row count"
        );
        if !oracle["rows"].is_null() {
            full += 1;
            let want = oracle["rows"].as_array().unwrap();
            for (i, (got, want)) in listing.rows.iter().zip(want).enumerate() {
                let g: Value = serde_json::from_str(&canonical_row(got)).unwrap();
                assert_eq!(&g, want, "{name}: row {i} (asm line {})", got.line);
            }
        }
        assert_eq!(
            format!("{:016x}", fnv64(canon.as_bytes())),
            oracle["rows_fnv64"].as_str().unwrap(),
            "{name}: row digest"
        );

        let mut problems = Vec::new();
        check_invariants(&text, &listing, &mut problems);
        assert!(problems.is_empty(), "{name}: {problems:?}");
        assert!(
            listing.notes.is_empty(),
            "{name}: real compiler output produced notes {:?}",
            listing.notes
        );
    }
    assert!(full >= 8, "only {full} fixtures have row-by-row oracles");
}

#[test]
fn every_dialect_and_architecture_is_present_and_nonempty() {
    let mut seen = std::collections::BTreeSet::new();
    for name in fixture_names() {
        let text = std::fs::read_to_string(fixtures().join(format!("{name}.s"))).unwrap();
        let listing = parse(&text);
        assert!(!listing.rows.is_empty(), "{name}");
        let arch = name.rsplit('.').next().unwrap().to_string();
        seen.insert((arch, listing.dialect == Dialect::CodeView));
    }
    for want in [
        "release",
        "debug",
        "aarch64",
        "armv7",
        "i686",
        "macho",
        "x86_64-pc-windows-gnu",
        "wasm32-unknown-unknown",
    ] {
        assert!(seen.iter().any(|(a, _)| a == want), "no fixture for {want}");
    }
    assert!(
        seen.contains(&("x86_64-pc-windows-msvc".to_string(), true)),
        "no CodeView fixture"
    );
}

fn arb_line() -> impl Strategy<Value = String> {
    let word = proptest::sample::select(vec![
        ".loc",
        ".file",
        ".cv_loc",
        ".cv_file",
        ".section",
        ".text",
        ".previous",
        ".pushsection",
        ".popsection",
        "md5",
        "0x",
        "source",
        "is_stmt",
        "prologue_end",
        "discriminator",
        "view",
        "isa",
        "\"",
        "\\",
        "\\3",
        ":",
        "#",
        "//",
        "@",
        ";",
        "=",
        "nop",
        "retq",
        "movq",
        "%fs:40",
        "f:",
        ".LBB0_1:",
        "L1:",
        "\"a b\":",
        "1",
        "0",
        "4294967295",
        "4294967296",
        "-1",
        "99999999999999999999",
        "x",
        "é",
        "日本",
        "\t",
        " ",
        "\r",
    ]);
    proptest::collection::vec(word, 0..8).prop_map(|w| w.join(" "))
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(512))]

    #[test]
    fn arbitrary_text_never_panics_and_keeps_the_invariants(text in "\\PC{0,400}") {
        let listing = parse(&text);
        let mut problems = Vec::new();
        check_invariants(&text, &listing, &mut problems);
        prop_assert!(problems.is_empty(), "{problems:?}");
    }

    #[test]
    fn arbitrary_bytes_never_panic(bytes in proptest::collection::vec(any::<u8>(), 0..600)) {
        let text = String::from_utf8_lossy(&bytes).into_owned();
        let listing = parse(&text);
        let mut problems = Vec::new();
        check_invariants(&text, &listing, &mut problems);
        prop_assert!(problems.is_empty(), "{problems:?}");
    }

    #[test]
    fn directive_soup_never_panics_and_keeps_the_invariants(lines in proptest::collection::vec(arb_line(), 0..40)) {
        let text = lines.join("\n");
        let listing = parse(&text);
        let mut problems = Vec::new();
        check_invariants(&text, &listing, &mut problems);
        prop_assert!(problems.is_empty(), "{problems:?}");
    }
}

#[derive(Debug, Clone)]
enum Step {
    Instr,
    Loc(u32, u32, u32, Option<bool>),
    Section(u8),
    Label(u8),
    File(u8),
}

fn arb_step() -> impl Strategy<Value = Step> {
    prop_oneof![
        4 => Just(Step::Instr),
        3 => (0u32..4, 0u32..50, 0u32..9, proptest::option::of(any::<bool>())).prop_map(|(f, l, c, s)| Step::Loc(f, l, c, s)),
        2 => (0u8..3).prop_map(Step::Section),
        2 => (0u8..4).prop_map(Step::Label),
        1 => (0u8..4).prop_map(Step::File),
    ]
}

#[derive(Clone, Copy, PartialEq, Debug)]
struct ModelLoc(u32, u32, u32, bool);

proptest! {
    #![proptest_config(ProptestConfig::with_cases(512))]

    #[test]
    fn model_of_sections_locs_and_symbols(steps in proptest::collection::vec(arb_step(), 0..60)) {
        let mut text = String::new();
        let mut want: Vec<(Option<usize>, Option<ModelLoc>)> = Vec::new();
        let mut labels: Vec<String> = Vec::new();
        let mut section = 3u8;
        let mut cur_loc: [Option<ModelLoc>; 4] = [None; 4];
        let mut cur_sym: [Option<usize>; 4] = [None; 4];
        let mut pending: Option<ModelLoc> = None;
        let mut is_stmt = true;
        for step in &steps {
            match step {
                Step::Instr => {
                    text.push_str("\tnop\n");
                    if let Some(p) = pending.take() {
                        cur_loc[section as usize] = Some(p);
                    }
                    want.push((cur_sym[section as usize], cur_loc[section as usize]));
                }
                Step::Loc(f, l, c, s) => {
                    match s {
                        Some(b) => text.push_str(&format!("\t.loc\t{f} {l} {c} is_stmt {}\n", u8::from(*b))),
                        None => text.push_str(&format!("\t.loc\t{f} {l} {c}\n")),
                    }
                    if let Some(b) = s { is_stmt = *b; }
                    pending = Some(ModelLoc(*f, *l, *c, is_stmt));
                }
                Step::Section(i) => {
                    section = *i;
                    text.push_str(&format!("\t.section\t.text.s{i},\"ax\",@progbits\n"));
                }
                Step::Label(i) => {
                    let name = format!("sym{i}");
                    text.push_str(&format!("{name}:\n"));
                    labels.push(name);
                    cur_sym[section as usize] = Some(labels.len() - 1);
                }
                Step::File(i) => text.push_str(&format!("\t.file\t{i} \"/m\" \"f{i}.rs\"\n")),
            }
        }
        let listing = parse(&text);
        prop_assert_eq!(listing.rows.len(), want.len());
        for (row, (sym, loc)) in listing.rows.iter().zip(&want) {
            prop_assert_eq!(row.symbol, *sym);
            let got = row.loc.as_ref().map(|l| ModelLoc(l.file, l.line, l.column, l.is_stmt));
            prop_assert_eq!(got, *loc);
        }
    }
}
