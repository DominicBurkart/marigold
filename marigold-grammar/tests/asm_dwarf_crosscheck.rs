use marigold_grammar::asm::{parse, AsmListing, AsmRow};
use std::collections::BTreeMap;
use std::path::PathBuf;
use std::process::Command;

const REQUIRE: &str = "T8_REQUIRE_LLVM";
const TOOLS: [&str; 5] = ["rustc", "llvm-mc", "ld", "llvm-dwarfdump", "objdump"];

fn require_from(value: Option<&str>) -> bool {
    matches!(value, Some(v) if !v.is_empty() && v != "0")
}

fn missing(present: &dyn Fn(&str) -> bool, host_ok: bool) -> Result<(), String> {
    if !host_ok {
        return Err("the host is not x86_64 Linux".to_string());
    }
    for t in TOOLS {
        if !present(t) {
            return Err(format!(
                "{t} is not installed (needs {} on x86_64 Linux)",
                TOOLS.join(", ")
            ));
        }
    }
    Ok(())
}

fn gate(environment: Result<(), String>, require: bool) -> Option<String> {
    match environment {
        Ok(()) => None,
        Err(reason) if require => {
            panic!("{REQUIRE} is set and the cross-check cannot run: {reason}")
        }
        Err(reason) => Some(reason),
    }
}

fn skip_message(reason: &str) -> String {
    format!("SKIP asm_dwarf_crosscheck: {reason}; set {REQUIRE}=1 to make this a failure")
}

fn report_skip(reason: &str, out: &mut dyn std::io::Write) {
    let _ = writeln!(out, "{}", skip_message(reason));
}

const BUILDS: [&[&str]; 2] = [&["-O"], &["-C", "opt-level=0"]];

fn strip_prefalign(raw: &str) -> String {
    let kept: Vec<&str> = raw
        .lines()
        .filter(|l| !l.trim_start().starts_with(".prefalign"))
        .collect();
    kept.join("\n") + "\n"
}

fn tool(name: &str) -> bool {
    Command::new(name).arg("--version").output().is_ok()
}

fn run(cmd: &mut Command) -> Result<String, String> {
    let out = cmd.output().map_err(|e| format!("{cmd:?}: {e}"))?;
    if !out.status.success() {
        return Err(format!("{cmd:?}: {}", String::from_utf8_lossy(&out.stderr)));
    }
    Ok(String::from_utf8_lossy(&out.stdout).into_owned())
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct TableRow {
    addr: u64,
    line: u64,
    col: u64,
    file: usize,
    is_stmt: bool,
    end: bool,
}

type Sequences = Vec<Vec<TableRow>>;
type Place = (String, u64, u64, bool);
type Instructions = BTreeMap<String, Vec<(u64, String)>>;

fn table_row(t: &str) -> Option<TableRow> {
    let f: Vec<&str> = t.split_whitespace().collect();
    if f.len() < 4 {
        return None;
    }
    let flags = &f[4..];
    Some(TableRow {
        addr: u64::from_str_radix(f[0].strip_prefix("0x")?, 16).ok()?,
        line: f[1].parse().ok()?,
        col: f[2].parse().ok()?,
        file: f[3].parse().ok()?,
        is_stmt: flags.contains(&"is_stmt"),
        end: flags.contains(&"end_sequence"),
    })
}

fn line_table(dump: &str) -> (BTreeMap<usize, String>, Sequences) {
    let mut dirs = BTreeMap::new();
    let mut names: BTreeMap<usize, (String, usize)> = BTreeMap::new();
    let mut cur = None;
    let mut seqs: Sequences = vec![Vec::new()];
    for l in dump.lines() {
        let t = l.trim();
        if let Some(rest) = t.strip_prefix("include_directories[") {
            let (i, rest) = rest.split_once(']').unwrap();
            let q = rest.split('"').nth(1).unwrap().to_string();
            dirs.insert(i.trim().parse::<usize>().unwrap(), q);
        } else if let Some(rest) = t.strip_prefix("file_names[") {
            let index = rest
                .split_once(']')
                .unwrap()
                .0
                .trim()
                .parse::<usize>()
                .unwrap();
            cur = Some(index);
        } else if let Some(rest) = t.strip_prefix("name: \"") {
            names.insert(cur.unwrap(), (rest.trim_end_matches('"').to_string(), 0));
        } else if let Some(rest) = t.strip_prefix("dir_index: ") {
            names.get_mut(&cur.unwrap()).unwrap().1 = rest.parse().unwrap();
        } else if t.starts_with("0x") {
            let Some(row) = table_row(t) else { continue };
            let end = row.end;
            seqs.last_mut().unwrap().push(row);
            if end {
                seqs.push(Vec::new());
            }
        }
    }
    let paths = names
        .into_iter()
        .map(|(i, (n, d))| {
            let dir = dirs.get(&d).cloned().unwrap_or_default();
            let path = if dir.is_empty() || n.starts_with('/') {
                n
            } else {
                format!("{dir}/{n}")
            };
            (i, path)
        })
        .collect();
    seqs.retain(|s| !s.is_empty());
    (paths, seqs)
}

fn disassembly(dump: &str) -> Instructions {
    let mut insns = Instructions::new();
    let mut sym: Option<String> = None;
    for l in dump.lines() {
        if let Some(rest) = l.strip_suffix(">:") {
            if let Some((_, name)) = rest.split_once(" <") {
                sym = Some(name.to_string());
            }
        } else if let (Some(s), Some((addr, rest))) = (&sym, l.trim_start().split_once(":\t")) {
            if let Ok(a) = u64::from_str_radix(addr, 16) {
                insns
                    .entry(s.clone())
                    .or_default()
                    .push((a, rest.trim().to_string()));
            }
        }
    }
    insns
}

fn is_nop(text: &str) -> bool {
    let mut words = text.split_whitespace().skip_while(|w| {
        matches!(
            *w,
            "data16" | "cs" | "ds" | "es" | "ss" | "fs" | "gs" | "rep"
        )
    });
    matches!(words.next(), Some(m) if m.starts_with("nop") || m == "xchg" && text.contains("%ax,%ax"))
}

fn lookup(seqs: &Sequences, paths: &BTreeMap<usize, String>, addr: u64) -> Option<Place> {
    for seq in seqs {
        let (first, last) = (seq.first()?.addr, seq.last()?.addr);
        if addr < first || addr >= last {
            continue;
        }
        let row = seq.iter().rfind(|r| r.addr <= addr)?;
        return Some((
            paths.get(&row.file)?.clone(),
            row.line,
            row.col,
            row.is_stmt,
        ));
    }
    None
}

fn same_place(want: &Option<Place>, got: &Option<Place>) -> bool {
    let line_zero = |p: &Option<Place>| matches!(p, Some(p) if p.1 == 0);
    want == got || line_zero(got) && (line_zero(want) || want.is_none())
}

#[derive(Debug, Default, PartialEq, Eq)]
struct Tally {
    compared: usize,
    rows: usize,
    with_loc: usize,
}

fn enough(t: &Tally) -> bool {
    t.compared >= 3 && t.rows >= 40 && t.with_loc * 2 >= t.rows
}

fn compare(
    listing: &AsmListing<'_>,
    insns: &Instructions,
    seqs: &Sequences,
    paths: &BTreeMap<usize, String>,
) -> Result<Tally, String> {
    let mut by_symbol: BTreeMap<&str, Vec<&AsmRow<'_>>> = BTreeMap::new();
    for row in &listing.rows {
        if let Some(s) = row.symbol {
            by_symbol
                .entry(listing.symbols[s].name.as_str())
                .or_default()
                .push(row);
        }
    }
    let mut tally = Tally::default();
    for (name, mine) in &by_symbol {
        let Some(theirs) = insns.get(*name) else {
            continue;
        };
        let mine: Vec<_> = mine.iter().filter(|r| !is_nop(r.text)).collect();
        let theirs: Vec<_> = theirs.iter().filter(|(_, t)| !is_nop(t)).collect();
        if mine.len() != theirs.len() {
            continue;
        }
        tally.compared += 1;
        for (row, (addr, _)) in mine.iter().zip(&theirs) {
            let want = lookup(seqs, paths, *addr);
            let got = row.loc.map(|l| {
                let path = listing
                    .file(l.file)
                    .map(|f| f.path.clone())
                    .unwrap_or_default();
                (path, u64::from(l.line), u64::from(l.column), l.is_stmt)
            });
            tally.rows += 1;
            tally.with_loc += usize::from(got.is_some());
            if !same_place(&want, &got) {
                return Err(format!(
                    "{name}: asm line {}: ours {got:?}, LLVM's {want:?}",
                    row.line
                ));
            }
        }
    }
    Ok(tally)
}

const LIB: &str = "#![crate_type = \"lib\"]\ninclude!(\"marigold_fns.rs\");\n#[no_mangle]\n#[inline(never)]\npub fn go(v: Vec<u32>) -> usize { v.iter().map(|x| greet(*x)).filter(|n| n % 2 == 0).sum() }\n#[no_mangle]\n#[inline(never)]\npub fn dup(v: &[u32]) -> Vec<String> { v.iter().map(|x| format!(\"{x}\")).collect() }\n";

struct Work(PathBuf);

impl Drop for Work {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn cross_check(flags: &[&str]) -> Result<Tally, String> {
    let work = Work(std::env::temp_dir().join(format!(
        "marigold-asm-xcheck-{}-{}",
        std::process::id(),
        flags.join("").replace(['-', ' ', '='], "")
    )));
    let dir = &work.0;
    std::fs::create_dir_all(dir).map_err(|e| e.to_string())?;
    let fixtures = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/asm");
    std::fs::copy(
        fixtures.join("standalone_fns.rs"),
        dir.join("marigold_fns.rs"),
    )
    .map_err(|e| e.to_string())?;
    std::fs::write(dir.join("lib.rs"), LIB).map_err(|e| e.to_string())?;
    run(Command::new("rustc")
        .current_dir(dir)
        .args(flags)
        .args(["-C", "debuginfo=line-tables-only", "-C", "codegen-units=1"])
        .args(["--emit", "asm=lib.s", "lib.rs"]))?;
    let raw = std::fs::read_to_string(dir.join("lib.s")).map_err(|e| e.to_string())?;
    let text = strip_prefalign(&raw);
    std::fs::write(dir.join("x.s"), &text).map_err(|e| e.to_string())?;
    run(Command::new("llvm-mc").current_dir(dir).args([
        "-filetype=obj",
        "-triple=x86_64-unknown-linux-gnu",
        "x.s",
        "-o",
        "x.o",
    ]))?;
    run(Command::new("ld").current_dir(dir).args([
        "-shared",
        "-o",
        "x.so",
        "x.o",
        "--unresolved-symbols=ignore-all",
        "-z",
        "notext",
    ]))?;
    let (paths, seqs) = line_table(&run(Command::new("llvm-dwarfdump")
        .current_dir(dir)
        .args(["--debug-line", "x.so"]))?);
    let insns = disassembly(&run(Command::new("objdump").current_dir(dir).args([
        "-d",
        "--no-show-raw-insn",
        "x.so",
    ]))?);
    compare(&parse(&text), &insns, &seqs, &paths)
}

fn environment() -> Result<(), String> {
    missing(
        &tool,
        cfg!(all(target_arch = "x86_64", target_os = "linux")),
    )
}

#[test]
fn rows_agree_with_the_line_table_llvm_builds_from_the_same_assembly() {
    let require = require_from(std::env::var(REQUIRE).ok().as_deref());
    if let Some(reason) = gate(environment(), require) {
        report_skip(&reason, &mut std::io::stderr());
        return;
    }
    for flags in BUILDS {
        let tally = cross_check(flags).unwrap_or_else(|e| panic!("{flags:?}: {e}"));
        eprintln!("asm_dwarf_crosscheck {flags:?}: {tally:?}");
        assert!(enough(&tally), "{flags:?}: too little compared: {tally:?}");
    }
}

const DWARF: &str = "\
include_directories[  1] = \"/w\"
include_directories[  2] = \"/rustc/abc\"
file_names[  1]:
           name: \"lib.rs\"
      dir_index: 1
file_names[  2]:
           name: \"library/x.rs\"
      dir_index: 2
file_names[  3]:
           name: \"/abs/y.rs\"
      dir_index: 1
file_names[  4]:
           name: \"bare.rs\"
      dir_index: 7
Address            Line   Column File   ISA Discriminator OpIndex Flags
------------------ ------ ------ ------ --- ------------- ------- -------------
0x0000000000001020      5      0      1   0             0       0  is_stmt
0x000000000000102b    635      9      2   0             0       0  is_stmt prologue_end
0x000000000000103f      0     86      2   0             0       0 
0x0000000000001050     79     25      3   0             0       0  epilogue_begin
0x0000000000001060     79     25      3   0             0       0  end_sequence
0x0000000000002000      7      1      4   0             0       0  is_stmt
0x0000000000002004      7      1      4   0             0       0  is_stmt end_sequence
";

fn place(path: &str, line: u64, col: u64, is_stmt: bool) -> Option<Place> {
    Some((path.to_string(), line, col, is_stmt))
}

#[test]
fn the_line_table_is_read_as_llvm_prints_it() {
    let (paths, seqs) = line_table(DWARF);
    let want: BTreeMap<usize, String> = [
        (1, "/w/lib.rs"),
        (2, "/rustc/abc/library/x.rs"),
        (3, "/abs/y.rs"),
        (4, "bare.rs"),
    ]
    .into_iter()
    .map(|(i, p)| (i, p.to_string()))
    .collect();
    assert_eq!(paths, want);
    assert_eq!(seqs.len(), 2);
    assert_eq!(seqs[0].len(), 5);
    assert_eq!(seqs[1].len(), 2);
    let row = |addr, line, col, file, is_stmt, end| TableRow {
        addr,
        line,
        col,
        file,
        is_stmt,
        end,
    };
    assert_eq!(seqs[0][0], row(0x1020, 5, 0, 1, true, false));
    assert_eq!(seqs[0][1], row(0x102b, 635, 9, 2, true, false));
    assert_eq!(seqs[0][2], row(0x103f, 0, 86, 2, false, false));
    assert_eq!(seqs[0][3], row(0x1050, 79, 25, 3, false, false));
    assert_eq!(seqs[0][4], row(0x1060, 79, 25, 3, false, true));
    assert_eq!(seqs[1][0], row(0x2000, 7, 1, 4, true, false));
    assert_eq!(seqs[1][1], row(0x2004, 7, 1, 4, true, true));
}

#[test]
fn a_line_table_without_the_op_index_column_is_read_the_same() {
    let old = "0x0000000000001020      5      3      1   0             0  is_stmt\n\
               0x0000000000001024      5      3      1   0             0  end_sequence\n";
    let (_, seqs) = line_table(old);
    assert_eq!(seqs.len(), 1);
    assert_eq!(
        seqs[0][0],
        TableRow {
            addr: 0x1020,
            line: 5,
            col: 3,
            file: 1,
            is_stmt: true,
            end: false
        }
    );
    assert!(seqs[0][1].end && !seqs[0][1].is_stmt);
    let (paths, seqs) = line_table("0xnothex 1 2 3\n0x10 x\nnot a row\n");
    assert!(paths.is_empty() && seqs.is_empty());
}

#[test]
fn an_address_is_placed_by_the_last_row_at_or_before_it() {
    let (paths, seqs) = line_table(DWARF);
    let at = |addr| lookup(&seqs, &paths, addr);
    assert_eq!(at(0x1020), place("/w/lib.rs", 5, 0, true));
    assert_eq!(at(0x102a), place("/w/lib.rs", 5, 0, true));
    assert_eq!(at(0x102b), place("/rustc/abc/library/x.rs", 635, 9, true));
    assert_eq!(at(0x1030), place("/rustc/abc/library/x.rs", 635, 9, true));
    assert_eq!(at(0x103f), place("/rustc/abc/library/x.rs", 0, 86, false));
    assert_eq!(at(0x105f), place("/abs/y.rs", 79, 25, false));
    assert_eq!(at(0x1060), None, "the end of a sequence is not in it");
    assert_eq!(at(0x1fff), None);
    assert_eq!(at(0x100f), None, "before the first sequence");
    assert_eq!(at(0x2000), place("bare.rs", 7, 1, true));
    assert_eq!(at(0x2003), place("bare.rs", 7, 1, true));
    assert_eq!(at(0x2004), None);
    assert_eq!(
        lookup(&seqs, &BTreeMap::new(), 0x1020),
        None,
        "an unknown file index"
    );
}

const OBJDUMP: &str = "\
x.so:     file format elf64-x86-64


Disassembly of section .plt:

0000000000001010 <_Unwind_Resume@plt>:
    1010:\tjmp    *0x2fea(%rip)        # 4000 <_Unwind_Resume>

Disassembly of section .text:

0000000000001020 <go>:
    1020:\tpush   %rbp
    1021:\tmov    %rsp,%rbp
    1024:\tnopl   0x0(%rax)

0000000000001030 <a::b>:
    1030:\tret    
    1031: not an instruction, no tab
";

#[test]
fn the_disassembly_is_grouped_by_symbol() {
    let insns = disassembly(OBJDUMP);
    let keys: Vec<&str> = insns.keys().map(String::as_str).collect();
    assert_eq!(keys, ["_Unwind_Resume@plt", "a::b", "go"]);
    assert_eq!(
        insns["go"],
        [
            (0x1020, "push   %rbp".to_string()),
            (0x1021, "mov    %rsp,%rbp".to_string()),
            (0x1024, "nopl   0x0(%rax)".to_string()),
        ]
    );
    assert_eq!(
        insns["a::b"],
        [(0x1030, "ret".to_string())],
        "trimmed, and a line without the tab is no instruction"
    );
    assert_eq!(insns["_Unwind_Resume@plt"].len(), 1);
    assert!(disassembly("    1000:\tnop\n").is_empty(), "no symbol yet");
}

#[test]
fn padding_is_told_from_instructions() {
    for nop in [
        "nop",
        "nopl   0x0(%rax)",
        "nopw   0x0(%rax,%rax,1)",
        "cs nopw 0x0(%rax,%rax,1)",
        "data16 cs nopw 0x0(%rax,%rax,1)",
        "xchg   %ax,%ax",
    ] {
        assert!(is_nop(nop), "{nop}");
    }
    for real in [
        "",
        "mov    %rax,%rbx",
        "xchg   %rax,%rbx",
        "ret",
        "notnop",
        "rep stos %al,%es:(%rdi)",
        "call   1020 <go>",
    ] {
        assert!(!is_nop(real), "{real}");
    }
}

#[test]
fn places_are_equal_or_both_line_zero_and_otherwise_different() {
    let p = |line, col, stmt| place("/w/lib.rs", line, col, stmt);
    assert!(same_place(&p(5, 3, true), &p(5, 3, true)));
    assert!(same_place(&None, &None));
    assert!(!same_place(&p(5, 3, true), &p(5, 4, true)), "column");
    assert!(!same_place(&p(5, 3, true), &p(6, 3, true)), "line");
    assert!(!same_place(&p(5, 3, true), &p(5, 3, false)), "is_stmt");
    assert!(
        !same_place(&p(5, 3, true), &place("/w/other.rs", 5, 3, true)),
        "file"
    );
    assert!(!same_place(&p(5, 3, true), &None));
    assert!(!same_place(&None, &p(5, 3, true)));
    assert!(
        same_place(&p(0, 3, false), &place("/x.rs", 0, 9, true)),
        "line 0 has no place"
    );
    assert!(same_place(&None, &p(0, 3, false)));
    assert!(!same_place(&p(0, 3, false), &p(5, 3, false)));
    assert!(!same_place(&p(5, 3, false), &p(0, 3, false)));
}

const ASM: &str = "\
go:
\t.file 1 \"/w\" \"lib.rs\"
\t.loc 1 5 0
\tpushq %rbp
\t.loc 1 6 3 prologue_end
\tmovq %rsp, %rbp
\tnop
\t.loc 1 0 3 is_stmt 0
\tretq
other:
\tretq
";

fn canned() -> (Instructions, Sequences, BTreeMap<usize, String>) {
    let (paths, seqs) = line_table(
        "include_directories[  1] = \"/w\"\nfile_names[  1]:\n name: \"lib.rs\"\n dir_index: 1\n\
         0x0000000000001020      5      0      1   0             0       0  is_stmt\n\
         0x0000000000001021      6      3      1   0             0       0  is_stmt prologue_end\n\
         0x0000000000001030      0      3      1   0             0       0 \n\
         0x0000000000001040      0      3      1   0             0       0  end_sequence\n",
    );
    let insns = disassembly(
        "0000000000001020 <go>:\n    1020:\tpush   %rbp\n    1021:\tmov    %rsp,%rbp\n    1024:\tnopl   0x0(%rax)\n    1030:\tret\n",
    );
    (insns, seqs, paths)
}

#[test]
fn the_rows_of_a_symbol_are_compared_with_llvms_table() {
    let (insns, seqs, paths) = canned();
    let listing = parse(ASM);
    let tally = compare(&listing, &insns, &seqs, &paths).unwrap();
    assert_eq!(
        tally,
        Tally {
            compared: 1,
            rows: 3,
            with_loc: 3
        },
        "`other` is not in the disassembly and the nop is not compared"
    );
}

#[test]
fn a_disagreement_is_reported_with_both_places() {
    let (insns, seqs, paths) = canned();
    let wrong = ASM.replace(".loc 1 6 3 prologue_end", ".loc 1 6 4 prologue_end");
    let err = compare(&parse(&wrong), &insns, &seqs, &paths).unwrap_err();
    assert!(err.contains("go: asm line 6"), "{err}");
    assert!(
        err.contains("ours Some((\"/w/lib.rs\", 6, 4, true))"),
        "{err}"
    );
    assert!(
        err.contains("LLVM's Some((\"/w/lib.rs\", 6, 3, true))"),
        "{err}"
    );
    let stmt = ASM.replace(".loc 1 6 3 prologue_end", ".loc 1 6 3 is_stmt 0");
    let err = compare(&parse(&stmt), &insns, &seqs, &paths).unwrap_err();
    assert!(err.contains("6, 3, false"), "{err}");
}

#[test]
fn symbols_with_another_number_of_instructions_are_not_compared() {
    let (insns, seqs, paths) = canned();
    let longer = ASM.replace("\tretq\nother:", "\tretq\n\tretq\nother:");
    let tally = compare(&parse(&longer), &insns, &seqs, &paths).unwrap();
    assert_eq!(tally, Tally::default());
    let none = "go:\n\tpushq %rbp\n\tmovq %rsp, %rbp\n\tretq\n";
    let tally = compare(&parse(none), &insns, &seqs, &paths);
    assert!(
        tally.is_err(),
        "rows without a location against rows LLVM placed"
    );
}

#[test]
fn rows_without_a_location_count_as_such() {
    let (insns, _, _) = canned();
    let listing = parse("go:\n\tpushq %rbp\n\tmovq %rsp, %rbp\n\tretq\n");
    let tally = compare(&listing, &insns, &Vec::new(), &BTreeMap::new()).unwrap();
    assert_eq!(
        tally,
        Tally {
            compared: 1,
            rows: 3,
            with_loc: 0
        }
    );
}

#[test]
fn enough_is_three_symbols_forty_rows_and_half_of_them_placed() {
    let t = |compared, rows, with_loc| {
        enough(&Tally {
            compared,
            rows,
            with_loc,
        })
    };
    assert!(t(3, 40, 20));
    assert!(!t(2, 40, 20));
    assert!(!t(3, 39, 20));
    assert!(!t(3, 40, 19));
    assert!(t(10, 400, 400));
    assert!(!t(0, 0, 0));
}

#[test]
fn the_switch_reads_the_environment_the_way_it_is_documented() {
    assert!(!require_from(None));
    assert!(!require_from(Some("")));
    assert!(!require_from(Some("0")));
    assert!(require_from(Some("1")));
    assert!(require_from(Some("yes")));
}

#[test]
fn a_missing_tool_or_host_is_named() {
    assert_eq!(missing(&|_| true, true), Ok(()));
    let err = missing(&|t| t != "llvm-mc", true).unwrap_err();
    assert!(err.starts_with("llvm-mc is not installed"), "{err}");
    let err = missing(&|_| true, false).unwrap_err();
    assert!(err.contains("x86_64 Linux"), "{err}");
    let err = missing(&|_| false, false).unwrap_err();
    assert!(err.contains("host"), "the host is judged first: {err}");
    for t in TOOLS {
        assert!(missing(&|n| n != t, true).is_err(), "{t}");
    }
}

#[test]
fn a_missing_tool_skips_unless_it_is_required() {
    assert_eq!(gate(Ok(()), false), None);
    assert_eq!(gate(Ok(()), true), None);
    assert_eq!(
        gate(Err("no ld".to_string()), false),
        Some("no ld".to_string())
    );
}

#[test]
#[should_panic(expected = "T8_REQUIRE_LLVM is set and the cross-check cannot run: no ld")]
fn a_missing_tool_fails_when_it_is_required() {
    let _ = gate(Err("no ld".to_string()), true);
}

#[test]
fn the_skip_is_loud_and_says_how_to_make_it_a_failure() {
    let text = skip_message("ld is not installed");
    assert!(
        text.starts_with("SKIP asm_dwarf_crosscheck: ld is not installed"),
        "{text}"
    );
    assert!(
        text.ends_with("set T8_REQUIRE_LLVM=1 to make this a failure"),
        "{text}"
    );
}

#[test]
fn both_an_optimised_and_an_unoptimised_build_are_compared() {
    let all: Vec<String> = BUILDS.iter().map(|b| b.join(" ")).collect();
    assert_eq!(all, ["-O", "-C opt-level=0"]);
}

#[test]
fn prefalign_lines_are_removed_and_nothing_else() {
    let raw = "f:\n\t.prefalign 16\n  .prefalign\tx\n\t.loc 1 2 3\n\tret\n";
    assert_eq!(strip_prefalign(raw), "f:\n\t.loc 1 2 3\n\tret\n");
    assert_eq!(strip_prefalign(""), "\n");
    assert_eq!(strip_prefalign("a\nb"), "a\nb\n");
}

#[test]
fn the_skip_is_written_where_it_is_told_to() {
    let mut out = Vec::new();
    report_skip("no objdump", &mut out);
    let text = String::from_utf8(out).unwrap();
    assert_eq!(text, format!("{}\n", skip_message("no objdump")));
}
