#![cfg(not(target_family = "wasm"))]

use marigold_grammar::asm::{parse, AsmListing, AsmRow};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::process::Command;

const REQUIRE: &str = "T8_REQUIRE_LLVM";
const TOOLS: [&str; 5] = ["rustc", "llvm-mc", "ld", "llvm-dwarfdump", "objdump"];

struct Tools<'a> {
    rustc: &'a [&'a str],
    mc: &'a [&'a str],
    ld: &'a [&'a str],
    dwarfdump: &'a [&'a str],
    objdump: &'a [&'a str],
}

const SYSTEM: Tools<'static> = Tools {
    rustc: &["rustc"],
    mc: &["llvm-mc"],
    ld: &["ld"],
    dwarfdump: &["llvm-dwarfdump"],
    objdump: &["objdump"],
};

#[derive(Debug, Clone, PartialEq, Eq)]
enum Failure {
    Tool(String),
    Disagreement(String),
}

fn require_from(value: Option<&str>) -> bool {
    matches!(value, Some(v) if !v.is_empty() && v != "0")
}

fn host_ok() -> bool {
    cfg!(all(target_arch = "x86_64", target_os = "linux"))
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

fn settle(what: &str, outcome: Result<Tally, Failure>, require: bool) -> Result<Tally, String> {
    match outcome {
        Ok(tally) => {
            accept(what, &tally);
            Ok(tally)
        }
        Err(Failure::Disagreement(message)) => panic!("{what}: {message}"),
        Err(Failure::Tool(message)) if require => {
            panic!("{REQUIRE} is set and a tool failed on {what}: {message}")
        }
        Err(Failure::Tool(message)) => Err(format!("{what}: {message}")),
    }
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

fn environment() -> Result<(), String> {
    missing(&tool, host_ok())
}

fn command(prefix: &[&str], dir: &Path) -> Command {
    let mut cmd = Command::new(prefix[0]);
    cmd.current_dir(dir).args(&prefix[1..]);
    cmd
}

fn run(name: &str, cmd: &mut Command) -> Result<String, Failure> {
    let out = cmd
        .output()
        .map_err(|e| Failure::Tool(format!("{name} could not run: {e}")))?;
    if !out.status.success() {
        return Err(Failure::Tool(format!(
            "{name} failed ({}): {}",
            out.status,
            String::from_utf8_lossy(&out.stderr).trim()
        )));
    }
    Ok(String::from_utf8_lossy(&out.stdout).into_owned())
}

fn io<T>(result: std::io::Result<T>, what: &str) -> Result<T, Failure> {
    result.map_err(|e| Failure::Tool(format!("{what}: {e}")))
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
type FileTable = BTreeMap<usize, String>;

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

fn line_table(dump: &str) -> Result<(FileTable, Sequences), String> {
    let mut dirs = BTreeMap::new();
    let mut names: BTreeMap<usize, (String, usize)> = BTreeMap::new();
    let mut cur = None;
    let mut seqs: Sequences = vec![Vec::new()];
    for l in dump.lines() {
        let t = l.trim();
        let odd = || format!("llvm-dwarfdump printed a line this test cannot read: {t:?}");
        if let Some(rest) = t.strip_prefix("include_directories[") {
            let (i, rest) = rest.split_once(']').ok_or_else(odd)?;
            let q = rest.split('"').nth(1).ok_or_else(odd)?.to_string();
            dirs.insert(i.trim().parse::<usize>().map_err(|_| odd())?, q);
        } else if let Some(rest) = t.strip_prefix("file_names[") {
            let (i, _) = rest.split_once(']').ok_or_else(odd)?;
            cur = Some(i.trim().parse::<usize>().map_err(|_| odd())?);
        } else if let Some(rest) = t.strip_prefix("name: \"") {
            let at = cur.ok_or_else(odd)?;
            names.insert(at, (rest.trim_end_matches('"').to_string(), 0));
        } else if let Some(rest) = t.strip_prefix("dir_index: ") {
            let entry = cur.and_then(|c| names.get_mut(&c)).ok_or_else(odd)?;
            entry.1 = rest.trim().parse().map_err(|_| odd())?;
        } else if t.starts_with("0x") {
            let row = table_row(t).ok_or_else(odd)?;
            let end = row.end;
            seqs.last_mut().ok_or_else(odd)?.push(row);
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
    Ok((paths, seqs))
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
    expected: usize,
    compared: usize,
    rows: usize,
    with_loc: usize,
}

fn enough(t: &Tally) -> bool {
    t.compared >= 1 && t.compared == t.expected && t.rows >= t.compared && t.with_loc * 2 >= t.rows
}

fn compare(
    listing: &AsmListing<'_>,
    insns: &Instructions,
    seqs: &Sequences,
    paths: &FileTable,
) -> Result<Tally, Failure> {
    let mut ours: BTreeMap<&str, Vec<&AsmRow<'_>>> = BTreeMap::new();
    for row in &listing.rows {
        if let Some(s) = row.symbol {
            if !is_nop(row.text) {
                ours.entry(listing.symbols[s].name.as_str())
                    .or_default()
                    .push(row);
            }
        }
    }
    let mut theirs: BTreeMap<&str, Vec<&(u64, String)>> = BTreeMap::new();
    for (name, list) in insns {
        let real: Vec<_> = list.iter().filter(|(_, t)| !is_nop(t)).collect();
        if !name.contains("@plt") && !real.is_empty() {
            theirs.insert(name.as_str(), real);
        }
    }
    if let Some(name) = ours.keys().find(|n| !theirs.contains_key(*n)) {
        return Err(Failure::Disagreement(format!(
            "{name}: our listing has instructions under it, objdump's has no such symbol"
        )));
    }
    if let Some(name) = theirs.keys().find(|n| !ours.contains_key(*n)) {
        return Err(Failure::Disagreement(format!(
            "{name}: objdump has instructions under it, our listing has none"
        )));
    }
    let mut tally = Tally {
        expected: theirs.len(),
        ..Tally::default()
    };
    for (name, mine) in &ours {
        let theirs = &theirs[name];
        if mine.len() != theirs.len() {
            return Err(Failure::Disagreement(format!(
                "{name}: we have {} instructions, objdump has {}",
                mine.len(),
                theirs.len()
            )));
        }
        tally.compared += 1;
        for (row, (addr, _)) in mine.iter().zip(theirs) {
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
                return Err(Failure::Disagreement(format!(
                    "{name}: asm line {}: ours {got:?}, LLVM's {want:?}",
                    row.line
                )));
            }
        }
    }
    Ok(tally)
}

const LIB: &str = "#![crate_type = \"lib\"]\ninclude!(\"marigold_fns.rs\");\n#[no_mangle]\n#[inline(never)]\npub fn go(v: Vec<u32>) -> usize { v.iter().map(|x| greet(*x)).filter(|n| n % 2 == 0).sum() }\n#[no_mangle]\n#[inline(never)]\npub fn dup(v: &[u32]) -> Vec<String> { v.iter().map(|x| format!(\"{x}\")).collect() }\n";

const HAND: &str = "\
\t.file\t1 \"/w\" \"a.rs\"
\t.file\t2 \"/w\" \"b.rs\"
\t.file\t\"hand.c\"
\t.text
\t.globl\tfirst
first:
\t.loc\t1 10 4
\tpushq\t%rbp
\t.loc\t1 11 5 prologue_end
\tmovq\t%rsp, %rbp
\t.loc\t2 3 1 is_stmt 0
\tnop
\tpopq\t%rbp
\tretq
\t.section\t.text.second,\"ax\",@progbits
\t.globl\tsecond
second:
\tmovq\t%rdi, %rax
\t.loc\t1 20 2
\taddq\t$1, %rax
.Lhere:
\t.loc\t2 21 7 is_stmt 1
\tretq
\t.text
\t.globl\tthird
third:
\txorl\t%eax, %eax
\t.loc\t1 30 3
\t.loc\t2 31 9
\tretq
\t.section\t.text.fourth,\"ax\",@progbits
\t.loc\t1 40 1
\t.section\t.text.fifth,\"ax\",@progbits
\t.globl\tfifth
fifth:
\tretq
\t.globl\tfourth
fourth:
\tretq
\t.text
\t.loc\t2 50 6
\t.globl\tsixth
sixth:
\tretq
\t.section\t.text.second,\"ax\",@progbits
\t.loc\t1 60 1
\taddq\t$2, %rax
\tretq
";

struct Work(PathBuf);

impl Drop for Work {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn work_path(label: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join(format!(
        "marigold-asm-xcheck-{}-{label}",
        std::process::id()
    ))
}

fn workspace(label: &str) -> Result<Work, Failure> {
    let path = work_path(label);
    let _ = std::fs::remove_dir_all(&path);
    io(std::fs::create_dir_all(&path), "the work directory")?;
    Ok(Work(path))
}

fn check_assembly(tools: &Tools<'_>, dir: &Path, text: &str) -> Result<Tally, Failure> {
    io(std::fs::write(dir.join("x.s"), text), "writing x.s")?;
    run(
        "llvm-mc",
        command(tools.mc, dir).args([
            "-filetype=obj",
            "-triple=x86_64-unknown-linux-gnu",
            "x.s",
            "-o",
            "x.o",
        ]),
    )?;
    run(
        "ld",
        command(tools.ld, dir).args([
            "-shared",
            "-o",
            "x.so",
            "x.o",
            "--unresolved-symbols=ignore-all",
            "-z",
            "notext",
        ]),
    )?;
    let dump = run(
        "llvm-dwarfdump",
        command(tools.dwarfdump, dir).args(["--debug-line", "x.so"]),
    )?;
    let (paths, seqs) = line_table(&dump).map_err(Failure::Tool)?;
    let insns = disassembly(&run(
        "objdump",
        command(tools.objdump, dir).args(["-d", "--no-show-raw-insn", "x.so"]),
    )?);
    compare(&parse(text), &insns, &seqs, &paths)
}

fn cross_check(tools: &Tools<'_>, label: &str, flags: &[&str]) -> Result<Tally, Failure> {
    let work = workspace(label)?;
    let dir = &work.0;
    let fixtures = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/asm");
    io(
        std::fs::copy(
            fixtures.join("standalone_fns.rs"),
            dir.join("marigold_fns.rs"),
        ),
        "copying the fixture",
    )?;
    io(std::fs::write(dir.join("lib.rs"), LIB), "writing lib.rs")?;
    run(
        "rustc",
        command(tools.rustc, dir)
            .args(flags)
            .args(["-C", "debuginfo=line-tables-only", "-C", "codegen-units=1"])
            .args(["--emit", "asm=lib.s", "lib.rs"]),
    )?;
    let raw = io(std::fs::read_to_string(dir.join("lib.s")), "reading lib.s")?;
    check_assembly(tools, dir, &strip_prefalign(&raw))
}

fn hand_written(tools: &Tools<'_>, label: &str) -> Result<Tally, Failure> {
    let work = workspace(label)?;
    check_assembly(tools, &work.0, HAND)
}

fn runnable() -> Option<bool> {
    let require = require_from(std::env::var(REQUIRE).ok().as_deref());
    match gate(environment(), require) {
        Some(reason) => {
            report_skip(&reason, &mut std::io::stderr());
            None
        }
        None => Some(require),
    }
}

fn accept(what: &str, tally: &Tally) {
    assert!(enough(tally), "{what}: too little compared: {tally:?}");
}

#[test]
fn rows_agree_with_the_line_table_llvm_builds_from_the_same_assembly() {
    let Some(require) = runnable() else { return };
    for flags in BUILDS {
        let label = flags.join("").replace(['-', ' ', '='], "");
        let what = format!("{flags:?}");
        let outcome = cross_check(&SYSTEM, &label, flags);
        let tally = match settle(&what, outcome, require) {
            Ok(tally) => tally,
            Err(reason) => return report_skip(&reason, &mut std::io::stderr()),
        };
        eprintln!("asm_dwarf_crosscheck {flags:?}: {tally:?}");
    }
}

#[test]
fn a_hand_written_listing_with_sections_and_pending_locations_agrees_with_llvm() {
    let Some(require) = runnable() else { return };
    let outcome = hand_written(&SYSTEM, "hand");
    let tally = match settle("the hand-written listing", outcome, require) {
        Ok(tally) => tally,
        Err(reason) => return report_skip(&reason, &mut std::io::stderr()),
    };
    assert_eq!(
        tally,
        Tally {
            expected: 6,
            compared: 6,
            rows: 14,
            with_loc: 11
        }
    );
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
    let (paths, seqs) = line_table(DWARF).unwrap();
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
    let (_, seqs) = line_table(old).unwrap();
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
    let (paths, seqs) = line_table("not a row\nLine table prologue:\n").unwrap();
    assert!(
        paths.is_empty() && seqs.is_empty(),
        "lines of no interest are left alone"
    );
}

#[test]
fn an_address_is_placed_by_the_last_row_at_or_before_it() {
    let (paths, seqs) = line_table(DWARF).unwrap();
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
";

const CANNED_DWARF: &str = "\
include_directories[  1] = \"/w\"
file_names[  1]:
           name: \"lib.rs\"
      dir_index: 1
Address            Line   Column File   ISA Discriminator OpIndex Flags
------------------ ------ ------ ------ --- ------------- ------- -------------
0x0000000000001020      5      0      1   0             0       0  is_stmt
0x0000000000001021      6      3      1   0             0       0  is_stmt prologue_end
0x0000000000001030      0      3      1   0             0       0 
0x0000000000001040      0      3      1   0             0       0  end_sequence
";

const CANNED_OBJDUMP: &str = "\
x.so:     file format elf64-x86-64

Disassembly of section .plt:

0000000000001010 <_Unwind_Resume@plt-0x10>:
    1010:\tpush   0x2fea(%rip)

0000000000001012 <_Unwind_Resume@plt>:
    1012:\tjmp    *0x2fea(%rip)

Disassembly of section .text:

0000000000001020 <go>:
    1020:\tpush   %rbp
    1021:\tmov    %rsp,%rbp
    1024:\tnopl   0x0(%rax)
    1030:\tret
";

fn canned() -> (Instructions, Sequences, FileTable) {
    let (paths, seqs) = line_table(CANNED_DWARF).unwrap();
    (disassembly(CANNED_OBJDUMP), seqs, paths)
}

fn disagreement(result: Result<Tally, Failure>) -> String {
    match result {
        Err(Failure::Disagreement(message)) => message,
        other => panic!("expected a disagreement, got {other:?}"),
    }
}

#[test]
fn the_rows_of_a_symbol_are_compared_with_llvms_table() {
    let (insns, seqs, paths) = canned();
    let listing = parse(ASM);
    let tally = compare(&listing, &insns, &seqs, &paths).unwrap();
    assert_eq!(
        tally,
        Tally {
            expected: 1,
            compared: 1,
            rows: 3,
            with_loc: 3
        },
        "the nop is not compared, the linker's plt entries are not symbols of ours"
    );
}

#[test]
fn a_disagreement_is_reported_with_both_places() {
    let (insns, seqs, paths) = canned();
    let wrong = ASM.replace(".loc 1 6 3 prologue_end", ".loc 1 6 4 prologue_end");
    let err = disagreement(compare(&parse(&wrong), &insns, &seqs, &paths));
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
    let err = disagreement(compare(&parse(&stmt), &insns, &seqs, &paths));
    assert!(err.contains("6, 3, false"), "{err}");
}

#[test]
fn a_symbol_with_another_number_of_instructions_is_a_disagreement() {
    let (insns, seqs, paths) = canned();
    let longer = ASM.replace("\tretq\n", "\tretq\n\tretq\n");
    let err = disagreement(compare(&parse(&longer), &insns, &seqs, &paths));
    assert_eq!(err, "go: we have 4 instructions, objdump has 3");
    let shorter = ASM.replace("\tmovq %rsp, %rbp\n", "");
    let err = disagreement(compare(&parse(&shorter), &insns, &seqs, &paths));
    assert_eq!(err, "go: we have 2 instructions, objdump has 3");
}

#[test]
fn a_symbol_only_one_side_lists_is_a_disagreement() {
    let (insns, seqs, paths) = canned();
    let extra = format!("{ASM}other:\n\tretq\n");
    let err = disagreement(compare(&parse(&extra), &insns, &seqs, &paths));
    assert_eq!(
        err,
        "other: our listing has instructions under it, objdump's has no such symbol"
    );
    let fewer = parse("go:\n\tnop\n");
    let err = disagreement(compare(&fewer, &insns, &seqs, &paths));
    assert_eq!(
        err,
        "go: objdump has instructions under it, our listing has none"
    );
    let nops_only = format!("{ASM}pad:\n\tnop\n");
    assert!(
        compare(&parse(&nops_only), &insns, &seqs, &paths).is_ok(),
        "a symbol of padding only is not a symbol"
    );
    let padded = disassembly(&format!(
        "{CANNED_OBJDUMP}\n0000000000001050 <pad>:\n    1050:\tnop\n    1051:\tnopl   0x0(%rax)\n"
    ));
    assert!(padded.contains_key("pad"));
    assert!(
        compare(&parse(ASM), &padded, &seqs, &paths).is_ok(),
        "nor is one of objdump's"
    );
}

fn many(symbols: usize) -> (String, Instructions, Sequences, FileTable) {
    let mut asm = "\t.file 1 \"/w\" \"lib.rs\"\n".to_string();
    let mut objdump = String::new();
    let mut table = String::from(
        "include_directories[  1] = \"/w\"\nfile_names[  1]:\n name: \"lib.rs\"\n dir_index: 1\n",
    );
    for i in 0..symbols {
        let addr = 0x1000 + 0x10 * i;
        asm += &format!("f{i}:\n\t.loc 1 {} 1\n\tretq\n", 10 + i);
        objdump += &format!("{addr:016x} <f{i}>:\n    {addr:x}:\tret\n");
        table += &format!("0x{addr:016x} {} 1 1 0 0 0 is_stmt\n", 10 + i);
    }
    let end = 0x1000 + 0x10 * symbols;
    table += &format!("0x{end:016x} 1 1 1 0 0 0 is_stmt end_sequence\n");
    let (paths, seqs) = line_table(&table).unwrap();
    (asm, disassembly(&objdump), seqs, paths)
}

#[test]
fn every_symbol_is_compared_not_only_the_first_ones() {
    let (asm, insns, seqs, paths) = many(6);
    let tally = compare(&parse(&asm), &insns, &seqs, &paths).unwrap();
    assert_eq!(
        tally,
        Tally {
            expected: 6,
            compared: 6,
            rows: 6,
            with_loc: 6
        }
    );
    for k in 0..6 {
        let moved = asm.replace(
            &format!("f{k}:\n\t.loc 1 {} 1", 10 + k),
            &format!("f{k}:\n\t.loc 1 {} 2", 10 + k),
        );
        let err = disagreement(compare(&parse(&moved), &insns, &seqs, &paths));
        assert!(err.starts_with(&format!("f{k}: asm line")), "{k}: {err}");
        let longer = asm.replace(
            &format!("f{k}:\n\t.loc 1 {} 1\n\tretq\n", 10 + k),
            &format!("f{k}:\n\t.loc 1 {} 1\n\tretq\n\tretq\n", 10 + k),
        );
        let err = disagreement(compare(&parse(&longer), &insns, &seqs, &paths));
        assert!(err.starts_with(&format!("f{k}: we have 2")), "{k}: {err}");
    }
}

#[test]
fn rows_without_a_location_count_as_such() {
    let (insns, _, _) = canned();
    let listing = parse("go:\n\tpushq %rbp\n\tmovq %rsp, %rbp\n\tretq\n");
    let tally = compare(&listing, &insns, &Vec::new(), &BTreeMap::new()).unwrap();
    assert_eq!(
        tally,
        Tally {
            expected: 1,
            compared: 1,
            rows: 3,
            with_loc: 0
        }
    );
    let (_, seqs, paths) = canned();
    let err = disagreement(compare(&listing, &insns, &seqs, &paths));
    assert!(err.contains("ours None"), "{err}");
}

#[test]
fn enough_is_every_symbol_of_objdump_and_half_of_the_rows_placed() {
    let t = |expected, compared, rows, with_loc| {
        enough(&Tally {
            expected,
            compared,
            rows,
            with_loc,
        })
    };
    assert!(t(4, 4, 40, 20));
    assert!(t(1, 1, 1, 1));
    assert!(t(1, 1, 2, 1));
    assert!(!t(1, 1, 3, 1), "under half placed");
    assert!(!t(4, 3, 40, 40), "a symbol of objdump's was not compared");
    assert!(!t(3, 4, 40, 40), "more compared than expected");
    assert!(!t(0, 0, 0, 0), "nothing compared");
    assert!(!t(2, 2, 1, 1), "a symbol without rows");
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
fn the_host_and_the_tools_are_what_the_gate_and_the_pipeline_say() {
    assert_eq!(
        host_ok(),
        std::env::consts::ARCH == "x86_64" && std::env::consts::OS == "linux"
    );
    assert_eq!(
        environment().is_ok(),
        host_ok() && TOOLS.iter().all(|t| tool(t))
    );
    assert!(!tool("marigold-no-such-tool-for-the-cross-check"));
    let used = [
        SYSTEM.rustc,
        SYSTEM.mc,
        SYSTEM.ld,
        SYSTEM.dwarfdump,
        SYSTEM.objdump,
    ];
    let names: Vec<&str> = used.iter().map(|p| p[0]).collect();
    assert_eq!(names, TOOLS, "the gate checks the tools the pipeline runs");
    assert!(used.iter().all(|p| p.len() == 1));
}

#[cfg(unix)]
#[test]
fn a_tool_that_exists_is_found() {
    assert!(tool("sh"));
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

#[test]
fn text_llvm_dwarfdump_did_not_print_before_is_an_error_naming_the_line() {
    let bad = [
        "include_directories[  1] = /unquoted",
        "include_directories[ x] = \"/w\"",
        "include_directories[  1 \"/w\"",
        "file_names[  x]:",
        "name: \"orphan.rs\"",
        "dir_index: 1",
        "0xnothex 1 2 3",
        "0x0000000000001020 x 0 1",
        "0x10 7",
    ];
    for line in bad {
        let err = line_table(&format!("{line}\n")).unwrap_err();
        assert!(err.contains(&format!("{line:?}")), "{line}: {err}");
        assert!(err.starts_with("llvm-dwarfdump printed a line"), "{err}");
    }
    let err = line_table("file_names[  1]:\n name: \"a.rs\"\n dir_index: two\n").unwrap_err();
    assert!(err.contains("dir_index: two"), "{err}");
    assert!(line_table("").unwrap().1.is_empty());
}

#[test]
fn the_outcomes_of_the_cross_check_are_settled_by_who_is_at_fault() {
    let enough = || Tally {
        expected: 1,
        compared: 1,
        rows: 1,
        with_loc: 1,
    };
    for require in [false, true] {
        assert_eq!(settle("build", Ok(enough()), require), Ok(enough()));
    }
    let skipped = settle("build", Err(Failure::Tool("llvm-mc failed".into())), false);
    assert_eq!(skipped, Err("build: llvm-mc failed".to_string()));
}

#[test]
#[should_panic(
    expected = "T8_REQUIRE_LLVM is set and a tool failed on build: llvm-mc failed (1): boom"
)]
fn a_tool_that_fails_is_an_error_when_the_cross_check_is_required() {
    let _ = settle(
        "build",
        Err(Failure::Tool("llvm-mc failed (1): boom".into())),
        true,
    );
}

#[test]
#[should_panic(expected = "build: go: we have 3 instructions, objdump has 4")]
fn a_disagreement_is_an_error_whether_or_not_the_cross_check_is_required() {
    let _ = settle(
        "build",
        Err(Failure::Disagreement(
            "go: we have 3 instructions, objdump has 4".into(),
        )),
        false,
    );
}

#[test]
#[should_panic(expected = "build: go: we have 3 instructions, objdump has 4")]
fn a_disagreement_is_an_error_when_the_cross_check_is_required() {
    let _ = settle(
        "build",
        Err(Failure::Disagreement(
            "go: we have 3 instructions, objdump has 4".into(),
        )),
        true,
    );
}

#[test]
#[should_panic(expected = "[\"-O\"]: too little compared: Tally { expected: 2, compared: 1,")]
fn a_tally_that_is_not_enough_is_a_failure() {
    accept(
        "[\"-O\"]",
        &Tally {
            expected: 2,
            compared: 1,
            rows: 1,
            with_loc: 1,
        },
    );
}

#[test]
#[should_panic(expected = "build: too little compared")]
fn a_checked_build_that_compared_too_little_is_a_failure() {
    let _ = settle("build", Ok(Tally::default()), false);
}

#[test]
fn a_tally_that_is_enough_is_accepted() {
    accept(
        "build",
        &Tally {
            expected: 1,
            compared: 1,
            rows: 1,
            with_loc: 1,
        },
    );
}

#[test]
fn a_stale_work_directory_is_emptied_first() {
    let stale = work_path("stale-dir");
    std::fs::create_dir_all(&stale).unwrap();
    std::fs::write(stale.join("left-over.txt"), "x").unwrap();
    let work = workspace("stale-dir").unwrap();
    assert!(work.0.is_dir());
    assert!(!work.0.join("left-over.txt").exists());
}

#[cfg(unix)]
mod stubs {
    use super::*;

    fn cat(into: &str, text: &str) -> String {
        format!("cat {into}<<'STUB_END'\n{text}STUB_END\n")
    }

    fn broken(name: &str) -> String {
        format!("echo 'boom from {name}: unknown directive' >&2\nexit 3\n")
    }

    type Break = fn(&mut Scripts, String);

    struct Scripts {
        rustc: String,
        mc: String,
        ld: String,
        dwarfdump: String,
        objdump: String,
    }

    impl Scripts {
        fn agreeing() -> Scripts {
            Scripts {
                rustc: cat("> lib.s ", ASM),
                mc: ": > x.o\n".to_string(),
                ld: ": > x.so\n".to_string(),
                dwarfdump: cat("", CANNED_DWARF),
                objdump: cat("", CANNED_OBJDUMP),
            }
        }

        fn run(&self, label: &str) -> Result<Tally, Failure> {
            let of = |script: &String| -> Vec<String> {
                vec![
                    "sh".to_string(),
                    "-c".to_string(),
                    script.clone(),
                    "--".to_string(),
                ]
            };
            let owned = [
                of(&self.rustc),
                of(&self.mc),
                of(&self.ld),
                of(&self.dwarfdump),
                of(&self.objdump),
            ];
            let view: Vec<Vec<&str>> = owned
                .iter()
                .map(|p| p.iter().map(String::as_str).collect())
                .collect();
            let tools = Tools {
                rustc: &view[0],
                mc: &view[1],
                ld: &view[2],
                dwarfdump: &view[3],
                objdump: &view[4],
            };
            cross_check(&tools, label, &[])
        }
    }

    #[test]
    fn stub_tools_that_agree_give_a_tally() {
        let tally = Scripts::agreeing().run("stub-agree").unwrap();
        assert_eq!(
            tally,
            Tally {
                expected: 1,
                compared: 1,
                rows: 3,
                with_loc: 3
            }
        );
        assert!(enough(&tally));
    }

    #[test]
    fn stub_tools_that_disagree_give_a_disagreement_naming_the_symbol() {
        let mut scripts = Scripts::agreeing();
        scripts.objdump = cat(
            "",
            &CANNED_OBJDUMP.replace("1030:\tret", "1030:\tret\n    1031:\tret"),
        );
        let err = disagreement(scripts.run("stub-disagree"));
        assert_eq!(err, "go: we have 3 instructions, objdump has 4");
        let outcome = scripts.run("stub-disagree-again");
        let caught = std::panic::catch_unwind(|| settle("build", outcome, false));
        assert!(caught.is_err(), "not a skip, even when not required");
    }

    #[test]
    fn a_tool_that_fails_is_a_tool_problem_naming_the_tool_and_its_stderr() {
        let stages: [(&str, Break); 5] = [
            ("rustc", |s, b| s.rustc = b),
            ("llvm-mc", |s, b| s.mc = b),
            ("ld", |s, b| s.ld = b),
            ("llvm-dwarfdump", |s, b| s.dwarfdump = b),
            ("objdump", |s, b| s.objdump = b),
        ];
        for (name, set) in stages {
            let mut scripts = Scripts::agreeing();
            set(&mut scripts, broken(name));
            let label = format!("stub-broken-{name}");
            let Err(Failure::Tool(message)) = scripts.run(&label) else {
                panic!("{name}: a failing tool is a tool problem");
            };
            assert!(
                message.starts_with(&format!("{name} failed (")),
                "{message}"
            );
            assert!(message.contains("exit status: 3"), "{message}");
            assert!(
                message.ends_with(&format!("boom from {name}: unknown directive")),
                "{message}"
            );
            let skipped = settle("build", Err(Failure::Tool(message.clone())), false);
            assert_eq!(skipped, Err(format!("build: {message}")));
            let skip = skip_message(&skipped.unwrap_err());
            assert!(skip.contains("unknown directive"), "{skip}");
        }
    }

    #[test]
    fn a_tool_that_cannot_be_started_is_a_tool_problem() {
        let work = workspace("stub-no-such-program").unwrap();
        let err = run(
            "llvm-mc",
            &mut command(&["marigold-no-such-program-for-the-cross-check"], &work.0),
        )
        .unwrap_err();
        let Failure::Tool(message) = err else {
            panic!("a tool problem")
        };
        assert!(message.starts_with("llvm-mc could not run: "), "{message}");
    }

    #[test]
    fn dwarfdump_text_that_cannot_be_read_is_a_tool_problem_naming_the_line() {
        let mut scripts = Scripts::agreeing();
        scripts.dwarfdump = cat("", "include_directories[  1] = /unquoted\n");
        let Err(Failure::Tool(message)) = scripts.run("stub-odd-dump") else {
            panic!("odd text is a tool problem");
        };
        assert!(
            message.contains("include_directories[  1] = /unquoted"),
            "{message}"
        );
    }

    #[test]
    fn the_work_directory_is_removed_however_the_run_ends() {
        let label = "stub-cleanup-ok";
        assert!(Scripts::agreeing().run(label).is_ok());
        assert!(!work_path(label).exists());
        let mut failing = Scripts::agreeing();
        failing.ld = broken("ld");
        let label = "stub-cleanup-failure";
        assert!(failing.run(label).is_err());
        assert!(!work_path(label).exists());
        let label = "stub-cleanup-disagreement";
        let mut differing = Scripts::agreeing();
        differing.objdump = cat("", &CANNED_OBJDUMP.replace("ret", "ret\n    1031:\tret"));
        assert!(differing.run(label).is_err());
        assert!(!work_path(label).exists());
    }

    #[test]
    fn the_work_directory_exists_while_the_tools_run() {
        let mut scripts = Scripts::agreeing();
        scripts.mc =
            "test -f lib.rs && test -f marigold_fns.rs && test -f x.s && : > x.o\n".to_string();
        assert!(scripts.run("stub-inputs").is_ok());
        let mut empty = Scripts::agreeing();
        empty.mc =
            "test -f lib.rs && test -f marigold_fns.rs && test -f x.s && exit 7\n".to_string();
        let Err(Failure::Tool(message)) = empty.run("stub-inputs-seen") else {
            panic!("the stub fails on purpose");
        };
        assert!(
            message.contains("exit status: 7"),
            "the inputs were in place: {message}"
        );
    }
}

#[cfg(unix)]
mod required_mode_end_to_end {
    use super::*;

    const E2E: [&str; 2] = [
        "rows_agree_with_the_line_table_llvm_builds_from_the_same_assembly",
        "a_hand_written_listing_with_sections_and_pending_locations_agrees_with_llvm",
    ];

    fn rerun(test: &str, require: &str, path: &str) -> (bool, String) {
        let out = Command::new(std::env::current_exe().unwrap())
            .args(["--exact", test, "--nocapture", "--test-threads=1"])
            .env(REQUIRE, require)
            .env("PATH", path)
            .output()
            .unwrap();
        (
            out.status.success(),
            String::from_utf8_lossy(&out.stderr).into_owned()
                + &String::from_utf8_lossy(&out.stdout),
        )
    }

    fn on_path(name: &str) -> Option<PathBuf> {
        let path = std::env::var_os("PATH")?;
        std::env::split_paths(&path)
            .map(|dir| dir.join(name))
            .find(|candidate| candidate.is_file())
    }

    #[test]
    fn the_switch_decides_between_a_skip_and_a_failure_for_a_missing_tool() {
        for test in E2E {
            let (ok, text) = rerun(test, "1", "");
            assert!(!ok, "{test}: {text}");
            assert!(
                text.contains("T8_REQUIRE_LLVM is set and the cross-check cannot run"),
                "{test}: {text}"
            );
            for off in ["", "0"] {
                let (ok, text) = rerun(test, off, "");
                assert!(ok, "{test}: {text}");
                assert!(
                    text.contains("SKIP asm_dwarf_crosscheck:"),
                    "{test}: {text}"
                );
            }
        }
    }

    #[test]
    fn the_switch_decides_between_a_skip_and_a_failure_for_a_tool_that_fails() {
        if runnable().is_none() {
            return;
        }
        let work = workspace("required-mode-stub").unwrap();
        let bin = work.0.join("bin");
        io(std::fs::create_dir_all(&bin), "the stub directory").unwrap();
        let failing = on_path("false").expect("a program that always exits with 1");
        std::os::unix::fs::symlink(failing, bin.join("llvm-mc")).unwrap();
        let path = format!(
            "{}:{}",
            bin.display(),
            std::env::var("PATH").unwrap_or_default()
        );
        for test in E2E {
            let (ok, text) = rerun(test, "1", &path);
            assert!(!ok, "{test}: {text}");
            assert!(
                text.contains("T8_REQUIRE_LLVM is set and a tool failed on"),
                "{test}: {text}"
            );
            assert!(
                text.contains("llvm-mc failed (exit status: 1)"),
                "{test}: {text}"
            );
            let (ok, text) = rerun(test, "", &path);
            assert!(ok, "{test}: {text}");
            assert!(
                text.contains("SKIP asm_dwarf_crosscheck:"),
                "{test}: {text}"
            );
            assert!(
                text.contains("llvm-mc failed (exit status: 1)"),
                "{test}: {text}"
            );
        }
    }
}
