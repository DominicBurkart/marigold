use marigold_grammar::asm::{parse, AsmListing, AsmRow};
use std::collections::BTreeMap;
use std::path::PathBuf;
use std::process::Command;

const REQUIRE: &str = "T8_REQUIRE_LLVM";
const TOOLS: [&str; 5] = ["rustc", "llvm-mc", "ld", "llvm-dwarfdump", "objdump"];

fn require_from(value: Option<&str>) -> bool {
    unimplemented!("T8 slice 3: red stub")
}

fn missing(present: &dyn Fn(&str) -> bool, host_ok: bool) -> Result<(), String> {
    unimplemented!("T8 slice 3: red stub")
}

fn gate(environment: Result<(), String>, require: bool) -> Option<String> {
    unimplemented!("T8 slice 3: red stub")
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
    unimplemented!("T8 slice 3: red stub")
}

fn line_table(dump: &str) -> (BTreeMap<usize, String>, Sequences) {
    unimplemented!("T8 slice 3: red stub")
}

fn disassembly(dump: &str) -> Instructions {
    unimplemented!("T8 slice 3: red stub")
}

fn is_nop(text: &str) -> bool {
    unimplemented!("T8 slice 3: red stub")
}

fn lookup(seqs: &Sequences, paths: &BTreeMap<usize, String>, addr: u64) -> Option<Place> {
    unimplemented!("T8 slice 3: red stub")
}

fn same_place(want: &Option<Place>, got: &Option<Place>) -> bool {
    unimplemented!("T8 slice 3: red stub")
}

#[derive(Debug, Default, PartialEq, Eq)]
struct Tally {
    compared: usize,
    rows: usize,
    with_loc: usize,
}

fn enough(t: &Tally) -> bool {
    unimplemented!("T8 slice 3: red stub")
}

fn compare(
    listing: &AsmListing<'_>,
    insns: &Instructions,
    seqs: &Sequences,
    paths: &BTreeMap<usize, String>,
) -> Result<Tally, String> {
    unimplemented!("T8 slice 3: red stub")
}

const LIB: &str = "#![crate_type = \"lib\"]\ninclude!(\"marigold_fns.rs\");\n#[no_mangle]\n#[inline(never)]\npub fn go(v: Vec<u32>) -> usize { v.iter().map(|x| greet(*x)).filter(|n| n % 2 == 0).sum() }\n#[no_mangle]\n#[inline(never)]\npub fn dup(v: &[u32]) -> Vec<String> { v.iter().map(|x| format!(\"{x}\")).collect() }\n";

struct Work(PathBuf);

impl Drop for Work {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn cross_check(flags: &[&str]) -> Result<Tally, String> {
    unimplemented!("T8 slice 3: red stub")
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
        eprintln!("SKIP asm_dwarf_crosscheck: {reason}; set {REQUIRE}=1 to make this a failure");
        return;
    }
    for flags in [&["-O"][..], &["-C", "opt-level=0"][..]] {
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
    assert_eq!(insns["a::b"], [(0x1030, "ret".to_string())]);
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
