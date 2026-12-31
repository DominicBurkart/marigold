"""Hand-authored adversarial cases for the assembly parser. EXPECTATIONS ARE WRITTEN BY HAND
from the assembler rules (checked with llvm-mc where in doubt), not computed by any parser.
Output: marigold-grammar/tests/fixtures/asm/adversarial.json.

Row expectation: [text, symbol_name_or_null, loc_or_null]; loc = [file_id, line, column, flags]
with flags a dict of the non-default fields (is_stmt defaults to true).
"""
import json, os
H = "0123456789abcdef0123456789abcdef"
cases = []


def case(name, inp, rows=None, files=None, symbols=None, stats=None, notes=None, dialect="gas", why=""):
    c = dict(name=name, why=why, input=inp, rows=rows or [], files=files or {}, symbols=symbols or [], stats=stats or {}, dialect=dialect)
    if notes is not None:
        c["notes"] = notes
    cases.append(c)


def L(f, l, c, **fl):
    return [f, l, c, fl]


F = "\t.file\t"
LOC = "\t.loc\t"

case("file_split_form", F + '1 "/work" "src/a.rs"\n' + LOC + '1 7 3\n\tretq\n',
     rows=[["retq", None, L(1, 7, 3)]], files={"1": ["/work/src/a.rs", None]}, why="dir + name are joined with /")
case("file_single_string", F + '2 "/abs/b.rs"\n', files={"2": ["/abs/b.rs", None]})
case("file_md5_upper_is_lowered", F + '3 "/w" "c.rs" md5 0x' + H.upper() + '\n', files={"3": ["/w/c.rs", H]})
case("file_md5_inside_source_string_is_not_a_checksum", F + '4 "/w" "d.rs" source "md5 0x' + H + '"\n', files={"4": ["/w/d.rs", None]},
     why="the real checksum comes before `source`; text inside a quoted string is not a token")
case("file_md5_then_source_with_escaped_quote", F + '5 "/w" "e.rs" md5 0x' + H + ' source "a \\" md5 0x' + "f" * 32 + '"\n', files={"5": ["/w/e.rs", H]})
case("file_md5_inside_quoted_source_with_spaces", F + '4 "/w" "d.rs" source "x md5 0x' + H + ' y"\n', files={"4": ["/w/d.rs", None]}, why="a checksum-looking token inside the quoted source text is text")
case("file_md5_keyword_must_be_exact", F + '4 "/w" "d.rs" xmd5 0x' + H + ' md5x 0x' + H + '\n', files={"4": ["/w/d.rs", None]})
case("file_md5_after_source_and_first_md5_wins", F + '4 "/w" "d.rs" source "s" md5 0x' + H + ' md5 0x' + "f" * 32 + '\n', files={"4": ["/w/d.rs", H]})
case("file_md5_wrong_length", F + '6 "/w" "f.rs" md5 0x' + H[:31] + '\n', files={"6": ["/w/f.rs", None]})
case("file_md5_not_hex", F + '6 "/w" "f.rs" md5 0x' + "g" * 32 + '\n', files={"6": ["/w/f.rs", None]})
case("file_module_name_form_is_ignored", F + '"mgasm.b4715e62-cgu.0"\n', stats={"bad_files": 0}, why=".file with only a string names the module, not a file entry")
case("file_quoted_spaces", F + '7 "/my dir/sub dir" "a b.rs"\n', files={"7": ["/my dir/sub dir/a b.rs", None]})
case("file_escapes_quote_backslash_tab", F + '8 "/w" "a\\"b\\\\c\\td.rs"\n', files={"8": ["/w/a\"b\\c\td.rs", None]})
case("file_octal_escapes_decode_utf8", F + '9 "/w" "caf\\303\\251.rs"\n', files={"9": ["/w/caf\u00e9.rs", None]}, why="LLVM escapes non-ASCII bytes as octal")
case("file_raw_unicode", F + '10 "/\u00fc\u65e5" "\u00f6\U0001F642.rs"\n', files={"10": ["/\u00fc\u65e5/\u00f6\U0001F642.rs", None]})
case("file_windows_dir_joined_with_backslash", F + '11 "C:\\\\dir\\\\sub" "x.rs"\n', files={"11": ["C:\\dir\\sub\\x.rs", None]})
case("file_windows_absolute_name_wins", F + '12 "C:\\\\dir" "D:\\\\other\\\\x.rs"\n', files={"12": ["D:\\other\\x.rs", None]})
case("file_absolute_name_with_dir", F + '13 "/dir" "/abs/x.rs"\n', files={"13": ["/abs/x.rs", None]})
case("file_dir_trailing_slash", F + '14 "/dir/" "x.rs"\n', files={"14": ["/dir/x.rs", None]})
case("file_empty_dir", F + '15 "" "x.rs"\n', files={"15": ["x.rs", None]})
case("file_id_zero_dwarf5", F + '0 "/w" "root.rs"\n', files={"0": ["/w/root.rs", None]})
case("file_id_u32_max", F + '4294967295 "/w" "z.rs"\n' + LOC + '4294967295 1 1\n\tnop\n', rows=[["nop", None, L(4294967295, 1, 1)]], files={"4294967295": ["/w/z.rs", None]},
     why="ids are keys, never indexes: no allocation proportional to the id")
case("file_id_overflow_is_bad", F + '4294967296 "/w" "z.rs"\n', stats={"bad_files": 1}, notes=["bad_file"])
case("file_id_not_a_number", F + 'x "/w" "z.rs"\n' + F + '-1 "/w" "z.rs"\n', stats={"bad_files": 2}, notes=["bad_file", "bad_file"])
case("file_unterminated_string", F + '1 "/w" "a.rs\n\tnop\n', rows=[["nop", None, None]], stats={"bad_files": 1}, notes=["bad_file"])
case("file_redefinition_same_path_is_quiet", F + '1 "/w" "a.rs"\n' + F + '1 "/w" "a.rs"\n', files={"1": ["/w/a.rs", None]}, stats={"conflicting_files": 0}, notes=[])
case("file_redefinition_conflict_keeps_first", F + '1 "/w" "a.rs"\n' + F + '1 "/w" "b.rs"\n', files={"1": ["/w/a.rs", None]}, stats={"conflicting_files": 1}, notes=["conflicting_file"])
case("file_defined_after_use_resolves", LOC + '1 5 5\n\tretq\n' + F + '1 "/w" "late.rs"\n', rows=[["retq", None, L(1, 5, 5)]], files={"1": ["/w/late.rs", None]},
     why="ids are looked up after the whole text is read; the row keeps the number")
case("loc_id_missing_from_table_keeps_number", LOC + '77 5 5\n\tretq\n', rows=[["retq", None, L(77, 5, 5)]], files={})
case("loc_basic_and_run_until_next", F + '1 "/w" "a.rs"\nf:\n' + LOC + '1 1 1\n\tnop\n\tnop\n' + LOC + '1 2 2\n\tnop\n',
     rows=[["nop", "f", L(1, 1, 1)], ["nop", "f", L(1, 1, 1)], ["nop", "f", L(1, 2, 2)]], files={"1": ["/w/a.rs", None]}, symbols=["f"])
case("loc_flags_any_order", LOC + '1 2 3 is_stmt 0 prologue_end discriminator 4\n\tnop\n', rows=[["nop", None, L(1, 2, 3, is_stmt=False, prologue_end=True, discriminator=4)]])
case("loc_flags_epilogue_basic_block_isa", LOC + '1 2 3 epilogue_begin basic_block isa 2\n\tnop\n', rows=[["nop", None, L(1, 2, 3, epilogue_begin=True, basic_block=True, isa=2)]])
case("loc_is_stmt_and_isa_are_sticky_others_are_not",
     LOC + '1 1 1 is_stmt 0 isa 3 prologue_end discriminator 9\n\tnop\n' + LOC + '1 2 2\n\tnop\n' + LOC + '1 3 3 is_stmt 1\n\tnop\n',
     rows=[["nop", None, L(1, 1, 1, is_stmt=False, isa=3, prologue_end=True, discriminator=9)],
           ["nop", None, L(1, 2, 2, is_stmt=False, isa=3)],
           ["nop", None, L(1, 3, 3, isa=3)]])
case("loc_is_stmt_is_global_across_sections",
     '\t.section\t.text.a,"ax",@progbits\na:\n' + LOC + '1 1 1 is_stmt 0\n\tnop\n\t.section\t.text.b,"ax",@progbits\nb:\n' + LOC + '1 2 2\n\tnop\n',
     rows=[["nop", "a", L(1, 1, 1, is_stmt=False)], ["nop", "b", L(1, 2, 2, is_stmt=False)]], symbols=["a", "b"],
     why="the assembler's is_stmt state does not reset at a function; a trimmed fixture must keep it explicit")
case("loc_without_column", LOC + '1 9\n\tnop\n', rows=[["nop", None, L(1, 9, 0)]])
case("loc_trailing_comments", LOC + '1 9 2 # why\n\tnop\n' + LOC + '1 9 // why\n\tnop\n' + LOC + '1 9 4 prologue_end // x\n\tnop\n',
     rows=[["nop", None, L(1, 9, 2)], ["nop", None, L(1, 9, 0)], ["nop", None, L(1, 9, 4, prologue_end=True)]])
case("loc_trailing_arm_and_darwin_comments_hide_flags", LOC + '1 9 2 ; is_stmt 0\n\tnop\n' + LOC + '1 9 3 @ is_stmt 0 prologue_end\n\tnop\n' + LOC + '1 9 @ isa 3\n\tnop\n',
     rows=[["nop", None, L(1, 9, 2)], ["nop", None, L(1, 9, 3)], ["nop", None, L(1, 9, 0)]], why="clang output on arm, riscv and darwin writes comments after the flags")
case("loc_view_operand_is_skipped", LOC + '1 2 3 view .LVU1 is_stmt 0\n\tnop\n', rows=[["nop", None, L(1, 2, 3, is_stmt=False)]])
case("loc_line_zero_with_column", LOC + '1 0 9\n\tnop\n', rows=[["nop", None, L(1, 0, 9)]], why="reported as is; the mapper decides line 0 means compiler-generated")
case("loc_bad_forms_are_ignored_and_previous_stays",
     LOC + '1 5 5\n\tnop\n' + LOC + '1 -3 2\n\tnop\n' + LOC + '0x1 2 3\n\tnop\n' + LOC + '1\n\tnop\n' + LOC + '1 2 99999999999\n\tnop\n',
     rows=[["nop", None, L(1, 5, 5)]] * 5, stats={"bad_locs": 4, "locs": 1}, notes=["bad_loc"] * 4,
     why="an invalid .loc changes nothing: the instruction after it keeps the earlier location")
case("loc_overridden_before_any_instruction", LOC + '1 1 1\n' + LOC + '1 2 2\n\tnop\n', rows=[["nop", None, L(1, 2, 2)]], stats={"locs": 2})
case("loc_survives_labels_and_directives", LOC + '1 4 4\n.LBB0_1:\n\t.cfi_def_cfa_offset 16\n\t.p2align 4\n\tnop\n', rows=[["nop", None, L(1, 4, 4)]])
case("instructions_before_any_loc_have_none", 'f:\n\tpushq\t%rbp\n' + LOC + '1 1 1\n\tnop\n', rows=[["pushq\t%rbp", "f", None], ["nop", "f", L(1, 1, 1)]], symbols=["f"])
case("section_switch_isolates_loc",
     '\t.section\t.text.a,"ax",@progbits\na:\n' + LOC + '1 1 1\n\tnop\n\t.section\t.text.b,"ax",@progbits\nb:\n\tnop\n',
     rows=[["nop", "a", L(1, 1, 1)], ["nop", "b", None]], symbols=["a", "b"], why="a function with no .loc of its own gets none")
case("returning_to_a_section_resumes_its_loc_and_symbol",
     '\t.section\t.text.a,"ax",@progbits\na:\n' + LOC + '1 1 1\n\tnop\n\t.section\t.rodata,"a",@progbits\nd:\n\t.quad 1\n\t.section\t.text.a,"ax",@progbits\n\tnop\n',
     rows=[["nop", "a", L(1, 1, 1)], ["nop", "a", L(1, 1, 1)]], symbols=["a", "d"])
case("pushsection_popsection",
     '\t.section\t.text.a,"ax",@progbits\na:\n' + LOC + '1 1 1\n\tnop\n\t.pushsection\t.text.b,"ax",@progbits\nb:\n' + LOC + '1 2 2\n\tnop\n\t.popsection\n\tnop\n',
     rows=[["nop", "a", L(1, 1, 1)], ["nop", "b", L(1, 2, 2)], ["nop", "a", L(1, 1, 1)]], symbols=["a", "b"])
case("previous_swaps_back",
     '\t.section\t.text.a,"ax",@progbits\na:\n' + LOC + '1 1 1\n\tnop\n\t.section\t.text.b,"ax",@progbits\nb:\n' + LOC + '1 2 2\n\tnop\n\t.previous\n\tnop\n',
     rows=[["nop", "a", L(1, 1, 1)], ["nop", "b", L(1, 2, 2)], ["nop", "a", L(1, 1, 1)]], symbols=["a", "b"])
case("macho_one_section_inherits_the_previous_function_loc",
     '\t.section\t__TEXT,__text,regular,pure_instructions\n_a:\n' + LOC + '1 1 1\n\tnop\n_b:\n\tnop\n',
     rows=[["nop", "_a", L(1, 1, 1)], ["nop", "_b", L(1, 1, 1)]], symbols=["_a", "_b"], why="same section: the assembler's line table covers both")
case("macho_L_labels_are_local_and_assignments_are_not_instructions",
     '\t.build_version macos, 11, 0\n_a:\nLfunc_begin0:\nLBB0_1:\nLset0 = Lb-La\n\tnop\n',
     rows=[["nop", "_a", None]], symbols=["_a"])
case("quoted_private_label_is_not_a_symbol", '"' + ".LBB0_9" + '":\n\tnop\nf:\n\tnop\n', rows=[["nop", None, None], ["nop", "f", None]], symbols=["f"])
case("label_then_directive_on_one_line", 'f: ' + '.loc 1 5 6\n\tnop\n', rows=[["nop", "f", L(1, 5, 6)]], symbols=["f"], why="gas accepts a label and a directive on one line")
case("elf_L_label_is_a_symbol", 'Lfoo:\n\tnop\n.Lfoo:\n\tnop\n', rows=[["nop", "Lfoo", None], ["nop", "Lfoo", None]], symbols=["Lfoo"], why="only .L is private on ELF")
case("comments_are_not_rows_and_trailing_comments_stay", '# c\n\t// c\n\t@ c\n\t; c\n\tnop # k\n\tmov r0, #1 @ x\n',
     rows=[["nop # k", None, None], ["mov r0, #1 @ x", None, None]])
case("label_forms", '"foo bar":\n\tnop\nlbl: nop\n"q\\"x":\n\tnop\n.LBB0_2:\n\tnop\n',
     rows=[["nop", "foo bar", None], ["nop", "lbl", None], ["nop", "q\"x", None], ["nop", "q\"x", None]], symbols=["foo bar", "lbl", "q\"x"])
case("instruction_with_colon_operand_is_not_a_label", '\tmovq\t%fs:40, %rax\n', rows=[["movq\t%fs:40, %rax", None, None]])
case("data_directives_are_not_rows", '\t.byte 1\n\t.quad foo\n\t.asciz "retq"\n\t.long 5\n\tnop\n', rows=[["nop", None, None]])
case("wasm_style_mnemonics", 'f:\n\tlocal.get\t0\n\ti32.const\t3\n\tend_function\n', rows=[["local.get\t0", "f", None], ["i32.const\t3", "f", None], ["end_function", "f", None]], symbols=["f"])
case("crlf_everywhere", F + '1 "/w" "a.rs"\r\nf:\r\n' + LOC + '1 3 4 prologue_end\r\n\tnop\r\n', rows=[["nop", "f", L(1, 3, 4, prologue_end=True)]], files={"1": ["/w/a.rs", None]}, symbols=["f"])
case("tabs_and_spaces", '   .loc  1\t2   3  \n \tnop\n', rows=[["nop", None, L(1, 2, 3)]])
case("uppercase_directive_is_unknown", '\t.LOC 1 2 3\n\t.FILE 1 "/w" "a.rs"\n\tnop\n', rows=[["nop", None, None]], files={}, why="LLVM writes lower case; unknown directives are ignored")
case("no_trailing_newline", '\tnop', rows=[["nop", None, None]], stats={"lines": 1})
case("empty_input", '', stats={"lines": 0, "instructions": 0})
case("only_newline", '\n', stats={"lines": 1, "instructions": 0})
case("lone_cr_and_nul_and_garbage", '\r\r\n\x00\x00\n\t\x01\x02\n"""\n:\n::\n\t.loc\n\t.file\n\tnop\n', rows=[["nop", None, None]], stats={"bad_locs": 1},
     why="nothing here may panic; only `.loc` with no operands counts as a bad directive of ours")
case("truncated_mid_loc_and_mid_file", F + '1 "/w" "a.rs"\n' + LOC + '1 2 3\n\tnop\n' + LOC + '1 2', rows=[["nop", None, L(1, 2, 3)]], files={"1": ["/w/a.rs", None]})
case("truncated_inside_string", F + '1 "/w" "a.r', stats={"bad_files": 1}, notes=["bad_file"])
case("notes_are_capped_but_counted", ''.join(LOC + 'x\n' for _ in range(100)), stats={"bad_locs": 100, "notes_total": 100}, notes=["bad_loc"] * 64)
case("cv_directives_are_the_codeview_dialect",
     '\t.cv_file\t1 "C:\\\\w\\\\a.rs" "ABCD" 3\nf:\n\t.cv_loc\t0 1 6 2 prologue_end\n\tnop\n\t.cv_loc\t1 1 7 0 is_stmt 0\n\tnop\n',
     rows=[["nop", "f", L(1, 6, 2, prologue_end=True)], ["nop", "f", L(1, 7, 0, is_stmt=False)]], files={"1": ["C:\\w\\a.rs", None]}, symbols=["f"], dialect="code_view")
case("cv_loc_function_id_must_be_a_number", '\t.cv_loc x 1 6 2\n\tnop\n', rows=[["nop", None, None]], stats={"bad_locs": 1}, dialect="code_view")
case("inline_asm_block_instructions_are_rows", '#APP\n\tsyscall\n#NO_APP\n', rows=[["syscall", None, None]])
case("assignment_is_not_an_instruction", '\tfoo = 3\n\t.set bar, 4\n@feat.00 = 0\n', rows=[])
case("symbol_counts_follow_rows", 'a:\n\tnop\n\tnop\nb:\n\tnop\n', rows=[["nop", "a", None], ["nop", "a", None], ["nop", "b", None]], symbols=["a", "b"])
case("quoted_label_with_space_then_loc_on_one_line", '"a b": .loc 1 1\n\tnop\n', rows=[["nop", "a b", L(1, 1, 0)]], symbols=["a b"],
     why="the label is stripped, the rest of the line is the directive")
case("every_trailing_cr_is_line_ending", '\tnop\r\r\n\tretq\r\r', rows=[["nop", None, None], ["retq", None, None]], stats={"lines": 2},
     why="found by the property test: A\\0\\r\\r; the row text must never end in a CR")

case("file_escapes_n_r_b_f", F + '1 "/w" "a\\nb\\rc\\bd\\fe.rs"\n', files={"1": ["/w/a\nb\rc\x08d\x0ce.rs", None]},
     why="the other four escapes LLVM writes in a string are decoded too")
case("file_md5_0X_prefix_is_accepted", F + '5 "/w" "e.rs" md5 0X' + H + '\n', files={"5": ["/w/e.rs", H]},
     why="the assembler lexer takes 0x and 0X")
case("macho_sections_are_told_apart_by_segment_and_name",
     '\t.build_version macos, 11, 0\n\t.section\t__TEXT,__text,regular,pure_instructions\n' + F + '1 "/w" "a.rs"\n_f:\n' + LOC + '1 5 1\n\tnop\n'
     '\t.section\t__TEXT,__stubs,symbol_stubs,none,6\n\tnop\n\t.section\t__TEXT,__text,regular,pure_instructions\n\tnop\n'
     '\t.section\t__TEXT,__const\n\t.text\n\tnop\n',
     rows=[["nop", "_f", L(1, 5, 1)], ["nop", None, None], ["nop", "_f", L(1, 5, 1)], ["nop", "_f", L(1, 5, 1)]], files={"1": ["/w/a.rs", None]}, symbols=["_f"],
     why="__stubs is not __text; on Mach-O `.text` is __TEXT,__text")
case("elf_quoted_section_name_is_the_same_section",
     F + '1 "/w" "a.rs"\n\t.section\t".text.foo","ax",@progbits\ng:\n' + LOC + '1 3 1\n\tnop\n\t.section\t.text.bar,"ax",@progbits\n\tnop\n'
     '\t.section\t.text.foo,"ax",@progbits\n\tnop\n',
     rows=[["nop", "g", L(1, 3, 1)], ["nop", None, None], ["nop", "g", L(1, 3, 1)]], files={"1": ["/w/a.rs", None]}, symbols=["g"],
     why="quotes around the section name are not part of the name")
case("loc_view_operand_is_never_a_flag", LOC + '1 2 3 view prologue_end is_stmt 0\n\tnop\n', rows=[["nop", None, L(1, 2, 3, is_stmt=False)]],
     why="GNU as parses the operand of `view` as an expression (a symbol here), so prologue_end is not set; llvm-mc has no `view`")
case("cv_file_alone_is_the_codeview_dialect", '\t.cv_file\t1 "C:\\\\w\\\\a.rs" "ABCD" 3\n\tnop\n', rows=[["nop", None, None]], files={"1": ["C:\\w\\a.rs", None]}, dialect="code_view",
     why="the dialect is the directive family of the file, not only of the locations")

OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "marigold-grammar", "tests", "fixtures", "asm", "adversarial.json")
json.dump(cases, open(OUT, "w"), indent=1, ensure_ascii=False)
print(len(cases), "cases")
