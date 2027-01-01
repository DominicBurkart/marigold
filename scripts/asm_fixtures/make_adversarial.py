"""Hand-authored adversarial cases for the assembly parser. EXPECTATIONS ARE WRITTEN BY HAND
from the assembler rules, not computed by any parser. The cases whose instructions are all `nop`
and that an x86-64 assembler accepts are also run through llvm-mc by
asmref/llvm_check_adversarial.py (it lists the ones llvm-mc rejects or that it cannot translate:
those rest on the rules alone, and a few say `llvm_differs` where the parser is deliberately more
lenient than the assembler).
Output: marigold-grammar/tests/fixtures/asm/adversarial.json.

Row expectation: [text, symbol_name_or_null, loc_or_null]; loc = [file_id, line, column, flags]
with flags a dict of the non-default fields (is_stmt defaults to true).
"""
import json, os
H = "0123456789abcdef0123456789abcdef"
cases = []


def case(name, inp, rows=None, files=None, symbols=None, stats=None, notes=None, dialect="gas", why="", llvm_differs=False, note_lines=None, symbol_rows=None, llvm_probe_only=False):
    c = dict(name=name, why=why, input=inp, rows=rows or [], files=files or {}, symbols=symbols or [], stats=stats or {}, dialect=dialect)
    if llvm_differs:
        c["llvm_differs"] = True
    if llvm_probe_only:
        c["llvm_probe_only"] = True
    if notes is not None:
        c["notes"] = notes
    if note_lines is not None:
        c["note_lines"] = note_lines
    if symbol_rows is not None:
        c["symbol_rows"] = symbol_rows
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
case("loc_is_stmt_is_sticky_isa_and_the_others_are_not",
     LOC + '1 1 1 is_stmt 0 isa 3 prologue_end discriminator 9\n\tnop\n' + LOC + '1 2 2\n\tnop\n' + LOC + '1 3 3 is_stmt 1\n\tnop\n',
     rows=[["nop", None, L(1, 1, 1, is_stmt=False, isa=3, prologue_end=True, discriminator=9)],
           ["nop", None, L(1, 2, 2, is_stmt=False)],
           ["nop", None, L(1, 3, 3)]],
     why="llvm-mc: is_stmt carries over to the next .loc, isa is reset by every .loc (GNU as keeps it; LLVM output never prints it)")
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
     LOC + '1 5 5\n\tnop\n' + LOC + '1 -3 2\n\tnop\n' + LOC + '1 2 -3\n\tnop\n' + LOC + '1\n\tnop\n' + LOC + '1 2 99999999999\n\tnop\n'
     + LOC + '1 2 3 is_stmt 2\n\tnop\n' + LOC + '1 2 3 discriminator\n\tnop\n' + LOC + '1 2 08\n\tnop\n',
     rows=[["nop", None, L(1, 5, 5)]] * 8, stats={"bad_locs": 7, "locs": 1}, notes=["bad_loc"] * 7,
     why="an invalid .loc changes nothing: the instruction after it keeps the earlier location (llvm-mc rejects every one of these)")
case("loc_bad_form_does_not_cancel_a_pending_loc", LOC + '1 5 5\n' + LOC + '1 -2 3\n\tnop\n', rows=[["nop", None, L(1, 5, 5)]], stats={"bad_locs": 1, "locs": 1},
     why="the bad directive is ignored, so the earlier .loc is still waiting for its instruction")
case("loc_numbers_use_the_assemblers_syntax",
     LOC + '1 0x5 0x2\n\tnop\n' + LOC + '1 010 3 is_stmt 0x0\n\tnop\n' + LOC + '0 7 0X1 discriminator 0x10\n\tnop\n',
     rows=[["nop", None, L(1, 5, 2)], ["nop", None, L(1, 8, 3, is_stmt=False)], ["nop", None, L(0, 7, 1, is_stmt=False, discriminator=16)]],
     why="llvm-mc: hex, leading-0 octal (010 is 8); is_stmt takes 0 or 1 in any spelling")
case("loc_column_glued_to_a_comment_is_noted_not_guessed", LOC + '1 5 5\n\tnop\n' + LOC + '1 2 3#c\n\tnop\n', rows=[["nop", None, L(1, 5, 5)]] * 2,
     stats={"bad_locs": 1, "locs": 1}, notes=["bad_loc"],
     why="the assembler reads 3 and a comment; the parser does not split tokens, so it says so instead of returning a column it did not read",
     llvm_differs=True)
case("loc_hash_and_slashes_end_the_flags", LOC + '1 9 2 # is_stmt 0\n\tnop\n' + LOC + '1 9 3 // is_stmt 0 prologue_end\n\tnop\n',
     rows=[["nop", None, L(1, 9, 2)], ["nop", None, L(1, 9, 3)]], why="x86 and riscv write # comments, aarch64 //; flags after them are text")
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
case("uppercase_loc_and_file_are_accepted", '\t.FILE 1 "/w" "a.rs"\n\t.LOC 1 2 3\n\tnop\n', rows=[["nop", None, L(1, 2, 3)]], files={"1": ["/w/a.rs", None]},
     why="llvm-mc takes .LOC and .FILE in any case (it rejects .TEXT and .SECTION: see the next case)")
case("uppercase_section_directives_are_unknown", '\t.loc 1 1 1\n\t.SECTION .text.b,"ax"\n\tnop\n\t.TEXT\n\tnop\n',
     rows=[["nop", None, L(1, 1, 1)], ["nop", None, L(1, 1, 1)]],
     why="llvm-mc rejects these; the parser never refuses, it ignores them, so no section switch happens")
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


SEC = '\t.section\t'
case("loc_before_a_section_change_is_dropped",
     LOC + '1 5 1\n' + SEC + '.text.b,"ax",@progbits\nb:\n\tnop\n\t.text\n\tnop\n',
     rows=[["nop", "b", None], ["nop", None, None]], symbols=["b"],
     why="llvm-mc and rustc --emit obj: a .loc waiting for its instruction is dropped when the section really changes, even if it changes back")
case("loc_before_the_same_section_is_kept", LOC + '1 5 1\n\t.text\n\tnop\n\t.pushsection .text\n\tnop\n\t.popsection\n\tnop\n',
     rows=[["nop", None, L(1, 5, 1)]] * 3, why="re-entering the section you are in is not a change")
case("a_second_loc_flushes_the_first_into_its_section",
     LOC + '1 5 1\n' + LOC + '1 6 1\n' + SEC + '.text.y,"ax"\n\tnop\n\t.text\n\tnop\n',
     rows=[["nop", None, None], ["nop", None, L(1, 5, 1)]],
     why="llvm-mc: the first .loc becomes a line-table row in .text at once; the second is dropped by the section change")
DATA_CONSUMING = [".byte 0x90", ".short 1", ".word 1", ".2byte 1", ".4byte 1", ".8byte 1", ".int 1", ".long 1", ".quad 1", ".octa 1",
                  '.ascii "\\220"', '.asciz "x"', '.string "x"', ".float 0", ".single 0", ".double 0", ".fill 3,1,0x90", ".fill 3 , 1 , 0x90", ".value 1",
                  ".dc.b 0x90", ".dc.w 0x9090", ".dc.l 0x90909090", ".dc.a 0x9090909090909090", ".dc.d 0", ".dc.s 0"]
DATA_BYTES_THAT_BREAK_DISASSEMBLY = [".uleb128 1", ".sleb128 1"]
DATA_OTHER_TARGETS = [".hword 1", ".xword 1", ".dword 1", ".half 1", '.incbin "data.bin"', ".inst 0xd503201f"]
DATA_IGNORING = [".zero 4", ".space 4", ".skip 3", ".p2align 4", ".balign 8", ".align 4", ".org 64", ".size f, 1",
                 ".fill 0,1,0x90", ".fill 0 , 1", ".fill 00,1", ".fill 0x0,1", ".globl f", ".type f,@function", ".set x, 1",
                 '.ident "x"', ".comm cc,4", ".weak w", "# a comment", ".cfi_sections .debug_frame"]


def data_probe(directives, consumed):
    text = ''
    rows = []
    for i, d in enumerate(directives):
        text += SEC + '.text.r%d,"ax",@progbits\n' % i + LOC + '1 5 1\n\t' + d + '\n' + SEC + '.text.d%d,"ax",@progbits\n\tnop\n' % i
        text += SEC + '.text.r%d,"ax",@progbits\n\tnop\n' % i
        rows += [["nop", None, None], ["nop", None, L(1, 5, 1) if consumed else None]]
    return text, rows


t, r = data_probe(DATA_CONSUMING, True)
case("data_directives_take_a_waiting_loc", t, rows=r,
     why="llvm-mc: bytes emitted into a section carry the pending .loc, so it is not dropped by the next section change")
t, r = data_probe(DATA_BYTES_THAT_BREAK_DISASSEMBLY, True)
case("leb128_directives_take_a_waiting_loc", t, rows=r, llvm_probe_only=True,
     why="llvm-mc takes them (the line table gets the row), but their bytes make the objdump of the object undecodable, so llvm_check_adversarial.py cannot read them back")
t, r = data_probe(DATA_OTHER_TARGETS, True)
case("data_directives_of_other_targets_take_a_waiting_loc", t, rows=r,
     why="llvm-mc for aarch64 (.hword .xword .dword), riscv64 (.half) and x86-64 (.incbin) consumes the loc; an x86-64 assembler rejects most of them, so the llvm-mc check lists the case as rejected")
t, r = data_probe(DATA_IGNORING, False)
case("padding_and_size_directives_leave_a_waiting_loc_alone", t, rows=r, why="llvm-mc: these emit no line-table row, so the section change drops the .loc")
case("section_name_is_the_whole_quoted_name",
     SEC + 'a,"ax"\n' + LOC + '1 1 1\n\tnop\n' + SEC + '"a,b","ax"\n\tnop\n' + SEC + 'a,"ax"\n\tnop\n',
     rows=[["nop", None, L(1, 1, 1)], ["nop", None, None], ["nop", None, L(1, 1, 1)]], why="\"a,b\" is one section name, not a followed by a flag")
case("section_name_stops_at_a_comment",
     SEC + '.text.q,"ax"\n' + LOC + '1 1 1\n\tnop\n\t.text\n\tnop\n' + SEC + '.text.q # why\n\tnop\n',
     rows=[["nop", None, L(1, 1, 1)], ["nop", None, None], ["nop", None, L(1, 1, 1)]], why="llvm-mc ignores the trailing comment")
case("dot_label_then_instruction_on_one_line", '.L3: nop\nf: .L4: nop\n.L1: ' + LOC[1:] + '1 5 6\n\tnop\n',
     rows=[["nop", None, None], ["nop", "f", None], ["nop", "f", L(1, 5, 6)]], symbols=["f"], why="llvm-mc and GNU as: a label and what follows it on the line")
case("numeric_labels_are_not_symbols", 'f:\n1:\n\tnop\n2: jmp 1b\n', rows=[["nop", "f", None], ["jmp 1b", "f", None]], symbols=["f"])
case("prefix_only_lines_are_not_instructions",
     LOC + '1 5 1\n\tleaq\tx@TLSGD(%rip), %rdi\n\tdata16\n\tdata16\n\trex64\n\tcallq\t__tls_get_addr@PLT\n\taddr32\n\trex.W\n\tnop\n',
     rows=[["leaq\tx@TLSGD(%rip), %rdi", None, L(1, 5, 1)], ["callq\t__tls_get_addr@PLT", None, L(1, 5, 1)], ["nop", None, L(1, 5, 1)]],
     stats={"instructions": 3}, why="the assembler glues prefix lines to the instruction after them: one instruction, not three")
case("bpf_register_assignments_are_instructions",
     'f:\nLBB0_2:\n\tr0 = 5\n\tr0 = *(u64 *)(r1 + 0)\n\t*(u64 *)(r10 - 8) = r1\n\tw1 = 7\n\tif r1 > 5 goto +1\n\texit\n\tfoo = 3\n',
     rows=[["r0 = 5", "f", None], ["r0 = *(u64 *)(r1 + 0)", "f", None], ["*(u64 *)(r10 - 8) = r1", "f", None], ["w1 = 7", "f", None],
           ["if r1 > 5 goto +1", "f", None], ["exit", "f", None]], symbols=["f"], stats={"instructions": 6},
     why="BPF writes its instructions as assignments; a symbol assignment (foo = 3) is still not a row")
case("nvptx_predicated_instructions_and_private_labels",
     '.visible .func  (.param .b32 func_retval0) count(\n\t.param .b64 count_param_0\n)\n{\n\t.reg .pred \t%p<8>;\n$L__func_begin1:\n' + LOC + '1 4 0\n'
     '\tld.param.b64 \t%rd4, [count_param_0];\n$L__BB1_1:\n\t@%p1 bra \t$L__BB1_6;\n\t@!%p2 bra \t$L__BB1_6;\n\tret;\n}\n// .globl\tcount\n',
     rows=[["ld.param.b64 \t%rd4, [count_param_0];", "count", L(1, 4, 0)], ["@%p1 bra \t$L__BB1_6;", "count", L(1, 4, 0)],
           ["@!%p2 bra \t$L__BB1_6;", "count", L(1, 4, 0)], ["ret;", "count", L(1, 4, 0)]], symbols=["count"],
     stats={"unrecognized_lines": 0}, why="PTX: the function name is in .func, $L labels are private, @%p / @!%p are predicates, not comments")
case("nvptx_entry_point_names", '.visible .entry kernel(\n\t.param .u64 kernel_param_0\n)\n{\n\tret;\n}\n.func helper(\n)\n{\n\tret;\n}\n',
     rows=[["ret;", "kernel", None], ["ret;", "helper", None]], symbols=["kernel", "helper"])
case("msvc_dollar_names_are_symbols", 'f:\n\tnop\n$cppxdata$f:\n\t.long 1\n\tnop\n', rows=[["nop", "f", None], ["nop", "$cppxdata$f", None]], symbols=["f", "$cppxdata$f"],
     why="only the private $ prefixes of MIPS and PTX are local, a COFF helper symbol is not")
case("mips_private_labels_start_with_a_dollar", 'sort:\n$tmp0:\n\t.set\t$func_begin0, ($tmp0)\n$BB0_2:\n\taddiu\t$sp, $sp, -56\n\tjr\t$ra\n',
     rows=[["addiu\t$sp, $sp, -56", "sort", None], ["jr\t$ra", "sort", None]], symbols=["sort"], why="MIPS: private prefix is $, a symbol assignment .set is a directive")
case("at_comments_with_colons_are_comments", '@ note: x\n@foo: bar\nf:\n\tnop\n', rows=[["nop", "f", None]], symbols=["f"], why="ARM comments")
case("unrecognized_lines_are_counted_and_noted", '!!!\n\t~x\n1 2 3\nnop\n', rows=[["nop", None, None]], stats={"unrecognized_lines": 3},
     notes=["unrecognized_line"] * 3, why="text that is none of label, directive, comment or instruction in any supported dialect is counted instead of silently dropped")
case("quoted_label_escapes_are_decoded", '"a\\nb":\n\tnop\n"c\\303\\251":\n\tnop\n', rows=[["nop", "a\nb", None], ["nop", "c\u00e9", None]], symbols=["a\nb", "c\u00e9"])
case("chained_labels_all_define_symbols_the_last_owns_the_rows", 'a: b: nop\n', rows=[["nop", "b", None]], symbols=["a", "b"])
case("instructions_may_start_with_underscore_or_dollar", '\t_mnem x\n\t$mnem y\n', rows=[["_mnem x", None, None], ["$mnem y", None, None]])
case("instructions_before_any_section_directive_share_text_with_text",
     LOC + '1 1 1\n\tnop\n\t.data\n\t.text\n\tnop\n', rows=[["nop", None, L(1, 1, 1)]] * 2, why="the initial section is .text")
case("push_pop_previous_sequence",
     SEC + '.text.a,"ax"\na:\n' + LOC + '1 1 1\n\tnop\n\t.pushsection .text.b,"ax"\nb:\n\tnop\n\t.popsection\n\tnop\n\t.previous\n\tnop\n',
     rows=[["nop", "a", L(1, 1, 1)], ["nop", "b", None], ["nop", "a", L(1, 1, 1)], ["nop", None, None]], symbols=["a", "b"],
     why="llvm-mc keeps (current, previous) per stack entry: .popsection restores the previous of the entry it returns to, which was .text")
for trigger in ["__TEXT,__text,regular,pure_instructions", "__DATA,__data", "__DWARF,__debug_info,regular,debug"]:
    case("macho_is_recognised_by_a_%s_section_alone" % trigger.split(",")[0].strip("_").lower(),
         SEC + trigger + '\nLfoo:\nltmp0:\n_f:\n\tnop\n', rows=[["nop", "_f", None]], symbols=["_f"],
         why="no .build_version and no .subsections_via_symbols: the segment name is enough, and L / l labels are private there")
case("file_md5_after_a_comment_is_not_read", F + '1 "/w" "a.rs" # md5 0x' + H + '\n', files={"1": ["/w/a.rs", None]})
case("file_md5_with_too_many_digits_is_not_a_checksum", F + '1 "/w" "a.rs" md5 0x' + H + '0\n', files={"1": ["/w/a.rs", None]})
case("file_windows_unc_dir", F + '1 "\\\\\\\\srv\\\\share" "x.rs"\n', files={"1": ["\\\\srv\\share\\x.rs", None]})
case("file_dir_with_trailing_backslash", F + '1 "C:\\\\w\\\\" "x.rs"\n', files={"1": ["C:\\w\\x.rs", None]})
case("file_drive_relative_name_is_relative", F + '1 "/w" "C:x.rs"\n', files={"1": ["/w/C:x.rs", None]})
case("file_conflict_is_decided_by_the_whole_path", F + '1 "/a" "b.rs"\n' + F + '1 "/c" "b.rs"\n', files={"1": ["/a/b.rs", None]}, stats={"conflicting_files": 1}, notes=["conflicting_file"])
case("file_octal_escape_takes_at_most_three_digits", F + '1 "/w" "a\\3031.rs"\n', files={"1": ["/w/a\ufffd1.rs", None]},
     why="\\303 is one byte (invalid UTF-8 on its own), the 1 after it is text")
case("file_backslash_digits_8_and_9_are_not_octal", F + '1 "/w" "a\\8b\\9c.rs"\n', files={"1": ["/w/a8b9c.rs", None]})


case("previous_after_naming_the_current_section_again",
     SEC + '.a,"ax"\n' + LOC + '1 1 1\n\tnop\n' + SEC + '.b,"ax"\n' + LOC + '1 2 2\n\tnop\n' + SEC + '.b,"ax"\n\t.previous\n\tnop\n',
     rows=[["nop", None, L(1, 1, 1)], ["nop", None, L(1, 2, 2)], ["nop", None, L(1, 2, 2)]],
     why="llvm-mc: every .section line makes the section you were in the previous one, even when it is the same; .previous then stays in b")
case("loc_flag_values_must_be_numbers",
     LOC + '1 5 5\n\tnop\n' + LOC + '1 2 3 isa\n\tnop\n' + LOC + '1 2 3 isa x\n\tnop\n' + LOC + '1 2 3 discriminator\n\tnop\n'
     + LOC + '1 2 3 discriminator x\n\tnop\n' + LOC + '1 2 3 is_stmt\n\tnop\n' + LOC + '1 2 3 is_stmt x\n\tnop\n',
     rows=[["nop", None, L(1, 5, 5)]] * 7, stats={"bad_locs": 6, "locs": 1}, notes=["bad_loc"] * 6,
     why="llvm-mc rejects every one of these")
case("file_split_is_not_part_of_the_conflict_test", F + '1 "/a" "b.rs"\n' + F + '1 "/a/b.rs"\n', files={"1": ["/a/b.rs", None]}, stats={"conflicting_files": 0}, notes=[],
     why="two spellings of one path are the same file")
case("unquoted_label_stops_at_a_quote", 'a"b:\n\tnop\n', rows=[['a"b:', None, None], ["nop", None, None]], symbols=[],
     why="a quote inside a bare name ends it, so the line is not a label (llvm-mc: unterminated string)")
case("prefix_with_an_operand_is_an_instruction", '\trex64 jmpq\t*%rax\n\tdata16 # comment\n', rows=[["rex64 jmpq\t*%rax", None, None]],
     why="only a prefix standing alone is glued to the next line")
case("ptx_declarations_without_a_parameter_list_are_not_functions",
     '.extern .func helper;\n.func nolist\n.visible .func real(\n)\n{\n\tret;\n}\n', rows=[["ret;", "real", None]], symbols=["real"])
case("empty_quoted_label_is_a_symbol_with_an_empty_name", '"":\n\tnop\n', rows=[["nop", "", None]], symbols=[""])


case("notes_carry_the_line_of_the_problem",
     '\n\n' + LOC + '1\n' + F + 'x\n' + F + '1 "/a" "b.rs"\n' + F + '1 "/c" "d.rs"\n!!!\n' + LOC + '1 -2\n',
     files={"1": ["/a/b.rs", None]}, stats={"bad_locs": 2, "bad_files": 1, "conflicting_files": 1, "unrecognized_lines": 1, "notes_total": 5},
     notes=["bad_loc", "bad_file", "conflicting_file", "unrecognized_line", "bad_loc"], note_lines=[3, 4, 6, 7, 8],
     why="the line of a note is the line of the text it is about, counted from 1 over blank lines too")
case("cv_notes_carry_the_line_of_the_problem", '\n\t.cv_file x\n\t.cv_file 1 "a.rs"\n\t.cv_file 1 "b.rs"\n\t.cv_loc 1\n',
     files={"1": ["a.rs", None]}, notes=["bad_file", "conflicting_file", "bad_loc"], note_lines=[2, 4, 5], dialect="code_view")
case("label_does_not_take_a_waiting_loc", LOC + '1 5 1\nlbl:\n' + SEC + '.y,"ax"\n\tnop\n\t.text\n\tnop\n', rows=[["nop", None, None], ["nop", "lbl", None]], symbols=["lbl"])
case("file_directive_does_not_take_a_waiting_loc", LOC + '1 5 1\n' + F + '2 "/w" "b.rs"\n' + SEC + '.y,"ax"\n\tnop\n\t.text\n\tnop\n', rows=[["nop", None, None]] * 2, files={"2": ["/w/b.rs", None]})
case("a_bad_loc_does_not_change_is_stmt", LOC + '1 2 3 is_stmt 0 isa x\n' + LOC + '1 4 4\n\tnop\n', rows=[["nop", None, L(1, 4, 4)]], stats={"bad_locs": 1})
case("cfi_directives_do_not_take_a_waiting_loc",
     LOC + '1 5 1\n\t.cfi_startproc\n\t.cfi_def_cfa_offset 16\n\t.cfi_endproc\n' + SEC + '.y,"ax"\n\tnop\n\t.text\n\tnop\n', rows=[["nop", None, None]] * 2)
case("same_section_push_and_pop_keep_a_waiting_loc", LOC + '1 5 1\n\t.pushsection .text\n\t.popsection\n\tnop\n', rows=[["nop", None, L(1, 5, 1)]])
case("a_stray_popsection_changes_nothing", SEC + '.y,"ax"\n' + LOC + '1 5 1\n\t.popsection\n\tnop\n\t.text\n\tnop\n', rows=[["nop", None, L(1, 5, 1)], ["nop", None, None]],
     why="llvm-mc reports an error for a pop with nothing pushed; the parser ignores it")
case("data_section_is_not_text", LOC + '1 5 1\n\t.data\n\tnop\n\t.text\n\tnop\n', rows=[["nop", None, None]] * 2)
case("previous_after_popsection_is_kept_per_stack_entry",
     '\t.file 1 "/d" "a.rs"\n\t.text\n\t.pushsection .sa,"ax",@progbits\n\t.popsection\n\t.previous\n' + LOC + '1 5 5\n' + LOC + '1 6 6\nmm1:\n\tnop\n'
     + SEC + '.sa,"ax",@progbits\nmm2:\n\tnop\n',
     rows=[["nop", "mm1", L(1, 6, 6)], ["nop", "mm2", None]], symbols=["mm1", "mm2"], files={"1": ["/d/a.rs", None]},
     why="llvm-mc: the pop returns to the entry (.text, no previous), so .previous has nowhere to go and the second .loc settles the first in .text")
case("macho_by_build_version_alone", '\t.build_version macos, 11, 0\nLfoo:\n\tnop\n', rows=[["nop", None, None]], symbols=[], why="L names are private only on Mach-O")
case("macho_by_subsections_via_symbols_alone", '\t.subsections_via_symbols\nLfoo:\n\tnop\n', rows=[["nop", None, None]], symbols=[])
case("elf_L_names_are_symbols", 'Lfoo:\n\tnop\n', rows=[["nop", "Lfoo", None]], symbols=["Lfoo"])
case("macho_initial_section_is_text_text",
     LOC + '1 1 1\n\tnop\n' + SEC + '__TEXT,__text,regular,pure_instructions\n\tnop\n' + SEC + '__TEXT , __text , regular\n\tnop\n',
     rows=[["nop", None, L(1, 1, 1)]] * 3, why="the initial section of a Mach-O listing is __TEXT,__text and blanks around the comma do not matter")
case("every_private_L_prefix_is_private",
     'f:\nLJTI0_0:\nLCPI0_0:\nLcfi0:\nLeh_func_end0:\nLexception0:\nLsec_end0:\nLBB0_1:\nLtmp0:\nLfunc_begin0:\nLdebug_x:\nLinfo_x:\nLstr_x:\nLline_table_start0:\n'
     'Lsection_abbrev:\nLloclists_x:\nLrnglists_x:\nLcu_begin0:\nLaddr_x:\n\tnop\n', rows=[["nop", "f", None]], symbols=["f"])
case("ptx_weak_global_extern_and_names",
     '.weak .func (.param .b32 r) w(\n)\n{\n\tret;\n}\n.global .func g\t(\n)\n{\n\tret;\n}\n.extern .func (.param .b32 r) e(\n)\n{\n\tret;\n}\n'
     '.visible .func (.param .b32 r) n2(.param .b32 p)\n{\n\tret;\n}\n',
     rows=[["ret;", "w", None], ["ret;", "g", None], ["ret;", "e", None], ["ret;", "n2", None]], symbols=["w", "g", "e", "n2"],
     why="the name ends at a blank or a parenthesis; the return list ends at its first closing parenthesis")
case("file_unc_absolute_name", F + '1 "/d" "\\\\\\\\srv\\\\x.rs"\n', files={"1": ["\\\\srv\\x.rs", None]})
case("file_non_alphabetic_drive_is_relative", F + '1 "/d" "1:/x.rs"\n', files={"1": ["/d/1:/x.rs", None]})
case("file_drive_slash_name_is_absolute", F + '1 "/d" "C:/x.rs"\n', files={"1": ["C:/x.rs", None]})
case("file_dir_with_both_separators_joins_with_slash", F + '1 "C:/a\\\\b" "x.rs"\n', files={"1": ["C:/a\\b/x.rs", None]})
case("file_ids_in_assembler_number_syntax", F + '0x1 "/w" "a.rs"\n' + F + '010 "/w" "b.rs"\n' + LOC + '0x1 2 3\n\tnop\n',
     rows=[["nop", None, L(1, 2, 3)]], files={"1": ["/w/a.rs", None], "8": ["/w/b.rs", None]})
case("bare_rex_is_a_prefix_and_rex_dot_without_letters_is_not",
     '\trex\n\trex.\n\trex.1\n\trex.WRXB\n', rows=[["rex.", None, None], ["rex.1", None, None]], stats={"instructions": 2})
case("bpf_register_ten_and_assignments_to_other_names",
     '\tr10 = r1\n\tw10 = 1\n\tr11 = 1\n\tfoo == 3\n', rows=[["r10 = r1", None, None], ["w10 = 1", None, None], ["foo == 3", None, None]],
     why="r0..r10 and w0..w10 are registers; r11 is a symbol being assigned")
case("uppercase_cv_loc_is_unknown", '\t.CV_LOC 1 1 5 5\n\tnop\n', rows=[["nop", None, None]], stats={"locs": 0})
case("non_ascii_start_is_unrecognized_and_brackets_are_not", '\u00e9a\n(\n)\n{\n}\n', stats={"unrecognized_lines": 1}, notes=["unrecognized_line"], note_lines=[1])
case("lock_and_other_prefixes_are_glued_to_the_next_line",
     LOC + '1 5 1\n\tlock\n\tincl\t(%rdi)\n\txacquire\n\tlock\n\tincl\t(%rdi)\n\trep\n\tstosb\t%al, %es:(%rdi)\n\tcs\n\tnop\n\tbnd\n\tnotrack\n\tjmpq\t*%rax\n'
     '\trepne\n\tscasb\t%es:(%rdi), %al\n\tfs\n\tmovq\t(%rax), %rbx\n\trepz\n\trepe\n\trepnz\n\trelease\n',
     rows=[["incl\t(%rdi)", None, L(1, 5, 1)], ["incl\t(%rdi)", None, L(1, 5, 1)], ["stosb\t%al, %es:(%rdi)", None, L(1, 5, 1)], ["nop", None, L(1, 5, 1)],
           ["jmpq\t*%rax", None, L(1, 5, 1)], ["scasb\t%es:(%rdi), %al", None, L(1, 5, 1)], ["movq\t(%rax), %rbx", None, L(1, 5, 1)], ["release", None, L(1, 5, 1)]],
     why="rustc inline asm writes a prefix on a line of its own; the assembler makes one instruction of it and the next line")
case("symbol_rows_span_interleaved_sections",
     'a:\n\tnop\n' + SEC + '.y,"ax"\nb:\n\tnop\n\t.text\n\tnop\n' + SEC + '.y,"ax"\n\tnop\n\tnop\nc:\n',
     rows=[["nop", "a", None], ["nop", "b", None], ["nop", "a", None], ["nop", "b", None], ["nop", "b", None]], symbols=["a", "b", "c"],
     symbol_rows={"a": [0, 2], "b": [1, 4], "c": [None, None]}, why="first and last row of a symbol; the rows between them may belong to other symbols")
case("loc_unknown_flag_words_are_skipped", LOC + '1 2 3 foo\n\tnop\n' + LOC + '1 4 5 prologue_end bar baz\n\tnop\n',
     rows=[["nop", None, L(1, 2, 3)], ["nop", None, L(1, 4, 5, prologue_end=True)]], llvm_differs=True,
     why="llvm-mc rejects words it does not know; the parser skips them so that a flag added by a newer LLVM does not lose the location")
case("loc_column_above_65535_is_kept", LOC + '1 2 70000\n\tnop\n', rows=[["nop", None, L(1, 2, 70000)]], llvm_differs=True,
     why="LLVM keeps 16 bits of the column; rustc never writes more")
case("loc_binary_literals_are_not_understood", LOC + '1 5 5\n\tnop\n' + LOC + '1 2 3 is_stmt 0b1\n\tnop\n', rows=[["nop", None, L(1, 5, 5)]] * 2,
     stats={"bad_locs": 1}, notes=["bad_loc"], llvm_differs=True, why="llvm-mc reads 0b1 as an expression")


PREFIXES_LLVM = ["lock", "xacquire", "xrelease", "rep", "repe", "repz", "repne", "repnz", "cs", "ds", "es", "fs", "gs", "ss", "data16", "addr32", "rex64"]
case("every_prefix_word_alone_is_glued_to_the_next_line",
     LOC + '1 5 1\n' + "".join("\t%s\n\tnop\n" % w for w in PREFIXES_LLVM),
     rows=[["nop", None, L(1, 5, 1)]] * len(PREFIXES_LLVM),
     llvm_probe_only=True,
     why="llvm-mc accepts each of these alone and glues it to the instruction on the next line (checked by hand: 17 prefix+nop pairs assemble to 17 two-byte instructions under one line-table entry; the row-by-row reader cannot match a prefixed nop to its mnemonic)")
case("prefixes_llvm_mc_rejects_alone_are_still_not_rows",
     LOC + '1 5 1\n\tbnd\n\tjmpq\t*%rax\n\tnotrack\n\tjmpq\t*%rax\n\trex\n\tnop\n\trex.WRXB\n\tnop\n',
     rows=[["jmpq\t*%rax", None, L(1, 5, 1)], ["jmpq\t*%rax", None, L(1, 5, 1)], ["nop", None, L(1, 5, 1)], ["nop", None, L(1, 5, 1)]],
     why="objdump prints bnd and notrack as prefixes and LLVM's printer writes them alone; llvm-mc as of 18 does not take them alone, so this case is not cross-checked")
case("a_file_directive_between_a_loc_and_a_section_change_does_not_consume_it",
     LOC + '1 5 1\n' + F + '2 "/w" "b.rs"\n' + SEC + '.y,"ax"\n\tnop\n\t.text\n\tnop\n', rows=[["nop", None, None]] * 2, files={"2": ["/w/b.rs", None]})


SECY = '\t.section\t.y,"ax",@progbits\n'
case("popsection_pops_at_depth_two",
     '\t.text\n\t.pushsection .a,"ax"\n\t.pushsection .b,"ax"\n\t.popsection\n\t.popsection\n' + LOC + '1 5 1\n\tnop\n\t.section .a,"ax"\n\tnop\n',
     rows=[["nop", None, L(1, 5, 1)], ["nop", None, None]],
     why="two pops return to .text, so the .loc and the first nop are in .text and the second nop is in .a")
case("pushsection_drops_a_waiting_loc",
     LOC + '1 5 1\n\t.pushsection .y,"ax"\n\tnop\n\t.popsection\n\tnop\n', rows=[["nop", None, None]] * 2,
     why="the push is a real section change: the waiting .loc is dropped, and the pop back does not bring it back")
case("popsection_drops_a_loc_waiting_in_the_pushed_section",
     '\t.pushsection .y,"ax"\n' + LOC + '1 5 1\n\t.popsection\n\tnop\n', rows=[["nop", None, None]])
case("previous_drops_a_waiting_loc",
     SECY + '\t.text\n' + LOC + '1 5 1\n\t.previous\n\tnop\n\t.text\n\tnop\n', rows=[["nop", None, None]] * 2)
case("bss_drops_a_waiting_loc", LOC + '1 5 1\n\t.bss\n\t.text\n\tnop\n', rows=[["nop", None, None]])
case("fill_with_a_count_of_one_consumes_a_waiting_loc",
     LOC + '1 5 1\n\t.fill 1,1,0x90\n' + SECY + '\t.text\n\tnop\n', rows=[["nop", None, L(1, 5, 1)]],
     why="the .fill put a byte in .text, so the .loc was used there and the later nop in .text still has it")
case("ident_drops_a_waiting_loc", '\t.text\n' + LOC + '1 5 1\n\t.ident "x"\nmm1:\n\tnop\n', rows=[["nop", "mm1", None]], symbols=["mm1"],
     why="llvm-mc writes .ident into its own section and returns: a real section change, so the waiting .loc is dropped")
case("lcomm_drops_a_waiting_loc", '\t.text\n' + LOC + '1 5 1\n\t.lcomm lc, 4\nmm1:\n\tnop\n', rows=[["nop", "mm1", None]], symbols=["mm1"],
     why=".lcomm goes through .bss and back")
case("subsection_drops_a_waiting_loc", '\t.text\n' + LOC + '1 5 1\n\t.subsection 1\n\tnop\n', rows=[["nop", None, None]],
     why="a subsection change counts as a section change; subsections are otherwise not interpreted (rows of all subsections of a section share its symbol and loc)")
case("rodata_and_tdata_drop_a_waiting_loc",
     LOC + '1 5 1\n\t.rodata\n\t.text\n\tnop\n' + LOC + '1 6 1\n\t.tdata\n\t.text\n\tnop\n', rows=[["nop", None, None]] * 2)
case("end_is_not_interpreted", LOC + '1 5 1\n\t.end\n\tnop\n', rows=[["nop", None, L(1, 5, 1)]], llvm_differs=True,
     why="llvm-mc stops at .end and drops the .loc; the parser reads on (known difference)")
case("fill_with_an_expression_count_is_not_evaluated",
     LOC + '1 5 1\n\t.fill 1-1,1\n' + SECY + '\t.text\n\tnop\n', rows=[["nop", None, L(1, 5, 1)]], llvm_differs=True,
     why="llvm-mc evaluates 1-1 to 0 (padding, the .loc is dropped at the section change); the parser only reads plain numbers (known difference)")
case("data_directive_without_an_operand_consumes_a_waiting_loc",
     LOC + '1 5 1\n\t.long\n' + SECY + '\t.text\n\tnop\n', rows=[["nop", None, L(1, 5, 1)]], llvm_differs=True,
     why="llvm-mc emits nothing for an empty operand list and the .loc stays waiting (then is dropped); the parser consumes it (known difference)")

case("previous_twice_swaps_back",
     '\t.text\n' + LOC + '1 5 1\n\tnop\n\t.section .y,"ax",@progbits\n\t.previous\n\t.previous\n\tnop\n\t.previous\n\tnop\n',
     rows=[["nop", None, L(1, 5, 1)], ["nop", None, None], ["nop", None, L(1, 5, 1)]],
     why=".previous swaps the current and the previous section: text, y, text, y (the first nop after the two swaps is in .y), text")

OUT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "marigold-grammar", "tests", "fixtures", "asm", "adversarial.json")
json.dump(cases, open(OUT, "w"), indent=1, ensure_ascii=False)
print(len(cases), "cases")
