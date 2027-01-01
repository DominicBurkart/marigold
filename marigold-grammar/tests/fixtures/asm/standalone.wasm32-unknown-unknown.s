	.file	"lib.797b12b0d030dedd-cgu.0"
	.functype	call (i32) -> (i32)
	.functype	_RNvNtNtCszmZzrkA6DC_4core3str5count14do_count_chars (i32, i32) -> (i32)
	.section	.text.call,"",@
	.globl	call
	.type	call,@function
call:
.Lfunc_begin0:
	.functype	call (i32) -> (i32)
	.file	1 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/str/count.rs"
	.loc	1 35 9 prologue_end
	local.get	0
	i32.const	.Lanon.53b9e9679a8ea25880376080b76f98ad.0
	i32.const	19
	call	_RNvNtNtCszmZzrkA6DC_4core3str5count14do_count_chars
.Ltmp0:
	.file	2 "/work/standalone" "marigold_fns.rs"
	.loc	2 1 60
	i32.add 
.Ltmp1:
	.loc	1 35 9
	i32.const	19
.Ltmp2:
	.loc	2 1 60
	i32.add 
.Ltmp3:
	.file	3 "/work/standalone" "lib.rs"
	.loc	3 6 53
	end_function
.Ltmp4:
.Lfunc_end0:
	.file	4 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/str/iter.rs"

	.type	.Lanon.53b9e9679a8ea25880376080b76f98ad.0,@object
	.section	.rodata..Lanon.53b9e9679a8ea25880376080b76f98ad.0,"",@
.Lanon.53b9e9679a8ea25880376080b76f98ad.0:
	.ascii	"h\303\251llo\342\206\222\346\227\245\346\234\254\360\237\231\202"
	.size	.Lanon.53b9e9679a8ea25880376080b76f98ad.0, 19

	.section	.debug_abbrev,"",@
	.int8	1
	.int8	17
	.int8	1
	.int8	37
	.int8	14
	.int8	19
	.int8	5
	.int8	3
	.int8	14
	.int8	16
	.int8	23
	.int8	27
	.int8	14
	.int8	17
	.int8	1
	.int8	18
	.int8	6
	.int8	0
	.int8	0
	.int8	2
	.int8	46
	.int8	0
	.int8	3
	.int8	14
	.int8	32
	.int8	11
	.int8	0
	.int8	0
	.int8	3
	.int8	46
	.int8	1
	.int8	17
	.int8	1
	.int8	18
	.int8	6
	.int8	3
	.int8	14
	.int8	0
	.int8	0
	.int8	4
	.int8	29
	.int8	1
	.int8	49
	.int8	19
	.int8	17
	.int8	1
	.int8	18
	.int8	6
	.int8	88
	.int8	11
	.int8	89
	.int8	11
	.int8	87
	.int8	11
	.int8	0
	.int8	0
	.int8	5
	.int8	29
	.int8	1
	.int8	49
	.int8	19
	.int8	85
	.int8	23
	.int8	88
	.int8	11
	.int8	89
	.int8	11
	.int8	87
	.int8	11
	.int8	0
	.int8	0
	.int8	6
	.int8	29
	.int8	0
	.int8	49
	.int8	19
	.int8	85
	.int8	23
	.int8	88
	.int8	11
	.int8	89
	.int8	11
	.int8	87
	.int8	11
	.int8	0
	.int8	0
	.int8	0
	.section	.debug_info,"",@
.Lcu_begin0:
	.int32	.Ldebug_info_end0-.Ldebug_info_start0
.Ldebug_info_start0:
	.int16	4
	.int32	.debug_abbrev0
	.int8	4
	.int8	1
	.int32	.Linfo_string0
	.int16	28
	.int32	.Linfo_string1
	.int32	.Lline_table_start0
	.int32	.Linfo_string2
	.int32	.Lfunc_begin0
	.int32	.Lfunc_end0-.Lfunc_begin0
	.int8	2
	.int32	.Linfo_string3
	.int8	1
	.int8	2
	.int32	.Linfo_string4
	.int8	1
	.int8	2
	.int32	.Linfo_string5
	.int8	1
	.int8	3
	.int32	.Lfunc_begin0
	.int32	.Lfunc_end0-.Lfunc_begin0
	.int32	.Linfo_string6
	.int8	4
	.int32	50
	.int32	.Lfunc_begin0
	.int32	.Ltmp3-.Lfunc_begin0
	.int8	3
	.int8	6
	.int8	43
	.int8	5
	.int32	44
	.int32	.Ldebug_ranges0
	.int8	2
	.int8	1
	.int8	70
	.int8	6
	.int32	38
	.int32	.Ldebug_ranges0
	.int8	4
	.int8	47
	.int8	9
	.int8	0
	.int8	0
	.int8	0
	.int8	0
.Ldebug_info_end0:
	.section	.debug_ranges,"",@
.Ldebug_ranges0:
	.int32	.Lfunc_begin0-.Lfunc_begin0
	.int32	.Ltmp0-.Lfunc_begin0
	.int32	.Ltmp1-.Lfunc_begin0
	.int32	.Ltmp2-.Lfunc_begin0
	.int32	0
	.int32	0
	.section	.debug_str,"S",@
.Linfo_string0:
	.asciz	"clang LLVM (rustc version 1.100.1 (20ddd0171 2026-11-25))"
.Linfo_string1:
	.asciz	"lib.rs/@/lib.797b12b0d030dedd-cgu.0"
.Linfo_string2:
	.asciz	"/work/standalone"
.Linfo_string3:
	.asciz	"count_chars"
.Linfo_string4:
	.asciz	"count"
.Linfo_string5:
	.asciz	"greet"
.Linfo_string6:
	.asciz	"call"
	.ident	"rustc version 1.100.1 (20ddd0171 2026-11-25)"
	.section	.custom_section.producers,"",@
	.int8	2
	.int8	8
	.ascii	"language"
	.int8	1
	.int8	4
	.ascii	"Rust"
	.int8	0
	.int8	12
	.ascii	"processed-by"
	.int8	1
	.int8	5
	.ascii	"rustc"
	.int8	30
	.ascii	"1.100.1 (20ddd0171 2026-11-25)"
	.section	.debug_str,"S",@
	.section	.custom_section.target_features,"",@
	.int8	8
	.int8	43
	.int8	11
	.ascii	"bulk-memory"
	.int8	43
	.int8	15
	.ascii	"bulk-memory-opt"
	.int8	43
	.int8	22
	.ascii	"call-indirect-overlong"
	.int8	43
	.int8	10
	.ascii	"multivalue"
	.int8	43
	.int8	15
	.ascii	"mutable-globals"
	.int8	43
	.int8	19
	.ascii	"nontrapping-fptoint"
	.int8	43
	.int8	15
	.ascii	"reference-types"
	.int8	43
	.int8	8
	.ascii	"sign-ext"
	.section	.debug_str,"S",@
	.section	.debug_line,"",@
.Lline_table_start0:
