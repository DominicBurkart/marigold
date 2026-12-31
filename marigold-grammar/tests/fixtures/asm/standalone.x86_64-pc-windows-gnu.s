	.def	@feat.00;
	.scl	3;
	.type	0;
	.endef
	.globl	@feat.00
@feat.00 = 0
	.att_syntax
	.file	"lib.797b12b0d030dedd-cgu.0"
	.def	call;
	.scl	2;
	.type	32;
	.endef
	.text
	.globl	call
	.p2align	4
call:
.Lfunc_begin0:
	.file	1 "/work/standalone" "lib.rs"
	.loc	1 6 0
.seh_proc call
	.seh_handler rust_eh_personality, @unwind, @except
	pushq	%rsi
	.seh_pushreg %rsi
	subq	$32, %rsp
	.seh_stackalloc 32
	.seh_endprologue
	movl	%ecx, %esi
.Ltmp0:
.Ltmp3:
	.file	2 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core\\src\\str\\count.rs"
	.loc	2 33 9 prologue_end
	leaq	.Lanon.53b9e9679a8ea25880376080b76f98ad.0(%rip), %rcx
	movl	$19, %edx
	callq	_RNvNtNtCs5Q2p3U2EMfu_4core3str5count23char_count_general_case
.Ltmp4:
.Ltmp1:
	.file	3 "/work/standalone" "marigold_fns.rs"
	.loc	3 1 90
	movl	%esi, %ecx
	.loc	3 1 60 is_stmt 0
	addq	%rcx, %rax
	addq	$19, %rax
.Ltmp5:
	.seh_startepilogue
	.loc	1 6 53 epilogue_begin is_stmt 1
	addq	$32, %rsp
	popq	%rsi
	.seh_endepilogue
	retq
.LBB0_2:
.Ltmp2:
	.loc	1 6 1
	callq	_RNvNtCs5Q2p3U2EMfu_4core9panicking19panic_cannot_unwind
	ud2
.Ltmp6:
.Lfunc_end0:
	.file	4 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core\\src\\str\\iter.rs"
	.seh_handlerdata
	.text
	.seh_endproc
	.section	.xdata,"dr"
	.p2align	2, 0x0
GCC_except_table0:
.Lexception0:
	.byte	255
	.byte	0
	.uleb128 .Lttbase0-.Lttbaseref0
.Lttbaseref0:
	.byte	1
	.uleb128 .Lcst_end0-.Lcst_begin0
.Lcst_begin0:
	.uleb128 .Ltmp0-.Lfunc_begin0
	.uleb128 .Ltmp1-.Ltmp0
	.uleb128 .Ltmp2-.Lfunc_begin0
	.byte	1
.Lcst_end0:
	.byte	127
	.byte	0
	.p2align	2, 0x0
.Lttbase0:
	.byte	0
	.p2align	2, 0x0
	.text

	.section	.rdata,"dr"
.Lanon.53b9e9679a8ea25880376080b76f98ad.0:
	.ascii	"h\303\251llo\342\206\222\346\227\245\346\234\254\360\237\231\202"

	.section	.debug$S,"dr"
	.p2align	2, 0x0
	.long	4
	.long	241
	.long	.Ltmp8-.Ltmp7
.Ltmp7:
	.short	.Ltmp10-.Ltmp9
.Ltmp9:
	.short	4353
	.long	0
	.asciz	"../raw/standalone.lib.797b12b0d030dedd-cgu.0.rcgu.o"
	.p2align	2, 0x0
.Ltmp10:
	.short	.Ltmp12-.Ltmp11
.Ltmp11:
	.short	4412
	.long	21
	.short	208
	.short	1
	.short	100
	.short	1
	.short	0
	.short	23015
	.short	0
	.short	0
	.short	0
	.asciz	"clang LLVM (rustc version 1.100.1 (20ddd0171 2026-11-25))"
	.p2align	2, 0x0
.Ltmp12:
.Ltmp8:
	.p2align	2, 0x0
	.section	.debug_abbrev,"dr"
	.byte	1
	.byte	17
	.byte	1
	.byte	37
	.byte	14
	.byte	19
	.byte	5
	.byte	3
	.byte	14
	.byte	16
	.byte	23
	.byte	27
	.byte	14
	.byte	17
	.byte	1
	.byte	18
	.byte	6
	.byte	0
	.byte	0
	.byte	2
	.byte	46
	.byte	0
	.byte	3
	.byte	14
	.byte	32
	.byte	11
	.byte	0
	.byte	0
	.byte	3
	.byte	46
	.byte	1
	.byte	17
	.byte	1
	.byte	18
	.byte	6
	.byte	3
	.byte	14
	.byte	0
	.byte	0
	.byte	4
	.byte	29
	.byte	1
	.byte	49
	.byte	19
	.byte	17
	.byte	1
	.byte	18
	.byte	6
	.byte	88
	.byte	11
	.byte	89
	.byte	11
	.byte	87
	.byte	11
	.byte	0
	.byte	0
	.byte	5
	.byte	29
	.byte	0
	.byte	49
	.byte	19
	.byte	17
	.byte	1
	.byte	18
	.byte	6
	.byte	88
	.byte	11
	.byte	89
	.byte	11
	.byte	87
	.byte	11
	.byte	0
	.byte	0
	.byte	0
	.section	.debug_info,"dr"
.Lcu_begin0:
	.long	.Ldebug_info_end0-.Ldebug_info_start0
.Ldebug_info_start0:
	.short	4
	.secrel32	.debug_abbrev
	.byte	8
	.byte	1
	.secrel32	.Linfo_string0
	.short	28
	.secrel32	.Linfo_string1
	.secrel32	.Lline_table_start0
	.secrel32	.Linfo_string2
	.quad	.Lfunc_begin0
	.long	.Lfunc_end0-.Lfunc_begin0
	.byte	2
	.secrel32	.Linfo_string3
	.byte	1
	.byte	2
	.secrel32	.Linfo_string4
	.byte	1
	.byte	2
	.secrel32	.Linfo_string5
	.byte	1
	.byte	3
	.quad	.Lfunc_begin0
	.long	.Lfunc_end0-.Lfunc_begin0
	.secrel32	.Linfo_string6
	.byte	4
	.long	54
	.quad	.Ltmp3
	.long	.Ltmp5-.Ltmp3
	.byte	1
	.byte	6
	.byte	43
	.byte	4
	.long	48
	.quad	.Ltmp3
	.long	.Ltmp4-.Ltmp3
	.byte	3
	.byte	1
	.byte	70
	.byte	5
	.long	42
	.quad	.Ltmp3
	.long	.Ltmp4-.Ltmp3
	.byte	4
	.byte	47
	.byte	9
	.byte	0
	.byte	0
	.byte	0
	.byte	0
.Ldebug_info_end0:
	.text
.Lsec_end0:
	.section	.debug_aranges,"dr"
	.long	44
	.short	2
	.secrel32	.Lcu_begin0
	.byte	8
	.byte	0
	.zero	4,255
	.quad	.Lfunc_begin0
	.quad	.Lsec_end0-.Lfunc_begin0
	.quad	0
	.quad	0
	.section	.debug_str,"dr"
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
	.section	.debug_line,"dr"
.Lline_table_start0:
