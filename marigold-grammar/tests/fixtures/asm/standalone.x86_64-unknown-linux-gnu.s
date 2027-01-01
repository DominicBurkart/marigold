	.att_syntax
	.file	"inline_asm.9d937179a4c50d2c-cgu.0"
	.section	.text.f,"ax",@progbits
	.globl	f
	.prefalign	4, .Lfunc_end0, nop
	.type	f,@function
f:
.Lfunc_begin0:
	.file	1 "/work/standalone" "inline_asm.rs"
	.loc	1 4 0
	.cfi_startproc
	pushq	%rax
	.cfi_def_cfa_offset 16
.Ltmp0:
	.loc	1 4 32 prologue_end
	#APP

	lock
	incl	(%rdi)

	#NO_APP
	.loc	1 4 79 epilogue_begin is_stmt 0
	popq	%rax
	.cfi_def_cfa_offset 8
	retq
.Ltmp1:
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.cfi_endproc

	.section	.text.g,"ax",@progbits
	.globl	g
	.prefalign	4, .Lfunc_end1, nop
	.type	g,@function
g:
.Lfunc_begin1:
	.loc	1 6 0 is_stmt 1
	.cfi_startproc
	pushq	%rax
	.cfi_def_cfa_offset 16
.Ltmp2:
	.loc	1 6 32 prologue_end
	#APP

	lock
	incl	(%rdi)

	#NO_APP
	.loc	1 6 81 epilogue_begin is_stmt 0
	popq	%rax
	.cfi_def_cfa_offset 8
	retq
.Ltmp3:
.Lfunc_end1:
	.size	g, .Lfunc_end1-g
	.cfi_endproc

	.section	.text.h,"ax",@progbits
	.globl	h
	.prefalign	4, .Lfunc_end2, nop
	.type	h,@function
h:
.Lfunc_begin2:
	.loc	1 8 0 is_stmt 1
	.cfi_startproc
	pushq	%rax
	.cfi_def_cfa_offset 16
.Ltmp4:
	.loc	1 8 31 prologue_end
	movl	$5, %ecx
	xorl	%eax, %eax
	#APP

	rep		stosb	%al, %es:(%rdi)

	#NO_APP
	.loc	1 8 94 epilogue_begin is_stmt 0
	popq	%rax
	.cfi_def_cfa_offset 8
	retq
.Ltmp5:
.Lfunc_end2:
	.size	h, .Lfunc_end2-h
	.cfi_endproc

	.section	.text.k,"ax",@progbits
	.globl	k
	.prefalign	4, .Lfunc_end3, nop
	.type	k,@function
k:
.Lfunc_begin3:
	.loc	1 10 0 is_stmt 1
	.cfi_startproc
	pushq	%rax
	.cfi_def_cfa_offset 16
.Ltmp6:
	.loc	1 10 32 prologue_end
	#APP

	lock		incl	(%rdi)

	#NO_APP
	.loc	1 10 78 epilogue_begin is_stmt 0
	popq	%rax
	.cfi_def_cfa_offset 8
	retq
.Ltmp7:
.Lfunc_end3:
	.size	k, .Lfunc_end3-k
	.cfi_endproc

	.section	.text.m,"ax",@progbits
	.globl	m
	.prefalign	4, .Lfunc_end4, nop
	.type	m,@function
m:
.Lfunc_begin4:
	.loc	1 12 0 is_stmt 1
	.cfi_startproc
	pushq	%rax
	.cfi_def_cfa_offset 16
.Ltmp8:
	.loc	1 12 32 prologue_end
	#APP

	xacquire
	lock		incl	(%rdi)

	#NO_APP
	.loc	1 12 87 epilogue_begin is_stmt 0
	popq	%rax
	.cfi_def_cfa_offset 8
	retq
.Ltmp9:
.Lfunc_end4:
	.size	m, .Lfunc_end4-m
	.cfi_endproc

	.section	.debug_abbrev,"",@progbits
	.byte	1
	.byte	17
	.byte	0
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
	.byte	85
	.byte	23
	.byte	0
	.byte	0
	.byte	0
	.section	.debug_info,"",@progbits
.Lcu_begin0:
	.long	.Ldebug_info_end0-.Ldebug_info_start0
.Ldebug_info_start0:
	.short	4
	.long	.debug_abbrev
	.byte	8
	.byte	1
	.long	.Linfo_string0
	.short	28
	.long	.Linfo_string1
	.long	.Lline_table_start0
	.long	.Linfo_string2
	.quad	0
	.long	.Ldebug_ranges0
.Ldebug_info_end0:
	.section	.text.f,"ax",@progbits
.Lsec_end0:
	.section	.text.g,"ax",@progbits
.Lsec_end1:
	.section	.text.h,"ax",@progbits
.Lsec_end2:
	.section	.text.k,"ax",@progbits
.Lsec_end3:
	.section	.text.m,"ax",@progbits
.Lsec_end4:
	.section	.debug_aranges,"",@progbits
	.long	108
	.short	2
	.long	.Lcu_begin0
	.byte	8
	.byte	0
	.zero	4,255
	.quad	.Lfunc_begin0
	.quad	.Lsec_end0-.Lfunc_begin0
	.quad	.Lfunc_begin1
	.quad	.Lsec_end1-.Lfunc_begin1
	.quad	.Lfunc_begin2
	.quad	.Lsec_end2-.Lfunc_begin2
	.quad	.Lfunc_begin3
	.quad	.Lsec_end3-.Lfunc_begin3
	.quad	.Lfunc_begin4
	.quad	.Lsec_end4-.Lfunc_begin4
	.quad	0
	.quad	0
	.section	.debug_ranges,"",@progbits
.Ldebug_ranges0:
	.quad	.Lfunc_begin0
	.quad	.Lfunc_end0
	.quad	.Lfunc_begin1
	.quad	.Lfunc_end1
	.quad	.Lfunc_begin2
	.quad	.Lfunc_end2
	.quad	.Lfunc_begin3
	.quad	.Lfunc_end3
	.quad	.Lfunc_begin4
	.quad	.Lfunc_end4
	.quad	0
	.quad	0
	.section	.debug_str,"MS",@progbits,1
.Linfo_string0:
	.asciz	"clang LLVM (rustc version 1.100.1 (20ddd0171 2026-11-25))"
.Linfo_string1:
	.asciz	"inline_asm.rs/@/inline_asm.9d937179a4c50d2c-cgu.0"
.Linfo_string2:
	.asciz	"/work/standalone"
	.ident	"rustc version 1.100.1 (20ddd0171 2026-11-25)"
	.section	".note.GNU-stack","",@progbits
	.section	.debug_line,"",@progbits
.Lline_table_start0:
