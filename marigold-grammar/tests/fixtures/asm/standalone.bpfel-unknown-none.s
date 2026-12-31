	.file	"bpf.d2753c54b9c9e117-cgu.0"
	.section	.text.f,"ax",@progbits
	.globl	f
	.p2align	3
	.type	f,@function
f:
.Lfunc_begin0:
	.cfi_sections .debug_frame
	.cfi_startproc
	.file	1 "/work/standalone" "bpf.rs"
	.loc	1 11 49 prologue_end
.Ltmp0:
	r0 = *(u64 *)(r1 + 0)
	.loc	1 11 56 is_stmt 0
.Ltmp1:
	exit
.Ltmp2:
.Ltmp3:
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
	.cfi_endproc

	.section	.text.k,"ax",@progbits
	.globl	k
	.p2align	3
	.type	k,@function
k:
.Lfunc_begin1:
	.cfi_startproc
	.loc	1 13 24 prologue_end is_stmt 1
.Ltmp4:
	r0 = 5
	exit
.Ltmp5:
.Ltmp6:
.Lfunc_end1:
	.size	k, .Lfunc_end1-k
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
	.section	.text.k,"ax",@progbits
.Lsec_end1:
	.section	.debug_aranges,"",@progbits
	.long	60
	.short	2
	.long	.Lcu_begin0
	.byte	8
	.byte	0
	.zero	4,255
	.quad	.Lfunc_begin0
	.quad	.Lsec_end0-.Lfunc_begin0
	.quad	.Lfunc_begin1
	.quad	.Lsec_end1-.Lfunc_begin1
	.quad	0
	.quad	0
	.section	.debug_ranges,"",@progbits
.Ldebug_ranges0:
	.quad	.Lfunc_begin0
	.quad	.Lfunc_end0
	.quad	.Lfunc_begin1
	.quad	.Lfunc_end1
	.quad	0
	.quad	0
	.section	.debug_str,"MS",@progbits,1
.Linfo_string0:
	.asciz	"clang LLVM (rustc version 1.100.1 (20ddd0171 2026-11-25))"
.Linfo_string1:
	.asciz	"bpf.rs/@/bpf.d2753c54b9c9e117-cgu.0"
.Linfo_string2:
	.asciz	"/work/standalone"
	.section	.BTF,"",@progbits
	.short	60319
	.byte	1
	.byte	0
	.long	24
	.long	0
	.long	24
	.long	24
	.long	161
	.long	1
	.long	201326593
	.long	920618176
	.long	127
	.long	201326593
	.long	920618176
	.byte	0
	.byte	102
	.byte	0
	.ascii	".text.f"
	.byte	0
	.ascii	"/work/standalone/bpf.rs"
	.byte	0
	.ascii	"pub unsafe fn f(p: *const u64) -> u64 { let a = *p; a }"
	.byte	0
	.byte	107
	.byte	0
	.ascii	".text.k"
	.byte	0
	.ascii	"pub fn k() -> u64 { 5 }"
	.byte	0
	.section	.BTF.ext,"",@progbits
	.short	60319
	.byte	1
	.byte	0
	.long	32
	.long	0
	.long	36
	.long	36
	.long	68
	.long	104
	.long	0
	.long	8
	.long	3
	.long	1
	.long	.Lfunc_begin0
	.long	1
	.long	129
	.long	1
	.long	.Lfunc_begin1
	.long	2
	.long	16
	.long	3
	.long	2
	.long	.Ltmp0
	.long	11
	.long	71
	.long	11313
	.long	.Ltmp1
	.long	11
	.long	71
	.long	11320
	.long	129
	.long	1
	.long	.Ltmp4
	.long	11
	.long	137
	.long	13336
	.section	.debug_line,"",@progbits
.Lline_table_start0:
