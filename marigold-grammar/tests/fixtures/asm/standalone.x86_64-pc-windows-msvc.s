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
	.section	.text,"xr",one_only,call,unique,0
	.globl	call
	.p2align	4
call:
.Lfunc_begin0:
	.cv_func_id 0
	.cv_file	1 "/work/standalone/lib.rs" "EB049E8D5C43F8F130821ACC8FB2A37861479CEEA380C3D86DFB76555E1D2B20" 3
	.cv_loc	0 1 6 0
.seh_proc call
	.seh_handler __CxxFrameHandler3, @unwind, @except
	pushq	%rbp
	.seh_pushreg %rbp
	pushq	%rsi
	.seh_pushreg %rsi
	subq	$40, %rsp
	.seh_stackalloc 40
	leaq	32(%rsp), %rbp
	.seh_setframe %rbp, 32
	.seh_endprologue
	movq	$-2, (%rbp)
	movl	%ecx, %esi
	.cv_file	2 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf/library/core\\src\\str\\count.rs" "D5514441D5DDEAC011631F3400F7EB0A5650725106ECA8FD2BED9F634FEA7342" 3
	.cv_inline_site_id 1 within 0 inlined_at 1 6 0
	.cv_file	3 "/work/standalone/marigold_fns.rs" "5A88D64AD0E8A9E2907697B2A74FED7FBFDC71D46FA4C800DCAC1CEB66AA34DC" 3
	.cv_inline_site_id 2 within 1 inlined_at 3 1 0
	.cv_file	4 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf/library/core\\src\\str\\iter.rs" "DBB9351FECF6F471A3B820BF755E4D414E84BB380FD4AD043A4011AB8EAD4DF4" 3
	.cv_inline_site_id 3 within 2 inlined_at 4 47 0
	.cv_loc	3 2 33 0
.Ltmp0:
.Ltmp2:
	leaq	anon.53b9e9679a8ea25880376080b76f98ad.0(%rip), %rcx
	movl	$19, %edx
	callq	_RNvNtNtCs5tl1yFn7Ubu_4core3str5count23char_count_general_case
	nop
.Ltmp3:
.Ltmp1:
	.cv_loc	1 3 1 0
	movl	%esi, %ecx
	addq	%rcx, %rax
	addq	$19, %rax
.Ltmp4:
	.cv_loc	0 1 6 0
	.seh_startepilogue
	addq	$40, %rsp
	popq	%rsi
	popq	%rbp
	.seh_endepilogue
	retq
	.seh_handlerdata
	.long	$cppxdata$call@IMGREL
	.section	.text,"xr",one_only,call,unique,0
	.seh_endproc
	.def	"?catch$2@?0?call@4HA";
	.scl	3;
	.type	32;
	.endef
	.p2align	4
"?catch$2@?0?call@4HA":
.seh_proc "?catch$2@?0?call@4HA"
	.seh_handler __CxxFrameHandler3, @unwind, @except
.LBB0_2:
	movq	%rdx, 16(%rsp)
	pushq	%rbp
	.seh_pushreg %rbp
	pushq	%rsi
	.seh_pushreg %rsi
	subq	$40, %rsp
	.seh_stackalloc 40
	leaq	32(%rdx), %rbp
	.seh_endprologue
	callq	_RNvNtCs5tl1yFn7Ubu_4core9panicking19panic_cannot_unwind
	ud2
.Ltmp5:
.Lfunc_end0:
	.seh_handlerdata
	.long	$cppxdata$call@IMGREL
	.section	.text,"xr",one_only,call,unique,0
	.seh_endproc
	.section	.xdata,"dr",associative,call,unique,0
	.p2align	2, 0x0
$cppxdata$call:
	.long	429065506
	.long	2
	.long	$stateUnwindMap$call@IMGREL
	.long	1
	.long	$tryMap$call@IMGREL
	.long	4
	.long	$ip2state$call@IMGREL
	.long	32
	.long	0
	.long	1
$stateUnwindMap$call:
	.long	-1
	.long	0
	.long	-1
	.long	0
$tryMap$call:
	.long	0
	.long	0
	.long	1
	.long	1
	.long	$handlerMap$0$call@IMGREL
$handlerMap$0$call:
	.long	64
	.long	0
	.long	0
	.long	"?catch$2@?0?call@4HA"@IMGREL
	.long	72
$ip2state$call:
	.long	.Lfunc_begin0@IMGREL
	.long	-1
	.long	.Ltmp0@IMGREL
	.long	0
	.long	.Ltmp1@IMGREL
	.long	-1
	.long	"?catch$2@?0?call@4HA"@IMGREL
	.long	1
	.section	.text,"xr",one_only,call,unique,0

	.section	.rdata,"dr",one_only,anon.53b9e9679a8ea25880376080b76f98ad.0,unique,1
anon.53b9e9679a8ea25880376080b76f98ad.0:
	.ascii	"h\303\251llo\342\206\222\346\227\245\346\234\254\360\237\231\202"

	.section	.debug$S,"dr"
	.p2align	2, 0x0
	.long	4
	.long	241
	.long	.Ltmp7-.Ltmp6
.Ltmp6:
	.short	.Ltmp9-.Ltmp8
.Ltmp8:
	.short	4353
	.long	0
	.asciz	"../raw/standalone.lib.797b12b0d030dedd-cgu.0.rcgu.o"
	.p2align	2, 0x0
.Ltmp9:
	.short	.Ltmp11-.Ltmp10
.Ltmp10:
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
.Ltmp11:
.Ltmp7:
	.p2align	2, 0x0
	.long	246
	.long	.Ltmp13-.Ltmp12
.Ltmp12:
	.long	0


	.long	4099
	.cv_filechecksumoffset	3
	.long	1


	.long	4101
	.cv_filechecksumoffset	4
	.long	46


	.long	4103
	.cv_filechecksumoffset	2
	.long	27
.Ltmp13:
	.p2align	2, 0x0
	.section	.debug$S,"dr",associative,call
	.p2align	2, 0x0
	.long	4
	.long	241
	.long	.Ltmp15-.Ltmp14
.Ltmp14:
	.short	.Ltmp17-.Ltmp16
.Ltmp16:
	.short	4423
	.long	0
	.long	0
	.long	0
	.long	.Lfunc_end0-call
	.long	0
	.long	0
	.long	4104
	.secrel32	call
	.secidx	call
	.byte	193
	.asciz	"lib::call"
	.p2align	2, 0x0
.Ltmp17:
	.short	.Ltmp19-.Ltmp18
.Ltmp18:
	.short	4114
	.long	48
	.long	0
	.long	0
	.long	8
	.long	0
	.short	0
	.long	1220624
	.p2align	2, 0x0
.Ltmp19:
	.short	.Ltmp21-.Ltmp20
.Ltmp20:
	.short	4456
	.long	1
	.long	4099
	.p2align	2, 0x0
.Ltmp21:
	.short	.Ltmp23-.Ltmp22
.Ltmp22:
	.short	4429
	.long	0
	.long	0
	.long	4099
	.cv_inline_linetable	1 3 1 .Lfunc_begin0 .Lfunc_end0
	.p2align	2, 0x0
.Ltmp23:
	.short	.Ltmp25-.Ltmp24
.Ltmp24:
	.short	4429
	.long	0
	.long	0
	.long	4101
	.cv_inline_linetable	2 4 46 .Lfunc_begin0 .Lfunc_end0
	.p2align	2, 0x0
.Ltmp25:
	.short	.Ltmp27-.Ltmp26
.Ltmp26:
	.short	4429
	.long	0
	.long	0
	.long	4103
	.cv_inline_linetable	3 2 27 .Lfunc_begin0 .Lfunc_end0
	.p2align	2, 0x0
.Ltmp27:
	.short	2
	.short	4430
	.short	2
	.short	4430
	.short	2
	.short	4430
	.short	2
	.short	4431
.Ltmp15:
	.p2align	2, 0x0
	.cv_linetable	0, call, .Lfunc_end0
	.section	.debug$S,"dr"
	.cv_filechecksums
	.cv_stringtable
	.long	241
	.long	.Ltmp29-.Ltmp28
.Ltmp28:
	.short	.Ltmp31-.Ltmp30
.Ltmp30:
	.short	4428
	.long	4108
	.p2align	2, 0x0
.Ltmp31:
.Ltmp29:
	.p2align	2, 0x0
	.section	.debug$T,"dr"
	.p2align	2, 0x0
	.long	4
	.short	0xa
	.short	0x1605
	.long	0x0
	.asciz	"lib"
	.short	0x6
	.short	0x1201
	.long	0x0
	.short	0xe
	.short	0x1008
	.long	0x3
	.byte	0x0
	.byte	0x0
	.short	0x0
	.long	0x1001
	.short	0x12
	.short	0x1601
	.long	0x1000
	.long	0x1002
	.asciz	"greet"
	.byte	242
	.byte	241
	.short	0x1e
	.short	0x1605
	.long	0x0
	.asciz	"core::str::iter::impl$0"
	.short	0x12
	.short	0x1601
	.long	0x1004
	.long	0x1002
	.asciz	"count"
	.byte	242
	.byte	241
	.short	0x1a
	.short	0x1605
	.long	0x0
	.asciz	"core::str::count"
	.byte	243
	.byte	242
	.byte	241
	.short	0x16
	.short	0x1601
	.long	0x1006
	.long	0x1002
	.asciz	"count_chars"
	.short	0x12
	.short	0x1601
	.long	0x1000
	.long	0x1002
	.asciz	"call"
	.byte	243
	.byte	242
	.byte	241
	.short	0x42
	.short	0x1605
	.long	0x0
	.asciz	"/work/standalone"
	.short	0x2a
	.short	0x1605
	.long	0x0
	.asciz	"lib.rs/@/lib.797b12b0d030dedd-cgu.0"
	.short	0xa
	.short	0x1605
	.long	0x0
	.byte	0
	.byte	243
	.byte	242
	.byte	241
	.short	0x1a
	.short	0x1603
	.short	0x5
	.long	0x1009
	.long	0x100b
	.long	0x100a
	.long	0x100b
	.long	0x100b
	.byte	242
	.byte	241
