	.syntax	unified
	.eabi_attribute	67, "2.09"
	.eabi_attribute	6, 10
	.eabi_attribute	7, 65
	.eabi_attribute	8, 1
	.eabi_attribute	9, 2
	.fpu	vfpv3-d16
	.eabi_attribute	34, 1
	.eabi_attribute	15, 1
	.eabi_attribute	16, 1
	.eabi_attribute	17, 2
	.eabi_attribute	20, 1
	.eabi_attribute	21, 1
	.eabi_attribute	23, 3
	.eabi_attribute	24, 1
	.eabi_attribute	25, 1
	.eabi_attribute	28, 1
	.eabi_attribute	38, 1
	.eabi_attribute	18, 4
	.eabi_attribute	14, 0
	.file	"mgasm.33eff5b5fd9f57e5-cgu.0"
	.section	.text._RINvNtCs4KUdKMMhjNn_3std2rt10lang_startuECs4ssB4Iq2ArV_5mgasm,"ax",%progbits
	.hidden	_RINvNtCs4KUdKMMhjNn_3std2rt10lang_startuECs4ssB4Iq2ArV_5mgasm
	.globl	_RINvNtCs4KUdKMMhjNn_3std2rt10lang_startuECs4ssB4Iq2ArV_5mgasm
	.p2align	2
	.type	_RINvNtCs4KUdKMMhjNn_3std2rt10lang_startuECs4ssB4Iq2ArV_5mgasm,%function
	.code	32
	.file	1 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/rt.rs"
	.file	2 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/ptr/mod.rs"
	.file	3 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/mem/mod.rs"
	.file	4 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/boxed.rs"
	.file	5 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/alloc.rs"
	.file	6 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/alloc/layout.rs"
	.file	7 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/mem/alignment.rs"
	.file	8 "/cargo/registry/tokio-1.55.1" "src/runtime/task/mod.rs"
	.file	9 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/sync/atomic.rs"
	.file	10 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/sync.rs"
	.file	11 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/raw_vec/mod.rs"
	.file	12 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/num/uint_macros.rs"
	.file	13 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/os/fd/owned.rs"
	.file	14 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/ptr/non_null.rs"
	.file	15 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/vec/mod.rs"
	.file	16 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/ptr/mut_ptr.rs"
	.file	17 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/collections/vec_deque/mod.rs"
	.file	18 "/cargo/registry/futures-util-0.3.34" "src/stream/futures_unordered/mod.rs"
	.file	19 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/ptr/const_ptr.rs"
	.file	20 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/vec/into_iter.rs"
	.file	21 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/iter/traits/exact_size.rs"
	.file	22 "/cargo/registry/futures-util-0.3.34" "src/stream/futures_unordered/ready_to_run_queue.rs"
	.file	23 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/task/wake.rs"
	.file	24 "/cargo/registry/futures-util-0.3.34" "src/stream/futures_unordered/task.rs"
	.file	25 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/panicking.rs"
	.file	26 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/cell.rs"
	.file	27 "/cargo/registry/tokio-1.55.1" "src/runtime/scheduler/multi_thread/queue.rs"
	.file	28 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/thread/functions.rs"
	.file	29 "/cargo/registry/tokio-1.55.1" "src/loom/std/atomic_u32.rs"
	.file	30 "/cargo/registry/tokio-1.55.1" "src/loom/std/unsafe_cell.rs"
	.file	31 "/cargo/registry/tokio-1.55.1" "src/util/atomic_cell.rs"
	.file	32 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/option.rs"
	.file	33 "/cargo/registry/tokio-1.55.1" "src/sync/oneshot.rs"
	.file	34 "/cargo/registry/tokio-1.55.1" "src/loom/std/atomic_usize.rs"
	.file	35 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/ops/function.rs"
	.file	36 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/sys/backtrace.rs"
	.file	37 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/hint.rs"
	.file	38 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/mem/manually_drop.rs"
	.file	39 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/sys/thread_local/native/eager.rs"
	.file	40 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/sys/thread_local/mod.rs"
	.file	52 "/cargo/registry/futures-util-0.3.34" "src/stream/stream/mod.rs"
	.file	53 "/cargo/registry/serde_core-1.0.230" "src/ser/impls.rs"
	.file	54 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/array/mod.rs"
	.file	55 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/slice/mod.rs"
	.file	56 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/io/impls.rs"
	.file	57 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/io/impls.rs"
	.file	58 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/vec/spec_extend.rs"
	.file	75 "/cargo/registry/tokio-1.55.1" "src/runtime/scheduler/multi_thread/mod.rs"
	.file	76 "/cargo/registry/tokio-1.55.1" "src/util/rand/rt.rs"
	.file	77 "/cargo/registry/tokio-1.55.1" "src/runtime/context/scoped.rs"
	.file	78 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/panic.rs"
	.file	79 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/panic/unwind_safe.rs"
	.file	80 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/future/poll_fn.rs"
	.file	82 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/alloc/mod.rs"
	.file	85 "/cargo/registry/futures-util-0.3.34" "src/stream/iter.rs"
	.file	86 "/cargo/registry/futures-util-0.3.34" "src/fns.rs"
	.file	87 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/alloc/src/string.rs"
	.file	88 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/io/write.rs"
	.file	89 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/io/error/repr_unpacked.rs"
	.file	90 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/io/error.rs"
	.file	91 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/io/error/os_functions_atomic.rs"
_RNCNvCs4ssB4Iq2ArV_5mgasm4main0B3_:
.Lfunc_begin40:
	.file	41 "/work/proj" "src/main.rs"
	.loc	41 61 0 is_stmt 1
	.fnstart
	.cfi_startproc
	.save	{r4, r5, r6, r7, r8, r9, r10, r11, lr}
	push	{r4, r5, r6, r7, r8, r9, r10, r11, lr}
	.cfi_def_cfa_offset 36
	.cfi_offset lr, -4
	.cfi_offset r11, -8
	.cfi_offset r10, -12
	.cfi_offset r9, -16
	.cfi_offset r8, -20
	.cfi_offset r7, -24
	.cfi_offset r6, -28
	.cfi_offset r5, -32
	.cfi_offset r4, -36
	.pad	#92
	sub	sp, sp, #92
	.cfi_def_cfa_offset 128
	mov	r10, r0
.Ltmp1506:
	.loc	41 61 1 prologue_end
	ldrb	r0, [r0]
	mov	r11, r1
	adr	r1, .LJTI40_0
	ldr	r0, [r1, r0, lsl #2]
	add	pc, r1, r0
	.loc	41 0 1 is_stmt 0
	.p2align	2
.LJTI40_0:
	.long	.LBB40_2-.LJTI40_0
	.long	.LBB40_23-.LJTI40_0
	.long	.LBB40_22-.LJTI40_0
	.long	.LBB40_3-.LJTI40_0
	.long	.LBB40_12-.LJTI40_0
.LBB40_2:
	.loc	41 61 151
	mov	r0, #0
	strb	r0, [r10, #1]
	b	.LBB40_4
.LBB40_3:
.Ltmp1507:
	.file	42 "/work/proj" "src/marigold_gen.rs"
	.loc	42 1 1 is_stmt 1
	ldrb	r0, [r10, #1]
	cmp	r0, #0
	bne	.LBB40_20
.LBB40_4:
.Ltmp1508:
	.loc	5 156 9
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc35___rust_no_alloc_shim_is_unstable_v2
	.loc	5 158 9
	mov	r0, #8
	mov	r1, #4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc12___rust_alloc
.Ltmp1509:
	.loc	4 258 5
	cmp	r0, #0
	beq	.LBB40_15
.Ltmp1510:
	.loc	4 0 0 is_stmt 0
	mov	r6, r0
	mov	r4, #0
.Ltmp1511:
	.loc	4 305 56 is_stmt 1
	mov	r1, #10
	str	r4, [r6]
	str	r1, [r6, #4]
.Ltmp1512:
	.loc	5 156 9
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc35___rust_no_alloc_shim_is_unstable_v2
	.loc	5 158 9
	mov	r0, #8
	mov	r1, #4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc12___rust_alloc
.Ltmp1513:
	.loc	4 258 5
	cmp	r0, #0
	beq	.LBB40_16
.Ltmp1514:
	.loc	42 13 46
	ldr	r9, .LCPI40_3
	mov	r1, #1
	mov	r8, r0
.Ltmp1515:
	.loc	42 11 10
	str	r0, [sp, #28]
.Ltmp1516:
	.loc	10 447 34
	mvn	r0, #0
.Ltmp1517:
	.loc	42 13 46
.LPC40_3:
	add	r9, pc, r9
	stm	r8, {r6, r9}
.Ltmp1518:
	.loc	42 11 10
	str	r1, [sp, #32]
	str	r1, [sp, #24]
.Ltmp1519:
	.loc	10 447 34
	str	r4, [sp, #72]
	str	r4, [sp, #60]
	str	r0, [sp, #56]
	str	r1, [sp, #52]
	str	r1, [sp, #48]
	str	r4, [sp, #76]
	str	r4, [sp, #80]
	str	r4, [sp, #84]
	strh	r1, [sp, #88]
.Ltmp1520:
	.loc	5 156 9
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc35___rust_no_alloc_shim_is_unstable_v2
	.loc	5 158 9
	mov	r0, #44
	mov	r1, #4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc12___rust_alloc
	add	r9, sp, #48
.Ltmp1521:
	.loc	4 258 5
	cmp	r0, #0
.Ltmp1522:
	.loc	10 447 34
	add	r4, r9, #8
.Ltmp1523:
	.loc	4 258 5
	beq	.LBB40_17
.Ltmp1524:
	.loc	4 0 5 is_stmt 0
	str	r4, [sp, #4]
.Ltmp1525:
	.loc	4 305 56 is_stmt 1
	mov	r2, r9
	ldm	r2!, {r3, r4, r5, r6, r7}
	mov	r12, r0
	mov	lr, #1
	stm	r12!, {r3, r4, r5, r6, r7}
	ldm	r2, {r1, r3, r4, r5, r6, r7}
	stm	r12, {r1, r3, r4, r5, r6, r7}
.Ltmp1526:
	.loc	10 447 34
	mov	r4, #0
.Ltmp1527:
	.loc	10 1940 18
	add	r1, r0, #8
.Ltmp1528:
	.loc	10 447 34
	str	r1, [sp, #76]
	str	r1, [sp, #72]
	str	r4, [sp, #68]
	str	r4, [sp, #60]
	str	r0, [sp, #56]
	str	lr, [sp, #52]
	str	lr, [sp, #48]
.Ltmp1529:
	.loc	5 156 9
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc35___rust_no_alloc_shim_is_unstable_v2
	.loc	5 158 9
	mov	r0, #32
	mov	r1, #4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc12___rust_alloc
.Ltmp1530:
	.loc	4 258 5
	cmp	r0, #0
	beq	.LBB40_18
.Ltmp1531:
	.loc	4 305 56
	ldm	r9!, {r2, r3, r6, r7}
	mov	r1, r0
.Ltmp1532:
	.loc	16 971 18
	add	r5, r8, #8
.Ltmp1533:
	.loc	4 305 56
	stm	r1!, {r2, r3, r6, r7}
	ldm	r9, {r2, r3, r6, r7}
	stm	r1, {r2, r3, r6, r7}
	add	r6, sp, #36
.Ltmp1534:
	.file	43 "/cargo/registry/futures-util-0.3.34" "src/stream/select_all.rs"
	.loc	43 137 19
	mov	r7, #1
.Ltmp1535:
	.loc	43 43 9
	strb	r4, [sp, #44]
	str	r4, [sp, #40]
	str	r0, [sp, #36]
.Ltmp1536:
	.loc	43 137 19
	str	r5, [sp, #60]
.Ltmp1537:
	.loc	2 1758 9
	ldrd	r2, r3, [r8]
.Ltmp1538:
	.loc	43 137 19
	str	r7, [sp, #56]
	str	r8, [sp, #48]
.Ltmp302:
.Ltmp1539:
	.loc	43 65 20
	mov	r1, r2
	mov	r0, r6
	mov	r2, r3
	bl	_RNvMs4_NtNtCs23Qzwsa11nr_12futures_util6stream17futures_unorderedINtB5_16FuturesUnorderedINtNtNtB7_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEE4pushCs4ssB4Iq2ArV_5mgasm
.Ltmp1540:
.Ltmp303:
	.loc	5 205 14
	mov	r0, r8
	mov	r1, #8
	mov	r2, #4
.Ltmp1541:
	.loc	43 0 0 is_stmt 0
	add	r4, r6, #4
.Ltmp1542:
	.loc	5 205 14
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1543:
	.loc	43 141 51 is_stmt 1
	ldr	r0, [sp, #36]
	ldr	r2, [r4]
	ldr	r1, [r4, #4]
.Ltmp1544:
	.loc	41 61 151
	cmp	r0, #0
.Ltmp1545:
	.loc	42 17 2
	strb	r7, [r10, #1]
.Ltmp1546:
	.loc	41 61 151
	beq	.LBB40_13
	str	r2, [sp, #12]
	str	r0, [sp, #8]
	str	r1, [sp, #16]
.Ltmp1547:
	.loc	5 156 9
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc35___rust_no_alloc_shim_is_unstable_v2
	.loc	5 158 9
	mov	r0, #12
	mov	r1, #4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc12___rust_alloc
.Ltmp1548:
	.loc	4 258 5
	cmp	r0, #0
	beq	.LBB40_19
.Ltmp1549:
	.loc	4 305 56
	add	r3, sp, #8
	ldm	r3, {r1, r2, r3}
.Ltmp1550:
	.loc	41 61 101
	ldr	r5, .LCPI40_5
.Ltmp1551:
	.loc	4 305 56
	stm	r0, {r1, r2, r3}
.Ltmp1552:
	.loc	41 61 101
.LPC40_5:
	add	r5, pc, r5
	str	r0, [r10, #8]
	str	r5, [r10, #12]
	b	.LBB40_40
.LBB40_12:
.Ltmp1553:
	.loc	41 61 195 is_stmt 0
	ldr	r0, [r10, #4]
	b	.LBB40_41
.Ltmp1554:
.LBB40_13:
	.loc	41 0 195
	mov	r5, #3
.LBB40_14:
	.loc	41 61 0 is_stmt 1
	strb	r5, [r10]
	mov	r0, r7
	.loc	41 61 0 epilogue_begin is_stmt 0
	add	sp, sp, #92
	pop	{r4, r5, r6, r7, r8, r9, r10, r11, pc}
.LBB40_15:
.Ltmp351:
.Ltmp1555:
	.loc	4 260 19 is_stmt 1
	mov	r0, #4
	mov	r1, #8
	bl	_RNvNtCslvomK0CpVM2_5alloc5alloc18handle_alloc_error
.Ltmp352:
	b	.LBB40_39
.Ltmp1556:
.LBB40_16:
.Ltmp348:
	.loc	4 260 19 is_stmt 0
	mov	r0, #4
	mov	r1, #8
	bl	_RNvNtCslvomK0CpVM2_5alloc5alloc18handle_alloc_error
.Ltmp349:
	b	.LBB40_39
.Ltmp1557:
.LBB40_17:
.Ltmp339:
	.loc	4 260 19
	mov	r0, #4
	mov	r1, #44
	bl	_RNvNtCslvomK0CpVM2_5alloc5alloc18handle_alloc_error
.Ltmp340:
	b	.LBB40_39
.Ltmp1558:
.LBB40_18:
.Ltmp333:
	.loc	4 260 19
	mov	r0, #4
	mov	r1, #32
	bl	_RNvNtCslvomK0CpVM2_5alloc5alloc18handle_alloc_error
.Ltmp334:
	b	.LBB40_39
.Ltmp1559:
.LBB40_19:
.Ltmp327:
	.loc	4 260 19
	mov	r0, #4
	mov	r1, #12
	bl	_RNvNtCslvomK0CpVM2_5alloc5alloc18handle_alloc_error
.Ltmp328:
	b	.LBB40_39
.Ltmp1560:
.LBB40_20:
	.loc	42 1 1 is_stmt 1
	cmp	r0, #1
	bne	.LBB40_24
	ldr	r0, .LCPI40_2
.LPC40_2:
	add	r0, pc, r0
.Ltmp299:
	bl	_RNvNtNtCsiK91Hj7JRZu_4core9panicking11panic_const28panic_const_async_fn_resumed
.Ltmp300:
	b	.LBB40_39
.Ltmp1561:
.LBB40_22:
	.loc	41 61 1
	ldr	r0, .LCPI40_1
.LPC40_1:
	add	r0, pc, r0
	bl	_RNvNtNtCsiK91Hj7JRZu_4core9panicking11panic_const34panic_const_async_fn_resumed_panic
.LBB40_23:
	ldr	r0, .LCPI40_0
.LPC40_0:
	add	r0, pc, r0
	bl	_RNvNtNtCsiK91Hj7JRZu_4core9panicking11panic_const28panic_const_async_fn_resumed
.LBB40_24:
.Ltmp1562:
	.loc	42 1 1
	ldr	r0, .LCPI40_4
.LPC40_4:
	add	r0, pc, r0
.Ltmp297:
	bl	_RNvNtNtCsiK91Hj7JRZu_4core9panicking11panic_const34panic_const_async_fn_resumed_panic
.Ltmp298:
	b	.LBB40_39
.LBB40_25:
.Ltmp304:
	.loc	42 0 1 is_stmt 0
	mov	r7, r0
.Ltmp1563:
	.loc	20 284 13 is_stmt 1
	str	r5, [sp, #52]
.Ltmp305:
	add	r0, sp, #48
.Ltmp1564:
	.loc	43 139 5
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtNtCslvomK0CpVM2_5alloc3vec9into_iter8IntoIterINtNtB4_3pin3PinINtNtBI_5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEECs4ssB4Iq2ArV_5mgasm
.Ltmp1565:
.Ltmp306:
.Ltmp307:
	.loc	43 0 5 is_stmt 0
	add	r0, sp, #36
	.loc	43 142 1 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtNtCs23Qzwsa11nr_12futures_util6stream10select_all9SelectAllINtNtB4_3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEECs4ssB4Iq2ArV_5mgasm
.Ltmp308:
	b	.LBB40_38
.Ltmp1566:
.LBB40_27:
.Ltmp301:
	.loc	43 0 1 is_stmt 0
	mov	r7, r0
	.loc	41 61 1 is_stmt 1
	mov	r0, #2
	strb	r0, [r10]
	mov	r0, r7
	bl	_Unwind_Resume
.LBB40_28:
.Ltmp329:
	.loc	41 0 1 is_stmt 0
	mov	r7, r0
.Ltmp330:
	add	r0, sp, #8
.Ltmp1567:
	.loc	4 308 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtNtCs23Qzwsa11nr_12futures_util6stream10select_all9SelectAllINtNtB4_3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEECs4ssB4Iq2ArV_5mgasm
.Ltmp331:
	b	.LBB40_69
.LBB40_29:
.Ltmp332:
	.loc	4 300 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp1568:
.LBB40_30:
.Ltmp335:
	.loc	4 0 5 is_stmt 0
	mov	r7, r0
.Ltmp336:
.Ltmp1569:
	.loc	2 848 1 is_stmt 1
	ldr	r0, [sp, #4]
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtNtNtCs23Qzwsa11nr_12futures_util6stream17futures_unordered18ready_to_run_queue15ReadyToRunQueueINtNtNtBI_6stream11into_future12StreamFutureINtNtB4_3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEEECs4ssB4Iq2ArV_5mgasm
.Ltmp337:
	b	.LBB40_33
.Ltmp1570:
.LBB40_31:
.Ltmp338:
	.loc	4 300 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp1571:
.LBB40_32:
.Ltmp341:
	.loc	4 0 5 is_stmt 0
	mov	r7, r0
.Ltmp342:
.Ltmp1572:
	.loc	2 848 1 is_stmt 1
	mov	r0, r4
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtNtNtCs23Qzwsa11nr_12futures_util6stream17futures_unordered4task4TaskINtNtNtBI_6stream11into_future12StreamFutureINtNtB4_3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEEECs4ssB4Iq2ArV_5mgasm
.Ltmp1573:
.Ltmp343:
.LBB40_33:
.Ltmp345:
	.loc	2 0 1 is_stmt 0
	add	r0, sp, #24
	.loc	43 142 1 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtCslvomK0CpVM2_5alloc3vec3VecINtNtB4_3pin3PinINtNtBG_5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEECs4ssB4Iq2ArV_5mgasm
.Ltmp346:
	b	.LBB40_38
.LBB40_34:
.Ltmp344:
.Ltmp1574:
	.loc	4 300 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp1575:
.LBB40_35:
.Ltmp347:
	.loc	43 130 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp1576:
.LBB40_36:
.Ltmp350:
	.loc	43 0 1 is_stmt 0
	mov	r7, r0
.Ltmp1577:
	.loc	5 205 14 is_stmt 1
	mov	r0, r6
	mov	r1, #8
	mov	r2, #4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
	b	.LBB40_38
.Ltmp1578:
.LBB40_37:
.Ltmp353:
	.loc	5 0 14 is_stmt 0
	mov	r7, r0
.LBB40_38:
	.loc	42 1 1 is_stmt 1
	mov	r0, #2
	strb	r0, [r10, #1]
.Ltmp1579:
	.loc	41 61 1
	mov	r0, #2
	strb	r0, [r10]
	mov	r0, r7
	bl	_Unwind_Resume
.LBB40_39:
	.loc	41 0 0 is_stmt 0
	.inst	0xe7ffdefe
.LBB40_40:
.Ltmp1580:
	.loc	41 61 182 is_stmt 1
	add	r0, r10, #8
	str	r0, [r10, #4]
.LBB40_41:
.Ltmp1581:
	.file	44 "/cargo/registry/futures-util-0.3.34" "src/stream/stream/next.rs"
	.loc	44 32 21
	ldrd	r0, r1, [r0]
.Ltmp1582:
	.file	45 "/cargo/registry/futures-core-0.3.34" "src/stream.rs"
	.loc	45 130 9
	ldr	r2, [r1, #12]
.Ltmp309:
	.loc	45 130 33 is_stmt 0
	mov	r1, r11
	blx	r2
.Ltmp1583:
.Ltmp310:
	.loc	41 61 195 is_stmt 1
	cmp	r0, #0
	beq	.LBB40_54
	cmp	r0, #2
	beq	.LBB40_53
.Ltmp1584:
	.loc	41 0 0 is_stmt 0
	mov	r7, r1
.Ltmp1585:
	.loc	5 156 9 is_stmt 1
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc35___rust_no_alloc_shim_is_unstable_v2
	.loc	5 158 9
	mov	r0, #128
	mov	r1, #1
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc12___rust_alloc
.Ltmp1586:
	.loc	11 453 9
	cmp	r0, #0
	beq	.LBB40_58
.Ltmp1587:
	.file	46 "/cargo/registry/serde_json-1.0.158" "src/ser.rs"
	.loc	46 0 0 is_stmt 0
	mov	r6, r0
.Ltmp1588:
	.file	47 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/num/int_macros.rs"
	.loc	47 2490 17 is_stmt 1
	cmp	r7, #0
	mov	r0, r7
	rsbmi	r0, r0, #0
.Ltmp315:
	add	r5, sp, #48
.Ltmp1589:
	.file	48 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/slice/index.rs"
	.loc	48 102 24
	add	r1, r5, #1
.Ltmp1590:
	.file	49 "/cargo/registry/itoa-1.0.19" "src/lib.rs"
	.loc	49 170 27
	bl	_RNvXst_CsiLTZ4qR4rXM_4itoamNtB5_8Unsigned3fmt
.Ltmp316:
	.loc	49 170 17 is_stmt 0
	add	r1, r0, #1
	.loc	49 174 20 is_stmt 1
	cmn	r7, #1
	ble	.LBB40_52
.Ltmp1591:
	.loc	48 380 27
	rsb	r7, r1, #11
.Ltmp1592:
	.loc	15 2932 12
	cmp	r1, #11
	beq	.LBB40_49
.Ltmp1593:
.LBB40_48:
	.loc	48 90 24
	add	r1, r5, r1
.Ltmp1594:
	.loc	2 574 14
	mov	r0, r6
	mov	r2, r7
	bl	memcpy
.Ltmp1595:
.LBB40_49:
	.loc	41 57 9
	ldr	r0, .LCPI40_6
.Ltmp1596:
	.file	50 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/result.rs"
	.loc	50 1183 16
	mov	r2, #128
.Ltmp1597:
	.loc	41 57 9
	ldr	r1, .LCPI40_7
.Ltmp1598:
	.loc	41 57 9 is_stmt 0
.LPC40_6:
	add	r0, pc, r0
.Ltmp1599:
	.loc	50 1183 16 is_stmt 1
	str	r7, [sp, #44]
.Ltmp1600:
	.loc	41 57 9
.LPC40_7:
	add	r1, pc, r1
	str	r1, [sp, #52]
	add	r1, sp, #36
.Ltmp1601:
	.loc	50 1183 16
	str	r6, [sp, #40]
	str	r2, [sp, #36]
.Ltmp1602:
	.loc	41 57 9
	str	r1, [sp, #48]
.Ltmp318:
	add	r1, sp, #48
.Ltmp1603:
	.loc	41 57 9 is_stmt 0
	bl	_RNvNtNtCs4KUdKMMhjNn_3std2io5stdio6__print
.Ltmp319:
	ldr	r1, [sp, #36]
.Ltmp1604:
	.loc	11 655 39 is_stmt 1
	cmp	r1, #0
	beq	.LBB40_40
.Ltmp1605:
	.loc	41 57 9
	ldr	r0, [sp, #40]
.Ltmp1606:
	.loc	5 205 14
	mov	r2, #1
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1607:
	.loc	5 345 9
	b	.LBB40_40
.Ltmp1608:
.LBB40_52:
	.file	51 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/mem/maybe_uninit.rs"
	.loc	51 575 9
	mov	r1, #45
	strb	r1, [r5, r0]
	mov	r1, r0
.Ltmp1609:
	.loc	48 380 27
	rsb	r7, r1, #11
.Ltmp1610:
	.loc	15 2932 12
	cmp	r1, #11
	bne	.LBB40_48
	b	.LBB40_49
.Ltmp1611:
.LBB40_53:
	.loc	15 0 12 is_stmt 0
	mov	r7, #1
	mov	r5, #4
	.loc	41 61 0 is_stmt 1
	strb	r5, [r10]
	mov	r0, r7
	.loc	41 61 0 epilogue_begin is_stmt 0
	add	sp, sp, #92
	pop	{r4, r5, r6, r7, r8, r9, r10, r11, pc}
.LBB40_54:
	.loc	41 61 233
	ldr	r9, [r10, #12]
	ldr	r6, [r10, #8]
.Ltmp1612:
	.loc	2 848 1 is_stmt 1
	ldr	r1, [r9]
	cmp	r1, #0
	beq	.LBB40_56
.Ltmp312:
	mov	r0, r6
	blx	r1
.Ltmp313:
.LBB40_56:
.Ltmp1613:
	.loc	3 468 14
	ldr	r1, [r9, #4]
	mov	r7, #0
	mov	r5, #1
.Ltmp1614:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB40_14
.Ltmp1615:
	.loc	3 642 14
	ldr	r2, [r9, #8]
.Ltmp1616:
	.loc	5 205 14
	mov	r0, r6
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1617:
	.loc	41 61 0
	strb	r5, [r10]
	mov	r0, r7
	.loc	41 61 0 epilogue_begin is_stmt 0
	add	sp, sp, #92
	pop	{r4, r5, r6, r7, r8, r9, r10, r11, pc}
.LBB40_58:
.Ltmp321:
.Ltmp1618:
	.loc	11 462 25 is_stmt 1
	mov	r0, #1
	mov	r1, #128
	bl	_RNvNtCslvomK0CpVM2_5alloc7raw_vec12handle_error
.Ltmp322:
	b	.LBB40_39
.Ltmp1619:
.LBB40_59:
.Ltmp314:
	.loc	3 468 14
	ldr	r1, [r9, #4]
	mov	r7, r0
.Ltmp1620:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB40_69
.Ltmp1621:
	.loc	3 642 14
	ldr	r2, [r9, #8]
.Ltmp1622:
	.loc	5 205 14
	mov	r0, r6
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1623:
	.loc	41 61 1
	mov	r0, #2
	strb	r0, [r10]
	mov	r0, r7
	bl	_Unwind_Resume
.LBB40_61:
.Ltmp320:
.Ltmp1624:
	.loc	41 57 9
	ldr	r1, [sp, #36]
	mov	r7, r0
.Ltmp1625:
	.loc	11 655 39
	cmp	r1, #0
	beq	.LBB40_68
.Ltmp1626:
	.loc	41 57 9
	ldr	r0, [sp, #40]
	b	.LBB40_64
.LBB40_63:
.Ltmp317:
	.loc	41 0 9 is_stmt 0
	mov	r7, r0
.Ltmp1627:
	.loc	5 205 14 is_stmt 1
	mov	r0, r6
	mov	r1, #128
.Ltmp1628:
.LBB40_64:
	.loc	41 57 0
	mov	r2, #1
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1629:
	.loc	5 345 9
	b	.LBB40_68
.Ltmp1630:
.LBB40_65:
.Ltmp311:
	.loc	5 0 9 is_stmt 0
	b	.LBB40_67
.LBB40_66:
.Ltmp323:
.LBB40_67:
	mov	r7, r0
.LBB40_68:
	.loc	41 61 233 is_stmt 1
	ldrd	r0, r1, [r10, #8]
.Ltmp324:
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtB4_3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEECs4ssB4Iq2ArV_5mgasm
.Ltmp325:
.LBB40_69:
	.loc	41 61 1
	mov	r0, #2
	strb	r0, [r10]
	mov	r0, r7
	bl	_Unwind_Resume
.LBB40_70:
.Ltmp326:
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp1631:
	.loc	41 0 1 is_stmt 0
.Ltmp1632:
	.p2align	2
.LCPI40_0:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.27-(.LPC40_0+8)
.LCPI40_1:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.27-(.LPC40_1+8)
.LCPI40_2:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.25-(.LPC40_2+8)
.LCPI40_3:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.23-(.LPC40_3+8)
.LCPI40_4:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.25-(.LPC40_4+8)
.LCPI40_5:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.48-(.LPC40_5+8)
.LCPI40_6:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.28-(.LPC40_6+8)
.LCPI40_7:
	.long	_RNvXsq_NtCslvomK0CpVM2_5alloc6stringNtB5_6StringNtNtCsiK91Hj7JRZu_4core3fmt7Display3fmt-(.LPC40_7+8)
.Lfunc_end40:
	.size	_RNCNvCs4ssB4Iq2ArV_5mgasm4main0B3_, .Lfunc_end40-_RNCNvCs4ssB4Iq2ArV_5mgasm4main0B3_
	.cfi_endproc

_RNvCs4ssB4Iq2ArV_5mgasm4main:
.Lfunc_begin42:
	.loc	41 61 0 is_stmt 1
	.fnstart
	.cfi_startproc
	.save	{r4, r5, r6, r7, r8, r9, r10, r11, lr}
	push	{r4, r5, r6, r7, r8, r9, r10, r11, lr}
	.cfi_def_cfa_offset 36
	.cfi_offset lr, -4
	.cfi_offset r11, -8
	.cfi_offset r10, -12
	.cfi_offset r9, -16
	.cfi_offset r8, -20
	.cfi_offset r7, -24
	.cfi_offset r6, -28
	.cfi_offset r5, -32
	.cfi_offset r4, -36
	.pad	#516
	sub	sp, sp, #516
	.cfi_def_cfa_offset 552
.Ltmp1637:
	.loc	41 61 1 prologue_end
	mov	r0, #0
	strb	r0, [sp, #24]
.Ltmp354:
	add	r0, sp, #136
.Ltmp1638:
	.loc	41 61 159 is_stmt 0
	bl	_RNvMNtNtCsaHHVq7Btlj_5tokio7runtime7builderNtB2_7Builder16new_multi_thread
.Ltmp355:
.Ltmp1639:
	.file	59 "/cargo/registry/tokio-1.55.1" "src/runtime/builder.rs"
	.loc	59 2015 9 is_stmt 1
	add	lr, sp, #256
	movw	r0, #257
	mov	r5, #1
	strh	r0, [lr, #25]
.Ltmp357:
	add	r4, sp, #88
	add	r1, sp, #136
.Ltmp1640:
	.loc	41 61 159
	mov	r0, r4
	bl	_RNvMNtNtCsaHHVq7Btlj_5tokio7runtime7builderNtB2_7Builder5build
.Ltmp358:
.Ltmp1641:
	.loc	50 1182 15
	ldr	r0, [sp, #88]
	.loc	50 1182 9 is_stmt 0
	cmp	r0, #2
	beq	.LBB42_189
	.loc	50 0 9
	add	r10, sp, #40
	.loc	50 1183 16 is_stmt 1
	ldm	r4!, {r1, r2, r3, r6, r7}
	mov	r0, r10
	stm	r0!, {r1, r2, r3, r6, r7}
	ldm	r4, {r1, r2, r3, r5, r6, r7}
	stm	r0, {r1, r2, r3, r5, r6, r7}
.Ltmp1642:
	.loc	41 61 1
	ldrb	r5, [sp, #24]
	ldr	r6, [sp, #32]
	ldr	r11, [sp, #36]
.Ltmp359:
	add	r0, sp, #300
.Ltmp1643:
	.file	60 "/cargo/registry/tokio-1.55.1" "src/runtime/runtime.rs"
	.loc	60 391 27
	mov	r1, r10
	bl	_RNvMNtNtCsaHHVq7Btlj_5tokio7runtime7runtimeNtB2_7Runtime5enter
.Ltmp360:
.Ltmp1644:
	.loc	60 393 15
	ldr	r0, [sp, #40]
	.loc	60 393 9 is_stmt 0
	cmp	r0, #1
	bne	.LBB42_10
.Ltmp1645:
	.file	61 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/sys/thread_local/native/mod.rs"
	.loc	61 68 25 is_stmt 1
	ldr	r0, .LCPI42_35
.LPC42_1:
	ldr	r1, [pc, r0]
	bl	__aeabi_read_tp
	add	r4, r0, r1
.Ltmp1646:
	.loc	26 558 18
	ldrb	r0, [r4, #56]
.Ltmp1647:
	.loc	39 35 16
	cmp	r0, #0
	bne	.LBB42_194
.Ltmp1648:
	.loc	26 558 18
	ldrb	r0, [r4, #50]
.Ltmp1649:
	.file	62 "/cargo/registry/tokio-1.55.1" "src/runtime/context/runtime.rs"
	.loc	62 40 12
	cmp	r0, #2
	bne	.LBB42_197
.LBB42_7:
.Ltmp1650:
	.file	63 "/cargo/registry/tokio-1.55.1" "src/runtime/scheduler/mod.rs"
	.loc	63 207 27
	ldr	r0, [sp, #68]
	mov	r2, #1
	.loc	63 92 13
	ldr	r1, [sp, #72]
.Ltmp1651:
	.loc	3 978 49
	strb	r2, [r4, #50]
.Ltmp1652:
	.loc	63 92 13
	mov	r2, #624
	cmp	r0, #0
	str	r6, [sp, #20]
	movwne	r2, #400
	add	r0, r1, r2
.Ltmp1653:
.Ltmp597:
	.loc	62 49 52
	bl	_RNvMs_NtNtNtCsaHHVq7Btlj_5tokio4util4rand2rtNtB4_16RngSeedGenerator9next_seed
.Ltmp598:
	.loc	62 0 0 is_stmt 0
	mov	r6, r0
.Ltmp1654:
	.loc	26 558 18 is_stmt 1
	ldr	r0, [r4, #36]
.Ltmp1655:
	.loc	62 0 0 is_stmt 0
	mov	r7, r1
.Ltmp1656:
	.loc	32 1065 9 is_stmt 1
	cmp	r0, #1
	bne	.LBB42_15
.Ltmp1657:
	.loc	26 558 18
	ldrd	r8, r9, [r4, #40]
.Ltmp1658:
	.loc	32 1069 5
	b	.LBB42_17
.Ltmp1659:
.LBB42_10:
	.file	64 "/cargo/registry/tokio-1.55.1" "src/macros/pin.rs"
	.loc	64 128 22
	add	r3, sp, #24
.Ltmp1660:
	.loc	61 68 25
	ldr	r7, .LCPI42_36
.Ltmp1661:
	.loc	64 128 22
	add	r12, sp, #316
	ldm	r3, {r0, r1, r2, r3}
	stm	r12, {r1, r2, r3}
.Ltmp1662:
	.loc	61 68 25
.LPC42_0:
	ldr	r1, [pc, r7]
.Ltmp1663:
	.loc	64 128 22
	str	r0, [sp, #312]
.Ltmp1664:
	.loc	61 68 25
	bl	__aeabi_read_tp
	add	r4, r0, r1
.Ltmp1665:
	.loc	26 558 18
	ldrb	r0, [r4, #56]
.Ltmp1666:
	.loc	39 35 16
	cmp	r0, #0
	bne	.LBB42_199
.Ltmp1667:
	.loc	26 558 18
	ldrb	r0, [r4, #50]
.Ltmp1668:
	.loc	62 40 12
	cmp	r0, #2
	bne	.LBB42_210
.LBB42_12:
.Ltmp1669:
	.loc	63 207 27
	ldr	r0, [sp, #68]
	mov	r2, #0
	.loc	63 92 13
	ldr	r1, [sp, #72]
.Ltmp1670:
	.loc	3 978 49
	strb	r2, [r4, #50]
.Ltmp1671:
	.loc	63 92 13
	mov	r2, #624
	cmp	r0, #0
	movwne	r2, #400
	add	r0, r1, r2
.Ltmp1672:
.Ltmp366:
	.loc	62 49 52
	bl	_RNvMs_NtNtNtCsaHHVq7Btlj_5tokio4util4rand2rtNtB4_16RngSeedGenerator9next_seed
.Ltmp367:
	.loc	62 0 0 is_stmt 0
	mov	r7, r0
.Ltmp1673:
	.loc	26 558 18 is_stmt 1
	ldr	r0, [r4, #36]
.Ltmp1674:
	.loc	62 0 0 is_stmt 0
	mov	r5, r1
.Ltmp1675:
	.loc	32 1065 9 is_stmt 1
	cmp	r0, #1
	bne	.LBB42_40
.Ltmp1676:
	.loc	26 558 18
	ldrd	r8, r9, [r4, #40]
.Ltmp1677:
	.loc	32 1069 5
	b	.LBB42_42
.Ltmp1678:
.LBB42_15:
.Ltmp599:
	.loc	35 250 5
	bl	_RNvMs_NtNtCsaHHVq7Btlj_5tokio4util4randNtB4_8FastRand3new
.Ltmp1679:
.Ltmp600:
	.loc	35 0 5 is_stmt 0
	mov	r8, r0
	mov	r9, r1
.LBB42_17:
.Ltmp1680:
	.loc	3 978 49 is_stmt 1
	add	r1, r4, #36
	mov	r0, #1
.Ltmp1681:
	.loc	60 396 0
	add	r2, r10, #28
.Ltmp1682:
	.loc	3 978 49
	stm	r1, {r0, r6, r7}
.Ltmp601:
	add	r0, sp, #88
.Ltmp1683:
	.loc	62 58 27
	mov	r1, r4
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7currentNtB4_7Context11set_current
.Ltmp1684:
.Ltmp602:
	.file	65 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/thread/local.rs"
	.loc	65 463 9
	ldr	r0, [sp, #88]
.Ltmp1685:
	.file	66 "/cargo/registry/tokio-1.55.1" "src/util/rand.rs"
	.loc	66 44 12
	orrs	r1, r8, r9
	.loc	66 44 9 is_stmt 0
	movweq	r9, #1
.Ltmp1686:
	.loc	62 56 13 is_stmt 1
	str	r8, [sp, #100]
.Ltmp1687:
	.loc	65 427 9
	cmn	r0, #2
.Ltmp1688:
	.loc	62 56 13
	str	r9, [sp, #104]
.Ltmp1689:
	.loc	65 427 9
	beq	.LBB42_198
	.loc	65 428 16
	add	r7, sp, #92
	add	r12, sp, #368
.Ltmp1690:
	.loc	62 64 12
	cmn	r0, #1
.Ltmp1691:
	.loc	65 428 16
	ldm	r7, {r1, r2, r3, r7}
	stm	r12, {r1, r2, r3, r7}
.Ltmp1692:
	.loc	62 64 12
	beq	.LBB42_197
	.loc	62 64 17 is_stmt 0
	add	r7, sp, #368
	add	r12, sp, #88
	ldm	r7, {r1, r2, r3, r7}
	stm	r12, {r0, r1, r2, r3, r7}
.Ltmp603:
.Ltmp1693:
	.file	67 "/cargo/registry/tokio-1.55.1" "src/runtime/context/blocking.rs"
	.loc	67 65 24 is_stmt 1
	bl	_RNvMs2_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThread3new
.Ltmp604:
	str	r0, [sp, #496]
	add	r0, sp, #496
	str	r1, [sp, #500]
.Ltmp608:
.Ltmp1694:
	.file	68 "/cargo/registry/tokio-1.55.1" "src/runtime/park.rs"
	.loc	68 394 26
	bl	_RNvMs2_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThread5waker
.Ltmp609:
	.loc	68 394 0 is_stmt 0
	mov	r9, r0
.Ltmp1695:
	.loc	50 2176 9 is_stmt 1
	cmp	r0, #0
	beq	.LBB42_139
.Ltmp1696:
	.loc	64 128 22
	add	r7, sp, #24
.Ltmp1697:
	.loc	68 394 21
	str	r1, [sp, #352]
	mov	r1, #0
	add	r6, sp, #408
.Ltmp1698:
	.loc	64 128 22
	ldm	r7, {r0, r2, r3, r7}
	add	r5, sp, #496
	add	r10, sp, #328
.Ltmp1699:
	.loc	23 374 9
	str	r1, [sp, #416]
	add	r1, sp, #348
	str	r1, [sp, #412]
	movw	r8, #32769
	str	r1, [sp, #408]
.Ltmp1700:
	.loc	64 128 22
	add	r1, sp, #448
	stm	r1, {r0, r2, r3, r7}
	add	r7, sp, #448
.Ltmp1701:
	.loc	68 394 21
	str	r9, [sp, #348]
.Ltmp1702:
.LBB42_24:
	.loc	26 558 18
	ldrb	r0, [r4, #56]
.Ltmp1703:
	.loc	39 35 16
	cmp	r0, #0
	bne	.LBB42_31
.Ltmp1704:
.LBB42_25:
	.loc	26 558 18
	ldrb	r0, [r4, #48]
	ldrb	r1, [r4, #49]
.Ltmp1705:
	.loc	3 978 49
	strh	r8, [r4, #48]
.Ltmp1706:
.LBB42_26:
	.file	69 "/cargo/registry/tokio-1.55.1" "src/runtime/context.rs"
	.loc	69 141 13
	strb	r1, [sp, #329]
	strb	r0, [sp, #328]
.Ltmp1707:
.Ltmp615:
	.loc	68 400 71
	mov	r0, r7
	mov	r1, r6
	bl	_RNCNvCs4ssB4Iq2ArV_5mgasm4main0B3_
.Ltmp1708:
.Ltmp616:
	.file	70 "/cargo/registry/tokio-1.55.1" "src/task/coop/mod.rs"
	.loc	70 0 0 is_stmt 0
	mov	r11, r0
.Ltmp1709:
	.loc	2 848 1 is_stmt 1
	ldrb	r0, [sp, #328]
	cmp	r0, #2
	beq	.LBB42_29
.Ltmp621:
.Ltmp1710:
	.loc	2 848 1 is_stmt 0
	mov	r0, r10
	bl	_RNvXNvNtNtCsaHHVq7Btlj_5tokio4task4coop11with_budgetNtB2_10ResetGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp1711:
.Ltmp622:
.LBB42_29:
	.loc	68 400 20 is_stmt 1
	cmp	r11, #0
	beq	.LBB42_34
.Ltmp1712:
.Ltmp629:
	.loc	68 404 18
	mov	r0, r5
	bl	_RNvMs2_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThread4park
.Ltmp630:
	b	.LBB42_24
.LBB42_31:
.Ltmp1713:
	.loc	39 35 16
	cmp	r0, #2
	beq	.LBB42_26
.Ltmp1714:
.Ltmp613:
	.loc	39 55 13
	ldr	r1, .LCPI42_7
	mov	r0, r4
.LPC42_7:
	add	r1, pc, r1
	bl	_RNvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local11destructors10linux_like8register
.Ltmp614:
.Ltmp1715:
	.loc	3 978 49
	mov	r0, #0
	strb	r0, [r4, #56]
	b	.LBB42_25
.Ltmp1716:
.LBB42_34:
	.loc	2 61 1
	ldrb	r0, [sp, #448]
	cmp	r0, #4
	bne	.LBB42_39
	.loc	2 61 233 is_stmt 0
	ldr	r5, [sp, #460]
	ldr	r4, [sp, #456]
.Ltmp1717:
	.loc	2 848 1 is_stmt 1
	ldr	r1, [r5]
	cmp	r1, #0
	beq	.LBB42_37
.Ltmp623:
	mov	r0, r4
	blx	r1
.Ltmp624:
.LBB42_37:
.Ltmp1718:
	.loc	3 468 14
	ldr	r1, [r5, #4]
.Ltmp1719:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB42_39
.Ltmp1720:
	.loc	3 642 14
	ldr	r2, [r5, #8]
.Ltmp1721:
	.loc	5 205 14
	mov	r0, r4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1722:
.LBB42_39:
	.loc	68 406 5
	ldr	r1, [sp, #348]
	ldr	r0, [sp, #352]
.Ltmp1723:
	.loc	23 675 18
	ldr	r1, [r1, #12]
.Ltmp626:
	blx	r1
.Ltmp627:
	b	.LBB42_144
.Ltmp1724:
.LBB42_40:
.Ltmp368:
	.loc	35 250 5
	bl	_RNvMs_NtNtCsaHHVq7Btlj_5tokio4util4randNtB4_8FastRand3new
.Ltmp1725:
.Ltmp369:
	.loc	35 0 5 is_stmt 0
	mov	r8, r0
	mov	r9, r1
.LBB42_42:
	.loc	60 394 0 is_stmt 1
	add	r6, r10, #28
.Ltmp1726:
	.loc	3 978 49
	mov	r0, #1
	str	r0, [r4, #36]
	str	r7, [r4, #40]
	str	r5, [r4, #44]
.Ltmp370:
	add	r0, sp, #88
.Ltmp1727:
	.loc	62 58 27
	mov	r1, r4
	mov	r2, r6
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7currentNtB4_7Context11set_current
.Ltmp1728:
.Ltmp371:
	.loc	65 463 9
	ldr	r0, [sp, #88]
.Ltmp1729:
	.loc	66 44 12
	orrs	r1, r8, r9
	.loc	66 44 9 is_stmt 0
	movweq	r9, #1
.Ltmp1730:
	.loc	62 56 13 is_stmt 1
	str	r8, [sp, #100]
.Ltmp1731:
	.loc	65 427 9
	cmn	r0, #2
.Ltmp1732:
	.loc	62 56 13
	str	r9, [sp, #104]
.Ltmp1733:
	.loc	65 427 9
	beq	.LBB42_200
	.loc	65 428 16
	add	r7, sp, #92
	add	r12, sp, #328
.Ltmp1734:
	.loc	62 64 12
	cmn	r0, #1
.Ltmp1735:
	.loc	65 428 16
	ldm	r7, {r1, r2, r3, r7}
	stm	r12, {r1, r2, r3, r7}
.Ltmp1736:
	.loc	62 64 12
	beq	.LBB42_210
	.loc	62 64 17 is_stmt 0
	add	r7, sp, #328
	add	r12, sp, #348
	ldm	r7, {r1, r2, r3, r7}
	stm	r12, {r0, r1, r2, r3, r7}
.Ltmp372:
.Ltmp1737:
	.file	71 "/cargo/registry/tokio-1.55.1" "src/runtime/scheduler/current_thread/mod.rs"
	.loc	71 216 33 is_stmt 1
	mov	r0, r6
	bl	_RNvMs1_NtNtCsaHHVq7Btlj_5tokio7runtime9schedulerNtB5_6Handle17as_current_thread
.Ltmp1738:
.Ltmp373:
.Ltmp374:
	.loc	60 394 0
	orr	r7, r10, #4
	mov	r5, r0
	add	r0, sp, #368
.Ltmp1739:
	.loc	71 222 42
	mov	r2, r5
	mov	r1, r7
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_threadNtB2_13CurrentThread9take_core
.Ltmp375:
	.loc	71 222 37 is_stmt 0
	ldr	r0, [sp, #368]
	add	r11, sp, #488
	add	r6, sp, #88
	str	r5, [sp, #20]
	.loc	71 222 24
	cmp	r0, #2
	bne	.LBB42_83
.Ltmp1740:
	.loc	71 0 24
	add	r0, r11, #4
	str	r0, [sp, #8]
	add	r1, r10, #8
	add	r0, sp, #448
	add	r8, sp, #408
	add	r5, sp, #312
	movw	r9, #32769
	str	r7, [sp, #16]
	str	r1, [sp, #12]
.LBB42_49:
.Ltmp376:
	mov	r10, r0
	.loc	71 229 48 is_stmt 1
	bl	_RNvMs5_NtNtCsaHHVq7Btlj_5tokio4sync6notifyNtB5_6Notify8notified
.Ltmp377:
.Ltmp1741:
	.loc	64 128 22
	mov	r0, r10
	mov	r1, r6
	ldm	r0!, {r2, r3, r6, r7}
	stm	r1!, {r2, r3, r6, r7}
	ldm	r0, {r2, r3, r6, r7}
	stm	r1, {r2, r3, r6, r7}
	add	r6, sp, #88
.Ltmp378:
.Ltmp1742:
	.loc	67 65 24
	bl	_RNvMs2_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThread3new
.Ltmp379:
	add	lr, sp, #512
	add	r7, lr, #1
	str	r0, [sp, #488]
	str	r1, [sp, #492]
.Ltmp380:
.Ltmp1743:
	.loc	68 394 26
	mov	r0, r11
	bl	_RNvMs2_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThread5waker
.Ltmp381:
.Ltmp1744:
	.loc	50 2176 9
	cmp	r0, #0
	beq	.LBB42_213
.Ltmp1745:
	.loc	68 394 21
	str	r0, [sp, #496]
.Ltmp1746:
	.loc	23 374 9
	mov	r0, #0
	str	r0, [sp, #416]
	add	r0, sp, #496
.Ltmp1747:
	.loc	68 394 21
	str	r1, [sp, #500]
.Ltmp1748:
	.loc	23 374 9
	str	r0, [sp, #412]
	str	r0, [sp, #408]
	b	.LBB42_55
.Ltmp1749:
.LBB42_54:
.Ltmp560:
	.loc	68 404 18
	mov	r0, r11
	bl	_RNvMs2_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThread4park
.Ltmp561:
.LBB42_55:
.Ltmp1750:
	.loc	26 558 18
	ldrb	r0, [r4, #56]
.Ltmp1751:
	.loc	39 35 16
	cmp	r0, #0
	bne	.LBB42_63
.Ltmp1752:
.LBB42_56:
	.loc	26 558 18
	ldrb	r0, [r4, #48]
	ldrb	r1, [r4, #49]
.Ltmp1753:
	.loc	3 978 49
	strh	r9, [r4, #48]
.Ltmp1754:
.LBB42_57:
	.loc	69 141 13
	strb	r1, [sp, #514]
	strb	r0, [sp, #513]
.Ltmp1755:
.Ltmp384:
	.loc	71 234 50
	mov	r0, r6
	mov	r1, r8
	bl	_RNvXsa_NtNtCsaHHVq7Btlj_5tokio4sync6notifyNtB5_8NotifiedNtNtNtCsiK91Hj7JRZu_4core6future6future6Future4poll
.Ltmp385:
	.loc	71 234 32 is_stmt 0
	cmp	r0, #0
	beq	.LBB42_66
.Ltmp528:
.Ltmp1756:
	.loc	71 238 65 is_stmt 1
	mov	r0, r5
	mov	r1, r8
	bl	_RNCNvCs4ssB4Iq2ArV_5mgasm4main0B3_
.Ltmp1757:
.Ltmp529:
	.loc	2 848 1
	ldrb	r1, [sp, #513]
.Ltmp1758:
	.loc	71 233 0
	cmp	r0, #0
	beq	.LBB42_127
.Ltmp1759:
	.loc	2 848 1
	cmp	r1, #2
	beq	.LBB42_54
.Ltmp558:
.Ltmp1760:
	.loc	2 848 1 is_stmt 0
	mov	r0, r7
	bl	_RNvXNvNtNtCsaHHVq7Btlj_5tokio4task4coop11with_budgetNtB2_10ResetGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp559:
	b	.LBB42_54
.Ltmp1761:
.LBB42_63:
	.loc	39 35 16 is_stmt 1
	cmp	r0, #2
	beq	.LBB42_57
.Ltmp1762:
.Ltmp382:
	.loc	39 55 13
	ldr	r1, .LCPI42_15
	mov	r0, r4
.LPC42_15:
	add	r1, pc, r1
	bl	_RNvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local11destructors10linux_like8register
.Ltmp383:
.Ltmp1763:
	.loc	3 978 49
	mov	r0, #0
	strb	r0, [r4, #56]
	b	.LBB42_56
.Ltmp1764:
.LBB42_66:
	.loc	2 848 1
	ldrb	r0, [sp, #513]
	cmp	r0, #2
	beq	.LBB42_68
.Ltmp386:
.Ltmp1765:
	.loc	2 848 1 is_stmt 0
	mov	r0, r7
	bl	_RNvXNvNtNtCsaHHVq7Btlj_5tokio4task4coop11with_budgetNtB2_10ResetGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp1766:
.Ltmp387:
.LBB42_68:
	.loc	68 406 5 is_stmt 1
	ldr	r1, [sp, #496]
	ldr	r0, [sp, #500]
.Ltmp1767:
	.loc	23 675 18
	ldr	r1, [r1, #12]
.Ltmp389:
	blx	r1
.Ltmp1768:
.Ltmp390:
.Ltmp392:
	.loc	2 848 1
	mov	r0, r11
	bl	_RNvXs3_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThreadNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp393:
.Ltmp1769:
	.loc	2 848 1 is_stmt 0
	ldr	r0, [sp, #488]
	cmp	r0, #0
	beq	.LBB42_74
	cmp	r0, #1
	bne	.LBB42_78
.Ltmp1770:
	.loc	14 454 20 is_stmt 1
	ldr	r0, [sp, #492]
.Ltmp1771:
	.loc	9 4374 24
	dmb	ish
.LBB42_73:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_73
	b	.LBB42_76
.Ltmp1772:
.LBB42_74:
	.loc	14 454 20
	ldr	r0, [sp, #492]
.Ltmp1773:
	.loc	9 4374 24
	dmb	ish
.LBB42_75:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_75
.Ltmp1774:
.LBB42_76:
	.loc	10 2986 12
	cmp	r1, #1
	bne	.LBB42_78
.Ltmp1775:
	.loc	9 4818 24
	dmb	ish
.Ltmp1776:
.Ltmp395:
	.loc	10 3030 18
	add	r0, r11, #4
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcNtNtNtCsaHHVq7Btlj_5tokio7runtime4park5InnerE9drop_slowBM_
.Ltmp1777:
.Ltmp396:
.LBB42_78:
.Ltmp398:
	.loc	2 848 1
	mov	r0, r6
	bl	_RNvXsb_NtNtCsaHHVq7Btlj_5tokio4sync6notifyNtB5_8NotifiedNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp399:
	ldr	r1, [sp, #104]
	ldr	r7, [sp, #16]
.Ltmp1778:
	.loc	2 848 1 is_stmt 0
	cmp	r1, #0
	beq	.LBB42_81
.Ltmp1779:
	.loc	2 848 1
	ldr	r0, [sp, #108]
.Ltmp1780:
	.loc	23 675 18 is_stmt 1
	ldr	r1, [r1, #12]
.Ltmp404:
	blx	r1
.Ltmp1781:
.Ltmp405:
.LBB42_81:
.Ltmp406:
	.loc	71 222 42
	ldr	r2, [sp, #20]
	add	r0, sp, #368
	mov	r1, r7
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_threadNtB2_13CurrentThread9take_core
.Ltmp407:
	.loc	71 222 37 is_stmt 0
	ldr	r0, [sp, #368]
	ldr	r1, [sp, #12]
	.loc	71 222 24
	cmp	r0, #2
	mov	r0, r10
	beq	.LBB42_49
.LBB42_83:
	.loc	71 0 24
	add	r5, sp, #368
	add	r9, sp, #408
	.loc	71 222 29
	ldm	r5!, {r1, r2, r3, r7}
	mov	r0, r9
	stm	r0!, {r1, r2, r3, r7}
	ldm	r5, {r1, r2, r3, r6, r7}
	stm	r0, {r1, r2, r3, r6, r7}
.Ltmp1782:
	.loc	14 454 20 is_stmt 1
	ldr	r0, [sp, #20]
	ldr	r7, [r0]
.Ltmp1783:
.Ltmp409:
	.loc	71 226 40
	bl	_RNvNtNtCs4KUdKMMhjNn_3std6thread7current7current
.Ltmp410:
.Ltmp1784:
	.file	72 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/std/src/thread/thread.rs"
	.loc	72 236 9
	ldrd	r2, r3, [r0, #8]
.Ltmp1785:
	.loc	71 226 40
	str	r0, [sp, #88]
.Ltmp411:
	.loc	71 223 21
	add	r0, r7, #128
	.loc	71 226 26
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime7metrics6workerNtB2_13WorkerMetrics13set_thread_id
.Ltmp412:
.Ltmp1786:
	.loc	14 454 20
	ldr	r0, [sp, #88]
.Ltmp1787:
	.loc	9 4374 24
	dmb	ish
.LBB42_86:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_86
.Ltmp1788:
	.loc	10 2986 12
	cmp	r1, #1
	bne	.LBB42_89
.Ltmp1789:
	.loc	9 4818 24
	dmb	ish
.Ltmp416:
	add	r0, sp, #88
.Ltmp1790:
	.loc	10 3030 18
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcNtNtNtCs4KUdKMMhjNn_3std6thread6thread5InnerNtNtBM_5alloc6SystemE9drop_slowBM_
.Ltmp1791:
.Ltmp417:
.LBB42_89:
	.loc	71 1006 36
	ldr	r1, .LCPI42_16
	add	r8, sp, #448
.Ltmp1792:
	.loc	71 227 28
	ldm	r9!, {r2, r3, r6, r7}
	mov	r0, r8
.Ltmp1793:
	.loc	71 1006 36
.LPC42_16:
	add	r1, pc, r1
.Ltmp1794:
	.loc	71 227 28
	stm	r0!, {r2, r3, r6, r7}
	ldm	r9, {r2, r3, r5, r6, r7}
	stm	r0, {r2, r3, r5, r6, r7}
.Ltmp421:
.Ltmp1795:
	.loc	71 1006 36
	mov	r0, r8
	bl	_RNvMs3_NtNtCsaHHVq7Btlj_5tokio7runtime9schedulerNtB5_7Context21expect_current_thread
.Ltmp422:
	.loc	71 0 0 is_stmt 0
	mov	r9, r0
.Ltmp1796:
	.loc	26 558 18 is_stmt 1
	ldr	r0, [r0, #4]
.Ltmp1797:
	.loc	26 2069 9
	cmp	r0, #0
	bne	.LBB42_201
.Ltmp1798:
	.loc	3 977 22
	ldr	r5, [r9, #8]
.Ltmp1799:
	.loc	3 978 49
	mvn	r0, #0
	mov	r1, #0
.Ltmp1800:
	.loc	32 969 9
	cmp	r5, #0
.Ltmp1801:
	.loc	3 978 49
	strd	r0, r1, [r9, #4]
	beq	.LBB42_202
.Ltmp1802:
	.loc	3 978 49 is_stmt 0
	str	r1, [r9, #4]
.Ltmp1803:
	.loc	26 558 18 is_stmt 1
	ldrb	r0, [r4, #56]
.Ltmp1804:
	.loc	39 35 16
	cmp	r0, #0
	bne	.LBB42_205
.Ltmp1805:
.LBB42_93:
	.loc	26 558 18
	ldr	r0, [r4, #32]
	str	r0, [sp, #20]
.Ltmp1806:
	.loc	3 978 49
	str	r8, [r4, #32]
.Ltmp1807:
.Ltmp437:
	.loc	71 930 25
	mov	r0, r9
	bl	_RNvMs2_NtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_threadNtB5_6Handle9waker_ref
.Ltmp438:
	.loc	71 0 25 is_stmt 0
	mov	r7, #0
	.loc	71 930 25
	str	r0, [sp, #488]
	str	r1, [sp, #492]
.Ltmp1808:
	.loc	23 374 9 is_stmt 1
	str	r7, [sp, #504]
	str	r11, [sp, #500]
	str	r11, [sp, #496]
.Ltmp1809:
.Ltmp439:
	.loc	71 933 13
	add	r0, r5, #48
	.loc	71 933 26 is_stmt 0
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime7metrics5batchNtB2_12MetricsBatch32start_processing_scheduled_tasks
.Ltmp440:
	.loc	71 0 26
	mvn	r11, #0
.LBB42_96:
.Ltmp1810:
	.loc	14 454 20 is_stmt 1
	ldr	r0, [r9]
.Ltmp1811:
	.loc	9 4339 23
	dmb	ish
.Ltmp1812:
	.loc	26 2437 9
	add	r1, r0, #404
.Ltmp1813:
.LBB42_97:
	.loc	9 4339 23
	ldrexb	r0, [r1]
	strexb	r2, r7, [r1]
	cmp	r2, #0
	bne	.LBB42_97
.Ltmp1814:
	.loc	71 938 20
	cmp	r0, #0
.Ltmp1815:
	.loc	9 4339 23
	dmb	ish
.Ltmp1816:
	.loc	71 938 20
	beq	.LBB42_112
.Ltmp1817:
	.loc	26 558 18
	ldr	r0, [r9, #4]
.Ltmp1818:
	.loc	26 2069 9
	cmp	r0, #0
	bne	.LBB42_190
.Ltmp1819:
	.loc	71 518 9
	ldr	r0, [r9, #8]
.Ltmp1820:
	.loc	3 978 49
	str	r11, [r9, #4]
.Ltmp1821:
	.loc	2 848 1
	cmp	r0, #0
	beq	.LBB42_103
.Ltmp448:
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtCslvomK0CpVM2_5alloc5boxed3BoxNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread4CoreEECs4ssB4Iq2ArV_5mgasm
.Ltmp1822:
.Ltmp449:
	.loc	26 558 18
	ldr	r0, [r9, #4]
.Ltmp1823:
	.loc	26 2058 29
	add	r0, r0, #1
	b	.LBB42_104
.LBB42_103:
	.loc	26 0 29 is_stmt 0
	mov	r0, #0
.LBB42_104:
.Ltmp1824:
	.loc	3 978 49 is_stmt 1
	str	r0, [r9, #4]
	str	r5, [r9, #8]
.Ltmp1825:
	.loc	26 558 18
	ldrb	r5, [r4, #56]
.Ltmp1826:
	.loc	39 35 16
	cmp	r5, #0
	bne	.LBB42_124
.Ltmp1827:
.LBB42_105:
	.loc	26 558 18
	ldrb	r5, [r4, #48]
.Ltmp1828:
	.loc	3 978 49
	movw	r1, #32769
.Ltmp1829:
	.loc	26 558 18
	ldrb	r0, [r4, #49]
.Ltmp1830:
	.loc	3 978 49
	strh	r1, [r4, #48]
.Ltmp1831:
.LBB42_106:
	.loc	69 141 13
	strb	r0, [sp, #514]
	strb	r5, [sp, #513]
.Ltmp1832:
.Ltmp453:
	.loc	71 940 70
	add	r0, sp, #312
	add	r1, sp, #496
	bl	_RNCNvCs4ssB4Iq2ArV_5mgasm4main0B3_
.Ltmp1833:
.Ltmp454:
	.loc	70 0 0 is_stmt 0
	mov	r10, r0
.Ltmp1834:
	.loc	2 848 1 is_stmt 1
	cmp	r5, #2
	beq	.LBB42_109
.Ltmp459:
.Ltmp1835:
	.loc	2 848 1 is_stmt 0
	add	lr, sp, #512
	add	r0, lr, #1
	bl	_RNvXNvNtNtCsaHHVq7Btlj_5tokio4task4coop11with_budgetNtB2_10ResetGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp1836:
.Ltmp460:
.LBB42_109:
	.loc	26 558 18 is_stmt 1
	ldr	r0, [r9, #4]
.Ltmp1837:
	.loc	26 2069 9
	cmp	r0, #0
	bne	.LBB42_191
.Ltmp1838:
	.loc	3 977 22
	ldr	r5, [r9, #8]
.Ltmp1839:
	.loc	3 978 49
	str	r11, [r9, #4]
.Ltmp1840:
	.loc	32 969 9
	cmp	r5, #0
.Ltmp1841:
	.loc	3 978 49
	str	r7, [r9, #8]
	beq	.LBB42_192
.Ltmp1842:
	.loc	71 945 28
	cmp	r10, #0
.Ltmp1843:
	.loc	3 978 49
	str	r7, [r9, #4]
.Ltmp1844:
	.loc	71 945 28
	beq	.LBB42_162
.Ltmp1845:
.LBB42_112:
	.loc	14 454 20
	ldr	r0, [r9]
.Ltmp1846:
	.loc	71 950 29
	ldr	r6, [r0, #344]
.Ltmp1847:
	.file	73 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/iter/range.rs"
	.loc	73 1100 12
	cmp	r6, #0
	beq	.LBB42_118
.Ltmp1848:
.LBB42_113:
	.loc	71 952 24
	ldrb	r0, [r5, #112]
	cmp	r0, #0
	bne	.LBB42_135
.Ltmp1849:
	.loc	71 348 21
	ldr	r0, [r5, #104]
.Ltmp1850:
	.loc	12 2682 13
	add	r0, r0, #1
.Ltmp1851:
	.loc	71 348 9
	str	r0, [r5, #104]
.Ltmp1852:
	.loc	14 454 20
	ldr	r0, [r9]
.Ltmp1853:
.Ltmp467:
	.loc	10 2570 9
	add	r1, r0, #128
.Ltmp1854:
	.loc	71 958 38
	mov	r0, r5
	bl	_RNvMs0_NtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_threadNtB5_4Core9next_task
	mov	r1, r0
.Ltmp468:
.Ltmp1855:
	.loc	71 960 32
	cmp	r1, #0
	beq	.LBB42_121
.Ltmp470:
.Ltmp1856:
	.loc	71 976 37
	mov	r0, r9
	mov	r2, r5
	bl	_RNvMs1_NtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_threadNtB5_7Context8run_task
.Ltmp1857:
.Ltmp471:
	.file	74 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/cmp.rs"
	.loc	74 2215 50
	subs	r6, r6, #1
.Ltmp1858:
	.loc	71 0 0 is_stmt 0
	mov	r5, r0
.Ltmp1859:
	.loc	73 1100 12 is_stmt 1
	bne	.LBB42_113
.Ltmp1860:
.LBB42_118:
.Ltmp487:
	.loc	71 981 17
	add	r0, r5, #48
	.loc	71 981 30 is_stmt 0
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime7metrics5batchNtB2_12MetricsBatch30end_processing_scheduled_tasks
.Ltmp488:
.Ltmp1861:
	.loc	14 454 20 is_stmt 1
	ldr	r0, [r9]
.Ltmp1862:
.Ltmp489:
	.loc	10 2570 9
	add	r2, r0, #128
.Ltmp1863:
	.loc	71 985 32
	mov	r0, r9
	mov	r1, r5
	bl	_RNvMs1_NtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_threadNtB5_7Context10park_yield
.Ltmp490:
.Ltmp492:
	.loc	71 0 0 is_stmt 0
	mov	r5, r0
	.loc	71 987 17 is_stmt 1
	add	r0, r0, #48
	.loc	71 987 30 is_stmt 0
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime7metrics5batchNtB2_12MetricsBatch32start_processing_scheduled_tasks
.Ltmp493:
	b	.LBB42_96
.LBB42_121:
.Ltmp473:
.Ltmp1864:
	.loc	71 963 29 is_stmt 1
	add	r0, r5, #48
	.loc	71 963 42 is_stmt 0
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime7metrics5batchNtB2_12MetricsBatch30end_processing_scheduled_tasks
.Ltmp474:
.Ltmp475:
	.loc	71 965 44 is_stmt 1
	mov	r0, r9
	mov	r1, r5
	str	r11, [sp]
	bl	_RNvMs1_NtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_threadNtB5_7Context4park
.Ltmp476:
.Ltmp477:
	.loc	71 0 0 is_stmt 0
	mov	r5, r0
	.loc	71 967 29 is_stmt 1
	add	r0, r0, #48
	.loc	71 967 42 is_stmt 0
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime7metrics5batchNtB2_12MetricsBatch32start_processing_scheduled_tasks
.Ltmp478:
	b	.LBB42_96
.Ltmp1865:
.LBB42_124:
	.loc	39 35 16 is_stmt 1
	cmp	r5, #2
	beq	.LBB42_106
.Ltmp1866:
.Ltmp451:
	.loc	39 55 13
	ldr	r1, .LCPI42_24
	mov	r0, r4
.LPC42_24:
	add	r1, pc, r1
	bl	_RNvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local11destructors10linux_like8register
.Ltmp452:
.Ltmp1867:
	.loc	3 978 49
	strb	r7, [r4, #56]
	b	.LBB42_105
.Ltmp1868:
.LBB42_127:
	.loc	2 848 1
	cmp	r1, #2
	beq	.LBB42_129
.Ltmp534:
	.loc	2 0 1 is_stmt 0
	add	lr, sp, #512
	add	r0, lr, #1
.Ltmp1869:
	.loc	2 848 1
	bl	_RNvXNvNtNtCsaHHVq7Btlj_5tokio4task4coop11with_budgetNtB2_10ResetGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp1870:
.Ltmp535:
.LBB42_129:
	.loc	68 406 5 is_stmt 1
	ldr	r1, [sp, #496]
	ldr	r0, [sp, #500]
.Ltmp1871:
	.loc	23 675 18
	ldr	r1, [r1, #12]
.Ltmp537:
	blx	r1
.Ltmp1872:
.Ltmp538:
.Ltmp540:
	.loc	23 0 18 is_stmt 0
	add	r0, sp, #488
.Ltmp1873:
	.loc	2 848 1 is_stmt 1
	bl	_RNvXs3_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThreadNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp541:
.Ltmp1874:
	.loc	2 848 1 is_stmt 0
	ldr	r0, [sp, #488]
	cmp	r0, #0
	beq	.LBB42_155
	cmp	r0, #1
	bne	.LBB42_159
.Ltmp1875:
	.loc	14 454 20 is_stmt 1
	ldr	r0, [sp, #492]
.Ltmp1876:
	.loc	9 4374 24
	dmb	ish
.LBB42_134:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_134
	b	.LBB42_157
.Ltmp1877:
.LBB42_135:
	.loc	26 558 18
	ldr	r0, [r9, #4]
.Ltmp1878:
	.loc	26 2069 9
	cmp	r0, #0
	bne	.LBB42_204
.Ltmp1879:
	.loc	71 1017 21
	ldr	r0, [r9, #8]
.Ltmp1880:
	.loc	3 978 49
	mvn	r1, #0
	mov	r10, #0
	str	r1, [r9, #4]
.Ltmp1881:
	.loc	2 848 1
	cmp	r0, #0
	beq	.LBB42_163
.Ltmp484:
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtCslvomK0CpVM2_5alloc5boxed3BoxNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread4CoreEECs4ssB4Iq2ArV_5mgasm
.Ltmp1882:
.Ltmp485:
	.loc	26 558 18
	ldr	r0, [r9, #4]
.Ltmp1883:
	.loc	26 2058 29
	add	r0, r0, #1
.Ltmp1884:
	.loc	2 848 1
	b	.LBB42_164
.Ltmp1885:
.LBB42_139:
	.loc	2 61 1
	cmp	r5, #4
	bne	.LBB42_144
.Ltmp1886:
	.loc	2 848 1
	ldr	r1, [r11]
	cmp	r1, #0
	beq	.LBB42_142
.Ltmp637:
	ldr	r0, [sp, #20]
	blx	r1
.Ltmp638:
.LBB42_142:
.Ltmp1887:
	.loc	3 468 14
	ldr	r1, [r11, #4]
.Ltmp1888:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB42_144
.Ltmp1889:
	.loc	3 642 14
	ldr	r2, [r11, #8]
.Ltmp1890:
	.loc	5 205 14
	ldr	r0, [sp, #20]
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1891:
.LBB42_144:
.Ltmp643:
	.loc	5 0 14 is_stmt 0
	add	r0, sp, #496
.Ltmp1892:
	.loc	2 848 1 is_stmt 1
	bl	_RNvXs3_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThreadNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp644:
.Ltmp1893:
	.loc	2 848 1 is_stmt 0
	ldr	r0, [sp, #496]
	cmp	r0, #0
	beq	.LBB42_149
	cmp	r0, #1
	bne	.LBB42_153
.Ltmp1894:
	.loc	14 454 20 is_stmt 1
	ldr	r0, [sp, #500]
.Ltmp1895:
	.loc	9 4374 24
	dmb	ish
.LBB42_148:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_148
	b	.LBB42_151
.Ltmp1896:
.LBB42_149:
	.loc	14 454 20
	ldr	r0, [sp, #500]
.Ltmp1897:
	.loc	9 4374 24
	dmb	ish
.LBB42_150:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_150
.Ltmp1898:
.LBB42_151:
	.loc	10 2986 12
	cmp	r1, #1
	bne	.LBB42_153
.Ltmp1899:
	.loc	67 0 0 is_stmt 0
	add	r0, sp, #496
.Ltmp1900:
	.loc	9 4818 24 is_stmt 1
	dmb	ish
.Ltmp1901:
	.loc	67 0 0 is_stmt 0
	add	r0, r0, #4
.Ltmp649:
.Ltmp1902:
	.loc	10 3030 18 is_stmt 1
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcNtNtNtCsaHHVq7Btlj_5tokio7runtime4park5InnerE9drop_slowBM_
.Ltmp1903:
.Ltmp650:
.LBB42_153:
	.loc	50 1182 9
	cmp	r9, #0
	beq	.LBB42_193
.Ltmp1904:
.Ltmp651:
	.loc	50 0 9 is_stmt 0
	add	r0, sp, #88
	.loc	62 66 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7runtime17EnterRuntimeGuardECs4ssB4Iq2ArV_5mgasm
.Ltmp652:
	b	.LBB42_176
.Ltmp1905:
.LBB42_155:
	.loc	14 454 20
	ldr	r0, [sp, #492]
.Ltmp1906:
	.loc	9 4374 24
	dmb	ish
.LBB42_156:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_156
.Ltmp1907:
.LBB42_157:
	.loc	10 2986 12
	cmp	r1, #1
	bne	.LBB42_159
.Ltmp1908:
	.loc	9 4818 24
	dmb	ish
.Ltmp1909:
.Ltmp542:
	.loc	10 3030 18
	ldr	r0, [sp, #8]
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcNtNtNtCsaHHVq7Btlj_5tokio7runtime4park5InnerE9drop_slowBM_
.Ltmp1910:
.Ltmp543:
.LBB42_159:
.Ltmp544:
	.loc	10 0 18 is_stmt 0
	add	r0, sp, #88
.Ltmp1911:
	.loc	2 848 1 is_stmt 1
	bl	_RNvXsb_NtNtCsaHHVq7Btlj_5tokio4sync6notifyNtB5_8NotifiedNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp545:
	ldr	r1, [sp, #104]
.Ltmp1912:
	.loc	2 848 1 is_stmt 0
	cmp	r1, #0
	beq	.LBB42_170
.Ltmp1913:
	.loc	2 848 1
	ldr	r0, [sp, #108]
.Ltmp1914:
	.loc	23 675 18 is_stmt 1
	ldr	r1, [r1, #12]
.Ltmp550:
	blx	r1
.Ltmp551:
	b	.LBB42_170
.Ltmp1915:
.LBB42_162:
	.loc	3 978 49
	mvn	r0, #0
	mov	r10, #1
	str	r0, [r9, #4]
.Ltmp1916:
.LBB42_163:
	.loc	3 0 49 is_stmt 0
	mov	r0, #0
.LBB42_164:
.Ltmp1917:
	.loc	3 978 49 is_stmt 1
	str	r0, [r9, #4]
	str	r5, [r9, #8]
	mov	r5, #0
.Ltmp1918:
.LBB42_165:
.Ltmp501:
	.loc	71 1026 13
	add	r0, r9, #12
	.loc	71 1026 27 is_stmt 0
	bl	_RNvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler5deferNtB2_5Defer4wake
.Ltmp1919:
.Ltmp502:
	.loc	3 978 49 is_stmt 1
	ldr	r0, [sp, #20]
	str	r0, [r4, #32]
	add	r0, sp, #88
.Ltmp1920:
	.loc	71 1031 14
	ldm	r8!, {r1, r2, r3, r7}
	mov	r6, r0
	stm	r6!, {r1, r2, r3, r7}
	ldm	r8, {r1, r2, r3, r4, r7}
	stm	r6, {r1, r2, r3, r4, r7}
.Ltmp507:
.Ltmp1921:
	.loc	2 848 1
	bl	_RNvXs9_NtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_threadNtB5_9CoreGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp508:
	.loc	2 0 1 is_stmt 0
	mov	r4, #1
.Ltmp513:
	add	r0, sp, #88
	.loc	2 848 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler7ContextECs4ssB4Iq2ArV_5mgasm
.Ltmp1922:
.Ltmp514:
	.loc	71 1033 9 is_stmt 1
	cmp	r5, #0
	bne	.LBB42_218
.Ltmp1923:
	.loc	71 991 9
	tst	r10, #1
	beq	.LBB42_203
.Ltmp1924:
.LBB42_170:
.Ltmp553:
	.loc	71 0 9 is_stmt 0
	add	r0, sp, #348
	.loc	62 66 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7runtime17EnterRuntimeGuardECs4ssB4Iq2ArV_5mgasm
.Ltmp1925:
.Ltmp554:
	.loc	2 61 1
	ldrb	r0, [sp, #312]
	cmp	r0, #4
	bne	.LBB42_176
	.loc	2 61 233 is_stmt 0
	ldr	r5, [sp, #324]
	ldr	r4, [sp, #320]
.Ltmp1926:
	.loc	2 848 1 is_stmt 1
	ldr	r1, [r5]
	cmp	r1, #0
	beq	.LBB42_174
.Ltmp555:
	mov	r0, r4
	blx	r1
.Ltmp556:
.LBB42_174:
.Ltmp1927:
	.loc	3 468 14
	ldr	r1, [r5, #4]
.Ltmp1928:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB42_176
.Ltmp1929:
	.loc	3 642 14
	ldr	r2, [r5, #8]
.Ltmp1930:
	.loc	5 205 14
	mov	r0, r4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1931:
.LBB42_176:
.Ltmp654:
	.loc	5 0 14 is_stmt 0
	add	r4, sp, #300
.Ltmp1932:
	.loc	2 848 1 is_stmt 1
	mov	r0, r4
	bl	_RNvXs0_NtNtNtCsaHHVq7Btlj_5tokio7runtime7context7currentNtB5_15SetCurrentGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp655:
.Ltmp1933:
	.loc	2 848 1 is_stmt 0
	ldr	r1, [sp, #300]
	cmp	r1, #2
	beq	.LBB42_187
.Ltmp1934:
	.loc	2 848 1
	add	r0, r4, #4
	cmp	r1, #0
	beq	.LBB42_183
.Ltmp1935:
	.loc	14 454 20 is_stmt 1
	ldr	r1, [sp, #304]
.Ltmp1936:
	.loc	9 4374 24
	dmb	ish
.LBB42_180:
	ldrex	r2, [r1]
	sub	r3, r2, #1
	strex	r7, r3, [r1]
	cmp	r7, #0
	bne	.LBB42_180
.Ltmp1937:
	.loc	10 2986 12
	cmp	r2, #1
	bne	.LBB42_187
.Ltmp1938:
	.loc	9 4818 24
	dmb	ish
.Ltmp1939:
.Ltmp660:
	.loc	10 3030 18
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcNtNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler12multi_thread6handle6HandleE9drop_slowBQ_
.Ltmp661:
	b	.LBB42_187
.Ltmp1940:
.LBB42_183:
	.loc	14 454 20
	ldr	r1, [sp, #304]
.Ltmp1941:
	.loc	9 4374 24
	dmb	ish
.LBB42_184:
	ldrex	r2, [r1]
	sub	r3, r2, #1
	strex	r7, r3, [r1]
	cmp	r7, #0
	bne	.LBB42_184
.Ltmp1942:
	.loc	10 2986 12
	cmp	r2, #1
	bne	.LBB42_187
.Ltmp1943:
	.loc	9 4818 24
	dmb	ish
.Ltmp1944:
.Ltmp662:
	.loc	10 3030 18
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread6HandleE9drop_slowBO_
.Ltmp1945:
.Ltmp663:
.LBB42_187:
	.loc	10 0 18 is_stmt 0
	mov	r5, #0
.Ltmp665:
	add	r0, sp, #40
	.loc	41 61 231 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime7runtime7RuntimeECs4ssB4Iq2ArV_5mgasm
.Ltmp666:
	.loc	41 0 231 is_stmt 0
	add	r0, sp, #136
	.loc	41 61 231
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime7builder7BuilderECs4ssB4Iq2ArV_5mgasm
.Ltmp1946:
	.loc	41 61 234 epilogue_begin
	add	sp, sp, #516
	pop	{r4, r5, r6, r7, r8, r9, r10, r11, pc}
.LBB42_189:
.Ltmp1947:
	.loc	50 1184 23 is_stmt 1
	ldr	r1, .LCPI42_2
	ldr	r0, .LCPI42_3
	ldr	r3, .LCPI42_4
.LPC42_2:
	add	r1, pc, r1
.LPC42_3:
	add	r0, pc, r0
.Ltmp1948:
	.loc	50 1184 17 is_stmt 0
	ldr	r2, [sp, #92]
	ldr	r7, [sp, #96]
.Ltmp1949:
	.loc	50 1184 23
.LPC42_4:
	add	r3, pc, r3
.Ltmp1950:
	.loc	50 1184 17
	str	r7, [sp, #44]
	str	r2, [sp, #40]
.Ltmp686:
	add	r4, sp, #40
.Ltmp1951:
	.loc	50 1184 23
	str	r1, [sp]
	mov	r1, #27
	mov	r2, r4
	bl	_RNvNtCsiK91Hj7JRZu_4core6result13unwrap_failed
.Ltmp687:
	b	.LBB42_224
.Ltmp1952:
.LBB42_190:
	.loc	26 1227 25 is_stmt 1
	ldr	r0, .LCPI42_28
.LPC42_28:
	add	r0, pc, r0
.Ltmp442:
	bl	_RNvNtCsiK91Hj7JRZu_4core4cell22panic_already_borrowed
.Ltmp443:
	b	.LBB42_224
.Ltmp1953:
.LBB42_191:
	.loc	26 1227 25
	ldr	r0, .LCPI42_27
.LPC42_27:
	add	r0, pc, r0
.Ltmp461:
	bl	_RNvNtCsiK91Hj7JRZu_4core4cell22panic_already_borrowed
.Ltmp462:
	b	.LBB42_224
.Ltmp1954:
.LBB42_192:
	.loc	32 971 21
	ldr	r0, .LCPI42_25
	ldr	r2, .LCPI42_26
.LPC42_25:
	add	r0, pc, r0
.LPC42_26:
	add	r2, pc, r2
.Ltmp464:
	mov	r1, #12
	bl	_RNvNtCsiK91Hj7JRZu_4core6option13expect_failed
.Ltmp465:
	b	.LBB42_224
.Ltmp1955:
.LBB42_193:
	.loc	50 1184 23
	ldr	r0, .LCPI42_8
	ldr	r3, .LCPI42_9
	ldr	r1, .LCPI42_10
.LPC42_8:
	add	r0, pc, r0
.LPC42_9:
	add	r3, pc, r3
.LPC42_10:
	add	r1, pc, r1
.Ltmp668:
	add	lr, sp, #512
	str	r1, [sp]
	add	r2, lr, #3
	mov	r1, #21
	bl	_RNvNtCsiK91Hj7JRZu_4core6result13unwrap_failed
.Ltmp669:
	b	.LBB42_224
.Ltmp1956:
.LBB42_194:
	.loc	39 35 16
	cmp	r0, #1
	bne	.LBB42_198
.Ltmp1957:
	.loc	39 55 13
	ldr	r1, .LCPI42_5
.LPC42_5:
	add	r1, pc, r1
.Ltmp595:
	mov	r0, r4
	bl	_RNvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local11destructors10linux_like8register
.Ltmp596:
.Ltmp1958:
	.loc	3 978 49
	mov	r0, #0
	strb	r0, [r4, #56]
.Ltmp1959:
	.loc	26 558 18
	ldrb	r0, [r4, #50]
.Ltmp1960:
	.loc	62 40 12
	cmp	r0, #2
	beq	.LBB42_7
.Ltmp1961:
.LBB42_197:
	.loc	62 68 5
	ldr	r0, .LCPI42_11
	ldr	r2, .LCPI42_12
.LPC42_11:
	add	r0, pc, r0
.LPC42_12:
	add	r2, pc, r2
.Ltmp673:
	movw	r1, #561
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking9panic_fmt
.Ltmp674:
	b	.LBB42_224
.Ltmp1962:
.LBB42_198:
	.loc	65 429 25
	ldr	r0, .LCPI42_6
.LPC42_6:
	add	r0, pc, r0
.Ltmp675:
	bl	_RNvNtNtCs4KUdKMMhjNn_3std6thread5local18panic_access_error
.Ltmp676:
	b	.LBB42_224
.Ltmp1963:
.LBB42_199:
	.loc	39 35 16
	cmp	r0, #2
	bne	.LBB42_208
.Ltmp1964:
.LBB42_200:
	.loc	65 429 25
	ldr	r0, .LCPI42_14
.LPC42_14:
	add	r0, pc, r0
.Ltmp589:
	bl	_RNvNtNtCs4KUdKMMhjNn_3std6thread5local18panic_access_error
.Ltmp590:
	b	.LBB42_224
.Ltmp1965:
.LBB42_201:
	.loc	26 1227 25
	ldr	r0, .LCPI42_22
.LPC42_22:
	add	r0, pc, r0
.Ltmp423:
	bl	_RNvNtCsiK91Hj7JRZu_4core4cell22panic_already_borrowed
.Ltmp424:
	b	.LBB42_224
.Ltmp1966:
.LBB42_202:
	.loc	32 971 21
	ldr	r0, .LCPI42_17
	ldr	r2, .LCPI42_18
.LPC42_17:
	add	r0, pc, r0
.LPC42_18:
	add	r2, pc, r2
.Ltmp522:
	mov	r1, #12
	bl	_RNvNtCsiK91Hj7JRZu_4core6option13expect_failed
.Ltmp523:
	b	.LBB42_224
.Ltmp1967:
.LBB42_203:
	.loc	71 995 17
	ldr	r0, .LCPI42_31
	ldr	r2, .LCPI42_32
.LPC42_31:
	add	r0, pc, r0
.LPC42_32:
	add	r2, pc, r2
.Ltmp520:
	mov	r1, #171
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking9panic_fmt
.Ltmp521:
	b	.LBB42_224
.Ltmp1968:
.LBB42_204:
	.loc	26 1227 25
	ldr	r0, .LCPI42_29
.LPC42_29:
	add	r0, pc, r0
.Ltmp479:
	bl	_RNvNtCsiK91Hj7JRZu_4core4cell22panic_already_borrowed
.Ltmp480:
	b	.LBB42_224
.Ltmp1969:
.LBB42_205:
	.loc	39 35 16
	cmp	r0, #2
	bne	.LBB42_211
.Ltmp1970:
.Ltmp432:
	.loc	2 848 1
	mov	r0, r5
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtCslvomK0CpVM2_5alloc5boxed3BoxNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread4CoreEECs4ssB4Iq2ArV_5mgasm
.Ltmp1971:
.Ltmp433:
	.loc	65 429 25
	ldr	r0, .LCPI42_30
.LPC42_30:
	add	r0, pc, r0
.Ltmp434:
	bl	_RNvNtNtCs4KUdKMMhjNn_3std6thread5local18panic_access_error
.Ltmp435:
	b	.LBB42_224
.Ltmp1972:
.LBB42_208:
	.loc	39 55 13
	ldr	r1, .LCPI42_13
.LPC42_13:
	add	r1, pc, r1
.Ltmp364:
	mov	r0, r4
	bl	_RNvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local11destructors10linux_like8register
.Ltmp365:
.Ltmp1973:
	.loc	3 978 49
	mov	r0, #0
	strb	r0, [r4, #56]
.Ltmp1974:
	.loc	26 558 18
	ldrb	r0, [r4, #50]
.Ltmp1975:
	.loc	62 40 12
	cmp	r0, #2
	beq	.LBB42_12
.Ltmp1976:
.LBB42_210:
	.loc	62 68 5
	ldr	r0, .LCPI42_33
	ldr	r2, .LCPI42_34
.LPC42_33:
	add	r0, pc, r0
.LPC42_34:
	add	r2, pc, r2
.Ltmp587:
	movw	r1, #561
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking9panic_fmt
.Ltmp588:
	b	.LBB42_224
.LBB42_211:
.Ltmp1977:
	.loc	39 55 13
	ldr	r1, .LCPI42_23
.LPC42_23:
	add	r1, pc, r1
.Ltmp426:
	mov	r0, r4
	bl	_RNvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local11destructors10linux_like8register
.Ltmp427:
.Ltmp1978:
	.loc	3 978 49
	mov	r0, #0
	strb	r0, [r4, #56]
	b	.LBB42_93
.Ltmp1979:
.LBB42_213:
.Ltmp569:
	.loc	3 0 49 is_stmt 0
	add	r0, sp, #488
.Ltmp1980:
	.loc	2 848 1 is_stmt 1
	bl	_RNvXs3_NtNtCsaHHVq7Btlj_5tokio7runtime4parkNtB5_16CachedParkThreadNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp570:
.Ltmp1981:
	.loc	2 848 1 is_stmt 0
	ldr	r0, [sp, #488]
	cmp	r0, #0
	beq	.LBB42_219
	cmp	r0, #1
	bne	.LBB42_223
.Ltmp1982:
	.loc	14 454 20 is_stmt 1
	ldr	r0, [sp, #492]
.Ltmp1983:
	.loc	9 4374 24
	dmb	ish
.LBB42_217:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_217
	b	.LBB42_221
.Ltmp1984:
.LBB42_218:
	.loc	9 0 24 is_stmt 0
	mov	r4, #0
.Ltmp515:
.Ltmp1985:
	.loc	71 1035 27 is_stmt 1
	mov	r0, r5
	mov	r1, r10
	bl	_RNvNtCs4KUdKMMhjNn_3std5panic13resume_unwind
.Ltmp516:
	b	.LBB42_224
.Ltmp1986:
.LBB42_219:
	.loc	14 454 20
	ldr	r0, [sp, #492]
.Ltmp1987:
	.loc	9 4374 24
	dmb	ish
.LBB42_220:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_220
.Ltmp1988:
.LBB42_221:
	.loc	10 2986 12
	cmp	r1, #1
	bne	.LBB42_223
.Ltmp1989:
	.loc	9 4818 24
	dmb	ish
.Ltmp1990:
.Ltmp575:
	.loc	10 3030 18
	ldr	r0, [sp, #8]
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcNtNtNtCsaHHVq7Btlj_5tokio7runtime4park5InnerE9drop_slowBM_
.Ltmp1991:
.Ltmp576:
.LBB42_223:
	.loc	50 1184 23
	ldr	r0, .LCPI42_19
	ldr	r3, .LCPI42_20
	ldr	r1, .LCPI42_21
.LPC42_19:
	add	r0, pc, r0
.LPC42_20:
	add	r3, pc, r3
.LPC42_21:
	add	r1, pc, r1
.Ltmp578:
	add	lr, sp, #512
	str	r1, [sp]
	add	r2, lr, #3
	mov	r1, #27
	bl	_RNvNtCsiK91Hj7JRZu_4core6result13unwrap_failed
.Ltmp1992:
.Ltmp579:
.LBB42_224:
	.loc	50 0 23 is_stmt 0
	.inst	0xe7ffdefe
.LBB42_225:
.Ltmp428:
	mov	r8, r0
.Ltmp429:
.Ltmp1993:
	.loc	2 848 1 is_stmt 1
	mov	r0, r5
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtCslvomK0CpVM2_5alloc5boxed3BoxNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread4CoreEECs4ssB4Iq2ArV_5mgasm
.Ltmp430:
	b	.LBB42_319
.Ltmp1994:
.LBB42_226:
.Ltmp431:
	.loc	65 458 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp1995:
.LBB42_227:
.Ltmp639:
	.loc	3 468 14
	ldr	r1, [r11, #4]
	mov	r8, r0
.Ltmp1996:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB42_299
.Ltmp1997:
	.loc	3 642 14
	ldr	r2, [r11, #8]
.Ltmp1998:
	.loc	5 205 14
	ldr	r0, [sp, #20]
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp1999:
	.loc	4 2069 9
	b	.LBB42_299
.Ltmp2000:
.LBB42_229:
.Ltmp625:
	.loc	3 468 14
	ldr	r1, [r5, #4]
	mov	r8, r0
.Ltmp2001:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB42_298
.Ltmp2002:
	.loc	3 642 14
	ldr	r2, [r5, #8]
.Ltmp2003:
	.loc	5 205 14
	mov	r0, r4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
	b	.LBB42_298
.Ltmp2004:
.LBB42_231:
.Ltmp536:
	.loc	5 0 14 is_stmt 0
	b	.LBB42_294
.LBB42_232:
.Ltmp577:
	b	.LBB42_272
.LBB42_233:
.Ltmp388:
	b	.LBB42_294
.LBB42_234:
.Ltmp486:
	mov	r8, r0
.Ltmp2005:
	.loc	26 558 18 is_stmt 1
	ldr	r0, [r9, #4]
.Ltmp2006:
	.loc	26 2058 29
	add	r0, r0, #1
.Ltmp2007:
	.loc	3 978 49
	str	r0, [r9, #4]
	str	r5, [r9, #8]
	b	.LBB42_314
.Ltmp2008:
.LBB42_235:
.Ltmp557:
	.loc	3 468 14
	ldr	r1, [r5, #4]
	mov	r8, r0
.Ltmp2009:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB42_340
.Ltmp2010:
	.loc	3 642 14
	ldr	r2, [r5, #8]
.Ltmp2011:
	.loc	5 205 14
	mov	r0, r4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp2012:
	.loc	4 2069 9
	b	.LBB42_340
.Ltmp2013:
.LBB42_237:
.Ltmp580:
	.loc	4 0 9 is_stmt 0
	b	.LBB42_272
.LBB42_238:
.Ltmp546:
.Ltmp2014:
	.loc	2 848 1 is_stmt 1
	ldr	r1, [sp, #104]
	mov	r8, r0
.Ltmp2015:
	.loc	2 848 1 is_stmt 0
	cmp	r1, #0
	beq	.LBB42_322
.Ltmp2016:
	.loc	2 848 1
	ldr	r0, [sp, #108]
.Ltmp2017:
	.loc	23 675 18 is_stmt 1
	ldr	r1, [r1, #12]
.Ltmp547:
	blx	r1
.Ltmp548:
	b	.LBB42_322
.Ltmp2018:
.LBB42_240:
.Ltmp549:
	.loc	2 848 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2019:
.LBB42_241:
.Ltmp539:
	.loc	2 0 1 is_stmt 0
	b	.LBB42_277
.LBB42_242:
.Ltmp664:
	mov	r8, r0
	b	.LBB42_341
.LBB42_243:
.Ltmp400:
.Ltmp2020:
	.loc	2 848 1
	ldr	r1, [sp, #104]
	mov	r8, r0
.Ltmp2021:
	.loc	2 848 1
	cmp	r1, #0
	beq	.LBB42_322
.Ltmp2022:
	.loc	2 848 1
	ldr	r0, [sp, #108]
.Ltmp2023:
	.loc	23 675 18 is_stmt 1
	ldr	r1, [r1, #12]
.Ltmp401:
	blx	r1
.Ltmp402:
	b	.LBB42_322
.Ltmp2024:
.LBB42_245:
.Ltmp403:
	.loc	2 848 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2025:
.LBB42_246:
.Ltmp394:
	.loc	2 0 1 is_stmt 0
	b	.LBB42_260
.LBB42_247:
.Ltmp509:
	mov	r8, r0
.Ltmp510:
	add	r0, sp, #88
.Ltmp2026:
	.loc	2 848 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler7ContextECs4ssB4Iq2ArV_5mgasm
.Ltmp511:
	.loc	2 0 1
	mov	r4, #1
	b	.LBB42_268
.LBB42_249:
.Ltmp512:
	.loc	2 848 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2027:
.LBB42_250:
.Ltmp503:
	.loc	2 0 1
	mov	r8, r0
.Ltmp504:
.Ltmp2028:
	.loc	71 1029 9 is_stmt 1
	mov	r0, r5
	mov	r1, r10
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtB4_6result6ResultINtNtB4_6option6OptionuEINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtB4_3any3AnyNtNtB4_6marker4SendEL_EEECs4ssB4Iq2ArV_5mgasm
.Ltmp505:
	b	.LBB42_314
.Ltmp2029:
.LBB42_251:
.Ltmp413:
	.loc	71 0 9 is_stmt 0
	mov	r8, r0
.Ltmp2030:
	.loc	14 454 20 is_stmt 1
	ldr	r0, [sp, #88]
.Ltmp2031:
	.loc	9 4374 24
	dmb	ish
.LBB42_252:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB42_252
.Ltmp2032:
	.loc	10 2986 12
	cmp	r1, #1
	bne	.LBB42_257
.Ltmp2033:
	.loc	9 4818 24
	dmb	ish
.Ltmp414:
	add	r0, sp, #88
.Ltmp2034:
	.loc	10 3030 18
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcNtNtNtCs4KUdKMMhjNn_3std6thread6thread5InnerNtNtBM_5alloc6SystemE9drop_slowBM_
.Ltmp415:
	b	.LBB42_257
.Ltmp2035:
.LBB42_255:
.Ltmp628:
	.loc	10 0 18 is_stmt 0
	mov	r8, r0
	b	.LBB42_299
.LBB42_256:
.Ltmp418:
	mov	r8, r0
.LBB42_257:
.Ltmp419:
	add	r0, sp, #408
	.loc	71 228 17 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread9CoreGuardECs4ssB4Iq2ArV_5mgasm
.Ltmp420:
	b	.LBB42_322
.LBB42_258:
.Ltmp450:
	.loc	71 0 17 is_stmt 0
	mov	r6, r0
.Ltmp2036:
	.loc	71 518 9 is_stmt 1
	str	r5, [r9, #8]
	b	.LBB42_328
.Ltmp2037:
.LBB42_259:
.Ltmp571:
.LBB42_260:
	.loc	71 0 9 is_stmt 0
	mov	r8, r0
.Ltmp572:
	add	r0, sp, #488
.Ltmp2038:
	.loc	2 848 1 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime4park21CachedParkThreadInnerECs4ssB4Iq2ArV_5mgasm
.Ltmp573:
	b	.LBB42_305
.LBB42_261:
.Ltmp574:
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2039:
.LBB42_262:
.Ltmp653:
	.loc	2 0 1 is_stmt 0
	mov	r8, r0
	b	.LBB42_340
.LBB42_263:
.Ltmp645:
	mov	r8, r0
.Ltmp646:
	add	r0, sp, #496
.Ltmp2040:
	.loc	2 848 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime4park21CachedParkThreadInnerECs4ssB4Iq2ArV_5mgasm
.Ltmp647:
	b	.LBB42_326
.LBB42_264:
.Ltmp648:
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2041:
.LBB42_265:
.Ltmp610:
	.loc	2 0 1
	mov	r8, r0
.Ltmp611:
	add	r0, sp, #24
.Ltmp2042:
	.loc	68 406 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNCINvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler12multi_threadNtBH_11MultiThread8block_onNCNvCs4ssB4Iq2ArV_5mgasm4main0E0EB27_
.Ltmp612:
	b	.LBB42_299
.Ltmp2043:
.LBB42_266:
.Ltmp605:
	.loc	68 0 5 is_stmt 0
	mov	r8, r0
.Ltmp606:
	add	r0, sp, #24
	.loc	67 67 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNCINvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler12multi_threadNtBH_11MultiThread8block_onNCNvCs4ssB4Iq2ArV_5mgasm4main0E0EB27_
.Ltmp607:
	b	.LBB42_326
.Ltmp2044:
.LBB42_267:
.Ltmp517:
	.loc	67 0 5 is_stmt 0
	mov	r8, r0
.LBB42_268:
.Ltmp2045:
	.loc	71 1037 5 is_stmt 1
	cmp	r5, #0
	cmpne	r4, #0
	beq	.LBB42_322
.Ltmp518:
	mov	r0, r5
	mov	r1, r10
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtB4_3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEECs4ssB4Iq2ArV_5mgasm
.Ltmp519:
	b	.LBB42_322
.LBB42_270:
.Ltmp441:
	.loc	71 0 5 is_stmt 0
	b	.LBB42_288
.LBB42_271:
.Ltmp397:
.LBB42_272:
	mov	r8, r0
	b	.LBB42_305
.LBB42_273:
.Ltmp455:
	mov	r6, r0
.Ltmp2046:
	.loc	2 848 1 is_stmt 1
	cmp	r5, #2
	beq	.LBB42_332
.Ltmp456:
	.loc	2 0 1 is_stmt 0
	add	lr, sp, #512
	add	r0, lr, #1
.Ltmp2047:
	.loc	2 848 1
	bl	_RNvXNvNtNtCsaHHVq7Btlj_5tokio4task4coop11with_budgetNtB2_10ResetGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp457:
	b	.LBB42_332
.Ltmp2048:
.LBB42_275:
.Ltmp458:
	.loc	70 144 1 is_stmt 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2049:
.LBB42_276:
.Ltmp391:
.LBB42_277:
	.loc	70 0 1 is_stmt 0
	mov	r8, r0
	b	.LBB42_304
.LBB42_278:
.Ltmp408:
	b	.LBB42_321
.LBB42_279:
.Ltmp656:
	mov	r8, r0
.Ltmp657:
	add	r0, sp, #300
.Ltmp2050:
	.loc	2 848 1 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtB4_6option6OptionNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler6HandleEECs4ssB4Iq2ArV_5mgasm
.Ltmp658:
	b	.LBB42_341
.LBB42_280:
.Ltmp659:
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2051:
.LBB42_281:
.Ltmp361:
	.loc	2 0 1 is_stmt 0
	mov	r8, r0
.Ltmp362:
	add	r0, sp, #24
	.loc	60 398 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNCINvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler12multi_threadNtBH_11MultiThread8block_onNCNvCs4ssB4Iq2ArV_5mgasm4main0E0EB27_
.Ltmp363:
	b	.LBB42_341
.LBB42_282:
.Ltmp356:
	.loc	60 0 5 is_stmt 0
	mov	r8, r0
	b	.LBB42_348
.LBB42_283:
.Ltmp491:
	b	.LBB42_330
.LBB42_284:
.Ltmp494:
	b	.LBB42_288
.LBB42_285:
.Ltmp667:
	mov	r8, r0
	b	.LBB42_346
.LBB42_286:
.Ltmp472:
	b	.LBB42_330
.LBB42_287:
.Ltmp469:
.LBB42_288:
	mov	r6, r0
.Ltmp495:
.Ltmp2052:
	.loc	71 989 9 is_stmt 1
	mov	r0, r5
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtCslvomK0CpVM2_5alloc5boxed3BoxNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread4CoreEECs4ssB4Iq2ArV_5mgasm
.Ltmp496:
	b	.LBB42_332
.LBB42_289:
.Ltmp497:
	.loc	71 929 30
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2053:
.LBB42_290:
.Ltmp617:
	.loc	71 0 30 is_stmt 0
	mov	r8, r0
.Ltmp2054:
	.loc	2 848 1 is_stmt 1
	ldrb	r0, [sp, #328]
	cmp	r0, #2
	beq	.LBB42_297
.Ltmp618:
	.loc	2 0 1 is_stmt 0
	add	r0, sp, #328
.Ltmp2055:
	.loc	2 848 1
	bl	_RNvXNvNtNtCsaHHVq7Btlj_5tokio4task4coop11with_budgetNtB2_10ResetGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp619:
	b	.LBB42_297
.Ltmp2056:
.LBB42_292:
.Ltmp620:
	.loc	70 144 1 is_stmt 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2057:
.LBB42_293:
.Ltmp562:
.LBB42_294:
	.loc	70 0 1 is_stmt 0
	mov	r8, r0
	b	.LBB42_303
	.p2align	2
.LCPI42_35:
.Ltmp2058:
	.long	_RNvNCNKNvNtNtCsaHHVq7Btlj_5tokio7runtime7context7CONTEXT0023___RUST_STD_INTERNAL_VAL(GOTTPOFF)-(.LPC42_1+8-.Ltmp2058)
	.p2align	2
.LBB42_296:
.Ltmp631:
	mov	r8, r0
.LBB42_297:
.Ltmp632:
	add	r0, sp, #448
	.loc	68 406 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNCINvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler12multi_threadNtBH_11MultiThread8block_onNCNvCs4ssB4Iq2ArV_5mgasm4main0E0EB27_
.Ltmp2059:
.Ltmp633:
.LBB42_298:
	.loc	68 406 5
	ldr	r1, [sp, #348]
	ldr	r0, [sp, #352]
.Ltmp2060:
	.loc	23 675 18
	ldr	r1, [r1, #12]
.Ltmp634:
	blx	r1
.Ltmp2061:
.Ltmp635:
.LBB42_299:
.Ltmp640:
	.loc	23 0 18 is_stmt 0
	add	r0, sp, #496
	.loc	67 67 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime4park16CachedParkThreadECs4ssB4Iq2ArV_5mgasm
.Ltmp641:
	b	.LBB42_326
.LBB42_300:
.Ltmp642:
	.loc	67 59 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2062:
.LBB42_301:
.Ltmp530:
	.loc	67 0 5 is_stmt 0
	mov	r8, r0
.Ltmp2063:
	.loc	2 848 1 is_stmt 1
	ldrb	r0, [sp, #513]
	cmp	r0, #2
	beq	.LBB42_303
.Ltmp531:
	.loc	2 0 1 is_stmt 0
	add	lr, sp, #512
	add	r0, lr, #1
.Ltmp2064:
	.loc	2 848 1
	bl	_RNvXNvNtNtCsaHHVq7Btlj_5tokio4task4coop11with_budgetNtB2_10ResetGuardNtNtNtCsiK91Hj7JRZu_4core3ops4drop4Drop4drop
.Ltmp2065:
.Ltmp532:
.LBB42_303:
	.loc	68 406 5 is_stmt 1
	ldr	r1, [sp, #496]
	ldr	r0, [sp, #500]
.Ltmp2066:
	.loc	23 675 18
	ldr	r1, [r1, #12]
.Ltmp563:
	blx	r1
.Ltmp2067:
.Ltmp564:
.LBB42_304:
.Ltmp566:
	.loc	23 0 18 is_stmt 0
	add	r0, sp, #488
	.loc	67 67 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime4park16CachedParkThreadECs4ssB4Iq2ArV_5mgasm
.Ltmp2068:
.Ltmp567:
.LBB42_305:
.Ltmp581:
	.loc	67 0 5 is_stmt 0
	add	r0, sp, #88
	.loc	71 248 17 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio4sync6notify8NotifiedECs4ssB4Iq2ArV_5mgasm
.Ltmp582:
	b	.LBB42_322
.LBB42_306:
.Ltmp533:
.Ltmp2069:
	.loc	70 144 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2070:
.LBB42_307:
.Ltmp583:
	.loc	71 215 63
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.LBB42_308:
.Ltmp568:
.Ltmp2071:
	.loc	67 59 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.LBB42_309:
.Ltmp565:
.Ltmp2072:
	.loc	68 390 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2073:
.LBB42_310:
.Ltmp636:
	.loc	68 390 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2074:
.LBB42_311:
.Ltmp436:
	.loc	68 0 5 is_stmt 0
	b	.LBB42_318
	.p2align	2
.LCPI42_36:
.Ltmp2075:
	.long	_RNvNCNKNvNtNtCsaHHVq7Btlj_5tokio7runtime7context7CONTEXT0023___RUST_STD_INTERNAL_VAL(GOTTPOFF)-(.LPC42_0+8-.Ltmp2075)
	.p2align	2
.LBB42_313:
.Ltmp481:
	mov	r8, r0
.Ltmp482:
.Ltmp2076:
	.loc	2 848 1 is_stmt 1
	mov	r0, r5
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtCslvomK0CpVM2_5alloc5boxed3BoxNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread4CoreEECs4ssB4Iq2ArV_5mgasm
.Ltmp2077:
.Ltmp483:
.LBB42_314:
	.loc	3 978 49
	ldr	r0, [sp, #20]
	str	r0, [r4, #32]
.Ltmp2078:
	.loc	65 464 5
	b	.LBB42_319
.LBB42_315:
.Ltmp506:
.Ltmp2079:
	.loc	71 1012 57
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2080:
.LBB42_316:
.Ltmp524:
	.loc	71 0 57 is_stmt 0
	mov	r8, r0
.Ltmp2081:
	.loc	26 558 18 is_stmt 1
	ldr	r0, [r9, #4]
.Ltmp2082:
	.loc	26 2058 29
	add	r0, r0, #1
.Ltmp2083:
	.loc	3 978 49
	str	r0, [r9, #4]
.Ltmp2084:
	.loc	2 848 1
	b	.LBB42_319
.Ltmp2085:
.LBB42_317:
.Ltmp425:
.LBB42_318:
	.loc	2 0 1 is_stmt 0
	mov	r8, r0
.LBB42_319:
.Ltmp525:
	add	r0, sp, #448
	.loc	71 1037 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread9CoreGuardECs4ssB4Iq2ArV_5mgasm
.Ltmp526:
	b	.LBB42_322
.Ltmp2086:
.LBB42_320:
.Ltmp552:
.LBB42_321:
	.loc	71 0 5 is_stmt 0
	mov	r8, r0
.LBB42_322:
.Ltmp584:
	add	r0, sp, #348
	.loc	62 66 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7runtime17EnterRuntimeGuardECs4ssB4Iq2ArV_5mgasm
.Ltmp585:
	b	.LBB42_339
.Ltmp2087:
.LBB42_323:
.Ltmp586:
	.loc	62 35 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.LBB42_324:
.Ltmp527:
.Ltmp2088:
	.loc	71 1002 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2089:
.LBB42_325:
.Ltmp670:
	.loc	71 0 5 is_stmt 0
	mov	r8, r0
.LBB42_326:
.Ltmp671:
	add	r0, sp, #88
.Ltmp2090:
	.loc	62 66 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7runtime17EnterRuntimeGuardECs4ssB4Iq2ArV_5mgasm
.Ltmp672:
	b	.LBB42_340
.Ltmp2091:
.LBB42_327:
.Ltmp466:
	.loc	62 0 5 is_stmt 0
	mov	r6, r0
.LBB42_328:
.Ltmp2092:
	.loc	26 558 18 is_stmt 1
	ldr	r0, [r9, #4]
.Ltmp2093:
	.loc	26 2058 29
	add	r0, r0, #1
.Ltmp2094:
	.loc	3 978 49
	str	r0, [r9, #4]
.Ltmp2095:
	.loc	71 0 0 is_stmt 0
	b	.LBB42_332
.LBB42_329:
.Ltmp463:
.LBB42_330:
	mov	r6, r0
	b	.LBB42_332
.LBB42_331:
.Ltmp444:
	mov	r6, r0
.Ltmp445:
.Ltmp2096:
	.loc	2 848 1 is_stmt 1
	mov	r0, r5
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtCslvomK0CpVM2_5alloc5boxed3BoxNtNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler14current_thread4CoreEECs4ssB4Iq2ArV_5mgasm
.Ltmp2097:
.Ltmp446:
.LBB42_332:
.Ltmp498:
	.loc	25 594 23
	mov	r0, r6
	bl	_RNvNvNtCs4KUdKMMhjNn_3std9panicking12catch_unwind7cleanup
.Ltmp2098:
.Ltmp499:
	.loc	71 0 0 is_stmt 0
	mov	r5, r0
	mov	r10, r1
.Ltmp2099:
	.loc	71 1020 40 is_stmt 1
	b	.LBB42_165
.Ltmp2100:
.LBB42_334:
.Ltmp447:
	.loc	71 514 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2101:
.LBB42_335:
.Ltmp500:
	.loc	25 587 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking19panic_cannot_unwind
.Ltmp2102:
.LBB42_336:
.Ltmp677:
	.loc	25 0 5 is_stmt 0
	mov	r8, r0
.Ltmp678:
	add	r0, sp, #24
.Ltmp2103:
	.loc	62 75 1 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNCINvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler12multi_threadNtBH_11MultiThread8block_onNCNvCs4ssB4Iq2ArV_5mgasm4main0E0EB27_
.Ltmp679:
	b	.LBB42_340
.LBB42_337:
.Ltmp680:
	.loc	62 35 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2104:
.LBB42_338:
.Ltmp591:
	.loc	62 0 1 is_stmt 0
	mov	r8, r0
.LBB42_339:
.Ltmp592:
	add	r0, sp, #312
.Ltmp2105:
	.loc	71 251 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNCINvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler12multi_threadNtBH_11MultiThread8block_onNCNvCs4ssB4Iq2ArV_5mgasm4main0E0EB27_
.Ltmp2106:
.Ltmp593:
.LBB42_340:
.Ltmp681:
	.loc	71 0 5 is_stmt 0
	add	r0, sp, #300
	.loc	60 398 5 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime6handle10EnterGuardECs4ssB4Iq2ArV_5mgasm
.Ltmp2107:
.Ltmp682:
.LBB42_341:
	.loc	60 0 5 is_stmt 0
	mov	r5, #0
.Ltmp684:
	add	r0, sp, #40
	.loc	41 61 231 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime7runtime7RuntimeECs4ssB4Iq2ArV_5mgasm
.Ltmp685:
	b	.LBB42_346
.LBB42_342:
.Ltmp594:
.Ltmp2108:
	.loc	71 212 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2109:
.LBB42_343:
.Ltmp683:
	.loc	60 368 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2110:
.LBB42_344:
.Ltmp688:
	.loc	60 0 5 is_stmt 0
	mov	r8, r0
.Ltmp2111:
	.loc	2 848 1 is_stmt 1
	ldrb	r0, [sp, #40]
	mov	r5, #1
	cmp	r0, #3
	bne	.LBB42_346
.Ltmp689:
	orr	r0, r4, #4
.Ltmp2112:
	.loc	2 848 1 is_stmt 0
	bl	_RNvXsd_NtNtCsiK91Hj7JRZu_4core2io5errorNtB5_11CustomOwnerNtNtNtB9_3ops4drop4Drop4drop
.Ltmp2113:
.Ltmp690:
.LBB42_346:
.Ltmp692:
	.loc	2 0 1
	add	r0, sp, #136
	.loc	41 61 231 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNtNtNtCsaHHVq7Btlj_5tokio7runtime7builder7BuilderECs4ssB4Iq2ArV_5mgasm
.Ltmp2114:
.Ltmp693:
	.loc	41 61 233 is_stmt 0
	cmp	r5, #0
	beq	.LBB42_349
.LBB42_348:
.Ltmp694:
	.loc	41 0 233
	add	r0, sp, #24
	.loc	41 61 233
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueNCINvMNtNtNtCsaHHVq7Btlj_5tokio7runtime9scheduler12multi_threadNtBH_11MultiThread8block_onNCNvCs4ssB4Iq2ArV_5mgasm4main0E0EB27_
.Ltmp695:
.LBB42_349:
	.loc	41 0 233
	mov	r0, r8
	bl	_Unwind_Resume
.LBB42_350:
.Ltmp691:
.Ltmp2115:
	.loc	50 1178 5 is_stmt 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2116:
.LBB42_351:
.Ltmp696:
	.loc	41 61 22
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2117:
	.loc	41 0 22 is_stmt 0
.Ltmp2118:
	.p2align	2
.LCPI42_2:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.30-(.LPC42_2+8)
.LCPI42_3:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.29-(.LPC42_3+8)
.LCPI42_4:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.32-(.LPC42_4+8)
.LCPI42_5:
	.long	_RINvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local6native5eager7destroyNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7ContextECs4ssB4Iq2ArV_5mgasm-(.LPC42_5+8)
.LCPI42_6:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.8-(.LPC42_6+8)
.LCPI42_7:
	.long	_RINvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local6native5eager7destroyNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7ContextECs4ssB4Iq2ArV_5mgasm-(.LPC42_7+8)
.LCPI42_8:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.17-(.LPC42_8+8)
.LCPI42_9:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.31-(.LPC42_9+8)
.LCPI42_10:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.18-(.LPC42_10+8)
.LCPI42_11:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.15-(.LPC42_11+8)
.LCPI42_12:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.1-(.LPC42_12+8)
.LCPI42_13:
	.long	_RINvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local6native5eager7destroyNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7ContextECs4ssB4Iq2ArV_5mgasm-(.LPC42_13+8)
.LCPI42_14:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.8-(.LPC42_14+8)
.LCPI42_15:
	.long	_RINvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local6native5eager7destroyNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7ContextECs4ssB4Iq2ArV_5mgasm-(.LPC42_15+8)
.LCPI42_16:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.9-(.LPC42_16+8)
.LCPI42_17:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.2-(.LPC42_17+8)
.LCPI42_18:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.10-(.LPC42_18+8)
.LCPI42_19:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.20-(.LPC42_19+8)
.LCPI42_20:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.31-(.LPC42_20+8)
.LCPI42_21:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.21-(.LPC42_21+8)
.LCPI42_22:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.11-(.LPC42_22+8)
.LCPI42_23:
	.long	_RINvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local6native5eager7destroyNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7ContextECs4ssB4Iq2ArV_5mgasm-(.LPC42_23+8)
.LCPI42_24:
	.long	_RINvNtNtNtNtCs4KUdKMMhjNn_3std3sys12thread_local6native5eager7destroyNtNtNtCsaHHVq7Btlj_5tokio7runtime7context7ContextECs4ssB4Iq2ArV_5mgasm-(.LPC42_24+8)
.LCPI42_25:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.2-(.LPC42_25+8)
.LCPI42_26:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.4-(.LPC42_26+8)
.LCPI42_27:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.5-(.LPC42_27+8)
.LCPI42_28:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.6-(.LPC42_28+8)
.LCPI42_29:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.22-(.LPC42_29+8)
.LCPI42_30:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.8-(.LPC42_30+8)
.LCPI42_31:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.12-(.LPC42_31+8)
.LCPI42_32:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.19-(.LPC42_32+8)
.LCPI42_33:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.15-(.LPC42_33+8)
.LCPI42_34:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.30-(.LPC42_34+8)
.Lfunc_end42:
	.size	_RNvCs4ssB4Iq2ArV_5mgasm4main, .Lfunc_end42-_RNvCs4ssB4Iq2ArV_5mgasm4main
	.cfi_endproc

_RNvMs4_NtNtCs23Qzwsa11nr_12futures_util6stream17futures_unorderedINtB5_16FuturesUnorderedINtNtNtB7_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEE4pushCs4ssB4Iq2ArV_5mgasm:
.Lfunc_begin44:
	.loc	18 177 0 is_stmt 1
	.fnstart
	.cfi_startproc
	.save	{r4, r5, r6, r7, r8, r9, r11, lr}
	push	{r4, r5, r6, r7, r8, r9, r11, lr}
	.cfi_def_cfa_offset 32
	.cfi_offset lr, -4
	.cfi_offset r11, -8
	.cfi_offset r9, -12
	.cfi_offset r8, -16
	.cfi_offset r7, -20
	.cfi_offset r6, -24
	.cfi_offset r5, -28
	.cfi_offset r4, -32
	.pad	#64
	sub	sp, sp, #64
	.cfi_def_cfa_offset 96
	mov	r8, r0
.Ltmp2150:
	.loc	14 454 20 prologue_end
	ldr	r0, [r0]
.Ltmp2151:
	.loc	26 2335 9
	str	r2, [sp, #8]
.Ltmp2152:
	.loc	26 2437 9
	add	r2, r0, #4
.Ltmp2153:
	.loc	26 2335 9
	str	r1, [sp, #4]
.Ltmp2154:
	.loc	10 1935 53
	ldr	r12, [r0, #8]
.Ltmp2155:
	.loc	26 2335 9
	mov	r1, #1
	str	r1, [sp]
.Ltmp2156:
.LBB44_1:
	.loc	9 4319 24
	ldr	r3, [r2]
.Ltmp2157:
.LBB44_2:
	.loc	10 2051 16
	cmn	r3, #1
	beq	.LBB44_7
	.loc	10 2058 16
	cmp	r3, #0
	bmi	.LBB44_19
.Ltmp2158:
	.loc	9 4474 17
	ldrex	r5, [r2]
	cmp	r5, r3
	bne	.LBB44_6
.Ltmp2159:
	.loc	10 2068 0
	add	r3, r3, #1
.Ltmp2160:
	.loc	9 4474 17
	strex	r1, r3, [r2]
	mov	r3, r5
	cmp	r1, #0
	beq	.LBB44_8
	b	.LBB44_2
.LBB44_6:
	clrex
	mov	r3, r5
	b	.LBB44_2
.Ltmp2161:
.LBB44_7:
	.file	81 "/rustc/20ddd01716a87c0fcf06ae4752d85a4abc15bcdf" "library/core/src/../../stdarch/crates/core_arch/src/arm_shared/hints.rs"
	.loc	81 98 5
	yield
.Ltmp2162:
	.loc	41 0 0 is_stmt 0
	b	.LBB44_1
.LBB44_8:
.Ltmp2163:
	.loc	9 4474 17 is_stmt 1
	dmb	ish
.Ltmp2164:
	.loc	18 178 29
	add	lr, sp, #28
	ldm	sp, {r1, r2, r3}
	mov	r9, #0
.Ltmp2165:
	.loc	10 447 34
	str	r9, [sp, #52]
.Ltmp2166:
	.loc	18 178 29
	stm	lr, {r1, r2, r3}
.Ltmp2167:
	.loc	10 447 34
	mov	r1, #1
.Ltmp2168:
	.loc	10 1940 18
	add	r2, r12, #8
.Ltmp2169:
	.loc	10 447 34
	strh	r1, [sp, #56]
	str	r9, [sp, #48]
	str	r9, [sp, #44]
	str	r2, [sp, #40]
	str	r0, [sp, #24]
	str	r1, [sp, #20]
	str	r1, [sp, #16]
.Ltmp2170:
	.loc	5 156 9
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc35___rust_no_alloc_shim_is_unstable_v2
	.loc	5 158 9
	mov	r0, #44
	mov	r1, #4
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc12___rust_alloc
	add	r12, sp, #16
.Ltmp2171:
	.loc	4 258 5
	cmp	r0, #0
	beq	.LBB44_20
.Ltmp2172:
	.loc	4 305 56
	ldm	r12!, {r3, r4, r5, r6, r7}
	mov	r2, r0
	stm	r2!, {r3, r4, r5, r6, r7}
	ldm	r12, {r1, r3, r4, r5, r6, r7}
	stm	r2, {r1, r3, r4, r5, r6, r7}
.Ltmp2173:
	.loc	26 2437 9
	add	r3, r8, #4
.Ltmp2174:
	.loc	10 1940 18
	add	r1, r0, #8
.Ltmp2175:
	.loc	9 4303 24
	strb	r9, [r8, #8]
.Ltmp2176:
	.loc	9 4339 23
	dmb	ish
.LBB44_10:
	ldrex	r2, [r3]
	strex	r7, r1, [r3]
	cmp	r7, #0
	bne	.LBB44_10
.Ltmp2177:
	.loc	18 316 30
	cmp	r2, #0
.Ltmp2178:
	.loc	9 4339 23
	dmb	ish
.Ltmp2179:
	.loc	18 316 30
	beq	.LBB44_15
.Ltmp2180:
	.loc	14 454 20
	ldr	r3, [r8]
.Ltmp2181:
	.loc	10 1935 53
	ldr	r3, [r3, #8]
.Ltmp2182:
	.loc	10 1940 18
	add	r3, r3, #8
.Ltmp2183:
.LBB44_13:
	.loc	9 4320 24
	ldr	r7, [r2, #16]
	dmb	ish
.Ltmp2184:
	.loc	24 154 16
	cmp	r7, r3
	beq	.LBB44_13
.Ltmp2185:
	.loc	18 322 17
	ldr	r3, [r2, #24]
	add	r3, r3, #1
.Ltmp2186:
	.loc	18 324 13
	str	r3, [r0, #32]
.Ltmp2187:
	.loc	9 4304 24
	dmb	ish
	str	r2, [r0, #24]
.Ltmp2188:
	.loc	18 333 17
	str	r1, [r2, #20]
	.loc	18 332 13
	b	.LBB44_16
.LBB44_15:
	.loc	18 324 13
	mov	r2, #1
	str	r2, [r0, #32]
	mov	r2, #0
.Ltmp2189:
	.loc	9 4304 24
	dmb	ish
	str	r2, [r0, #24]
.Ltmp2190:
.LBB44_16:
	.loc	14 454 20
	ldr	r3, [r8]
	mov	r2, #0
.Ltmp2191:
	.loc	9 4303 24
	str	r2, [r0, #36]
.Ltmp2192:
	.loc	26 2437 9
	add	r2, r3, #24
.Ltmp2193:
	.loc	9 4339 23
	dmb	ish
.LBB44_17:
	ldrex	r0, [r2]
	strex	r3, r1, [r2]
	cmp	r3, #0
	bne	.LBB44_17
	dmb	ish
.Ltmp2194:
	.loc	9 4304 24
	str	r1, [r0, #28]
.Ltmp2195:
	.loc	18 203 6 epilogue_begin
	add	sp, sp, #64
	pop	{r4, r5, r6, r7, r8, r9, r11, pc}
.LBB44_19:
.Ltmp2196:
	.loc	10 2059 17
	ldr	r0, .LCPI44_0
.LPC44_0:
	add	r0, pc, r0
.Ltmp709:
	bl	_RNvNtCslvomK0CpVM2_5alloc4sync18panic_arc_overflow
.Ltmp710:
	b	.LBB44_21
.Ltmp2197:
.LBB44_20:
.Ltmp703:
	.loc	4 260 19
	mov	r0, #4
	mov	r1, #44
.Ltmp2198:
	.loc	10 447 0
	add	r5, r12, #8
.Ltmp2199:
	.loc	4 260 19
	bl	_RNvNtCslvomK0CpVM2_5alloc5alloc18handle_alloc_error
.Ltmp2200:
.Ltmp704:
.LBB44_21:
	.loc	18 0 0 is_stmt 0
	.inst	0xe7ffdefe
.LBB44_22:
.Ltmp705:
	mov	r4, r0
.Ltmp706:
.Ltmp2201:
	.loc	2 848 1 is_stmt 1
	mov	r0, r5
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtNtNtCs23Qzwsa11nr_12futures_util6stream17futures_unordered4task4TaskINtNtNtBI_6stream11into_future12StreamFutureINtNtB4_3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEEECs4ssB4Iq2ArV_5mgasm
.Ltmp707:
	b	.LBB44_25
.Ltmp2202:
.LBB44_23:
.Ltmp708:
	.loc	4 300 5
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2203:
.LBB44_24:
.Ltmp711:
	.loc	4 0 5 is_stmt 0
	mov	r4, r0
.Ltmp712:
	mov	r0, sp
	.loc	18 187 9 is_stmt 1
	bl	_RINvNtCsiK91Hj7JRZu_4core3ptr9drop_glueINtNtB4_4cell10UnsafeCellINtNtB4_6option6OptionINtNtNtNtCs23Qzwsa11nr_12futures_util6stream6stream11into_future12StreamFutureINtNtB4_3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEEEECs4ssB4Iq2ArV_5mgasm
.Ltmp713:
.LBB44_25:
	.loc	18 0 9 is_stmt 0
	mov	r0, r4
	bl	_Unwind_Resume
.LBB44_26:
.Ltmp714:
	.loc	18 177 5 is_stmt 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2204:
	.loc	18 0 5 is_stmt 0
.Ltmp2205:
	.p2align	2
.LCPI44_0:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.36-(.LPC44_0+8)
.Lfunc_end44:
	.size	_RNvMs4_NtNtCs23Qzwsa11nr_12futures_util6stream17futures_unorderedINtB5_16FuturesUnorderedINtNtNtB7_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEE4pushCs4ssB4Iq2ArV_5mgasm, .Lfunc_end44-_RNvMs4_NtNtCs23Qzwsa11nr_12futures_util6stream17futures_unorderedINtB5_16FuturesUnorderedINtNtNtB7_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEE4pushCs4ssB4Iq2ArV_5mgasm
	.cfi_endproc

_RNvXs1_NtNtCs23Qzwsa11nr_12futures_util6stream10select_allINtB5_9SelectAllINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEB2g_9poll_nextCs4ssB4Iq2ArV_5mgasm:
.Lfunc_begin49:
	.loc	43 93 0 is_stmt 1
	.fnstart
	.cfi_startproc
	.save	{r4, r5, r6, r7, r8, r9, r10, r11, lr}
	push	{r4, r5, r6, r7, r8, r9, r10, r11, lr}
	.cfi_def_cfa_offset 36
	.cfi_offset lr, -4
	.cfi_offset r11, -8
	.cfi_offset r10, -12
	.cfi_offset r9, -16
	.cfi_offset r8, -20
	.cfi_offset r7, -24
	.cfi_offset r6, -28
	.cfi_offset r5, -32
	.cfi_offset r4, -36
	.pad	#44
	sub	sp, sp, #44
	.cfi_def_cfa_offset 80
	ldr	r9, [r1]
	add	r4, r0, #4
	mov	r7, r0
	mov	r6, #0
	str	r0, [sp, #4]
	str	r9, [sp]
.LBB49_1:
.Ltmp2276:
	.loc	9 4320 24 prologue_end
	ldr	r0, [r4]
	mov	r1, #0
	dmb	ish
	str	r1, [sp, #8]
.Ltmp2277:
	.loc	18 244 22
	cmp	r0, #0
	beq	.LBB49_5
.Ltmp2278:
	.loc	14 454 20
	ldr	r1, [r7]
.Ltmp2279:
	.loc	10 1935 53
	ldr	r1, [r1, #8]
.Ltmp2280:
	.loc	10 1940 18
	add	r1, r1, #8
.Ltmp2281:
.LBB49_3:
	.loc	9 4320 24
	ldr	r2, [r0, #16]
	dmb	ish
.Ltmp2282:
	.loc	24 154 16
	cmp	r2, r1
	beq	.LBB49_3
.Ltmp2283:
	.loc	18 249 17
	ldr	r0, [r0, #24]
	str	r0, [sp, #8]
.Ltmp2284:
.LBB49_5:
	.loc	14 454 20
	ldr	r5, [r7]
.Ltmp2285:
	.loc	18 420 39
	mov	r1, r9
	.loc	18 420 9 is_stmt 0
	add	r0, r5, #12
	.loc	18 420 39
	bl	_RNvMNtNtNtCserejeuTvu0n_12futures_core4task10___internal12atomic_wakerNtB2_11AtomicWaker8register
	mov	r11, #0
	mov	r9, #0
	b	.LBB49_7
.LBB49_6:
.Ltmp2286:
	.loc	14 454 20 is_stmt 1
	ldr	r5, [r7]
.Ltmp2287:
.LBB49_7:
	.loc	22 53 28
	ldr	r1, [r5, #28]
.Ltmp2288:
	.loc	9 4320 24
	ldr	r10, [r1, #28]
	dmb	ish
.Ltmp2289:
	.loc	10 1935 53
	ldr	r0, [r5, #8]
.Ltmp2290:
	.loc	10 1940 18
	add	r0, r0, #8
.Ltmp2291:
	.loc	22 56 16
	cmp	r1, r0
	beq	.LBB49_9
	.loc	22 0 16 is_stmt 0
	mov	r0, r10
	mov	r10, r1
	.loc	22 66 17 is_stmt 1
	cmp	r0, #0
	bne	.LBB49_15
	b	.LBB49_11
.LBB49_9:
	.loc	22 57 20
	cmp	r10, #0
	beq	.LBB49_49
	.loc	22 61 17
	str	r10, [r5, #28]
.Ltmp2292:
	.loc	9 4320 24
	ldr	r0, [r10, #28]
	dmb	ish
.Ltmp2293:
	.loc	22 66 17
	cmp	r0, #0
	bne	.LBB49_15
.LBB49_11:
.Ltmp2294:
	.loc	9 4320 24
	ldr	r0, [r5, #24]
	dmb	ish
.Ltmp2295:
	.loc	22 72 17
	cmp	r0, r10
	bne	.LBB49_47
.Ltmp2296:
	.loc	10 1935 53
	ldr	r1, [r5, #8]
.Ltmp2297:
	.loc	22 0 0 is_stmt 0
	add	r0, r5, #24
.Ltmp2298:
	.loc	9 4303 24 is_stmt 1
	str	r6, [r1, #36]
.Ltmp2299:
	.loc	10 1940 18
	add	r1, r1, #8
.Ltmp2300:
	.loc	9 4339 23
	dmb	ish
.LBB49_13:
	ldrex	r2, [r0]
	strex	r3, r1, [r0]
	cmp	r3, #0
	bne	.LBB49_13
	dmb	ish
.Ltmp2301:
	.loc	9 4304 24
	str	r1, [r2, #28]
.Ltmp2302:
	.loc	9 4320 24
	ldr	r0, [r10, #28]
	dmb	ish
.Ltmp2303:
	.loc	22 80 17
	cmp	r0, #0
	beq	.LBB49_47
.LBB49_15:
	.loc	22 0 0 is_stmt 0
	str	r0, [r5, #28]
.Ltmp2304:
	.loc	18 452 32 is_stmt 1
	ldr	r0, [r10, #4]
	.loc	18 452 26 is_stmt 0
	cmp	r0, #0
	beq	.LBB49_19
.Ltmp2305:
	.loc	14 454 20 is_stmt 1
	ldr	r1, [r7, #4]
	ldr	r3, [r7]
.Ltmp2306:
	.loc	18 350 27
	ldr	r0, [r1, #24]
.Ltmp2307:
	.loc	9 4319 24
	ldr	r2, [r10, #16]
.Ltmp2308:
	.loc	10 1935 53
	ldr	r7, [r3, #8]
	str	r3, [sp, #12]
.Ltmp2309:
	.loc	18 358 17
	cmp	r2, #0
.Ltmp2310:
	.loc	18 354 24
	ldr	r3, [r10, #20]
.Ltmp2311:
	.loc	10 1940 18
	add	r7, r7, #8
.Ltmp2312:
	.loc	9 4303 24
	str	r7, [r10, #16]
.Ltmp2313:
	.loc	18 356 13
	str	r6, [r10, #20]
	.loc	18 358 17
	beq	.LBB49_23
	.loc	18 362 17
	cmp	r3, #0
	.loc	18 359 17
	str	r3, [r2, #20]
	.loc	18 362 17
	bne	.LBB49_24
	.loc	18 0 17 is_stmt 0
	mov	r1, r2
	.loc	18 365 17 is_stmt 1
	str	r2, [r4]
	b	.LBB49_25
.Ltmp2314:
.LBB49_19:
	.loc	19 956 22
	sub	r0, r10, #8
.Ltmp2315:
	.loc	10 1715 18
	str	r0, [sp, #28]
.Ltmp2316:
	.loc	9 4374 24
	dmb	ish
.LBB49_20:
	ldrex	r1, [r0]
	sub	r2, r1, #1
	strex	r3, r2, [r0]
	cmp	r3, #0
	bne	.LBB49_20
.Ltmp2317:
	.loc	10 2986 12
	cmp	r1, #1
	bne	.LBB49_6
	.loc	10 3030 18
	add	r0, sp, #28
.Ltmp2318:
	.loc	9 4818 24
	dmb	ish
.Ltmp2319:
	.loc	10 3030 18
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcINtNtNtNtCs23Qzwsa11nr_12futures_util6stream17futures_unordered4task4TaskINtNtNtBN_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtB7_5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEEE9drop_slowCs4ssB4Iq2ArV_5mgasm
	b	.LBB49_6
.Ltmp2320:
.LBB49_23:
	.loc	18 362 17
	cmp	r3, #0
	beq	.LBB49_41
.LBB49_24:
.Ltmp2321:
	.loc	9 4303 24
	str	r2, [r3, #16]
.Ltmp2322:
.LBB49_25:
	.loc	18 0 0 is_stmt 0
	sub	r0, r0, #1
.Ltmp2323:
	.loc	18 371 17 is_stmt 1
	str	r0, [r1, #24]
.Ltmp2324:
.LBB49_26:
	.loc	19 956 22
	sub	r7, r10, #8
.Ltmp2325:
	.loc	26 2437 9
	add	r1, r10, #32
.Ltmp2326:
	.loc	18 479 38
	str	r7, [sp, #16]
.Ltmp2327:
	.loc	9 4340 23
	dmb	ish
.LBB49_27:
	ldrexb	r0, [r1]
	strexb	r2, r6, [r1]
	cmp	r2, #0
	bne	.LBB49_27
.Ltmp2328:
	.loc	18 485 21
	cmp	r0, #0
.Ltmp2329:
	.loc	9 4340 23
	dmb	ish
.Ltmp2330:
	.loc	18 485 21
	beq	.LBB49_53
.Ltmp2331:
	.loc	9 4303 24
	strb	r6, [r10, #33]
.Ltmp2332:
	.loc	24 199 13
	str	r10, [sp, #24]
	ldr	r0, .LCPI49_2
.Ltmp2333:
	.loc	23 374 9
	str	r6, [sp, #36]
.Ltmp2334:
	.loc	32 767 15
	ldr	r5, [r10, #8]
.Ltmp2335:
	.loc	24 199 13
.LPC49_2:
	add	r0, pc, r0
	str	r0, [sp, #20]
	add	r0, sp, #20
.Ltmp2336:
	.loc	32 767 9
	cmp	r5, #0
.Ltmp2337:
	.loc	23 374 9
	str	r0, [sp, #32]
	str	r0, [sp, #28]
.Ltmp2338:
	.loc	32 767 9
	beq	.LBB49_54
.Ltmp2339:
	.file	83 "/cargo/registry/futures-util-0.3.34" "src/stream/stream/into_future.rs"
	.loc	83 85 22
	ldr	r8, [r10, #12]
.Ltmp2340:
	.loc	45 130 9
	ldr	r2, [r8, #12]
.Ltmp727:
	.loc	45 130 33 is_stmt 0
	add	r1, sp, #28
	mov	r0, r5
	blx	r2
.Ltmp2341:
.Ltmp728:
	.loc	83 85 13 is_stmt 1
	cmp	r0, #2
	bne	.LBB49_42
.Ltmp2342:
	.loc	9 4319 24
	ldrb	r0, [r10, #33]
.Ltmp2343:
	.loc	18 541 13
	add	r9, r9, #1
.Ltmp2344:
	.loc	9 4339 23
	dmb	ish
.Ltmp2345:
	.loc	18 548 21
	cmp	r0, #0
	addne	r11, r11, #1
.LBB49_33:
.Ltmp2346:
	.loc	9 4339 23
	ldrex	r0, [r4]
	strex	r1, r10, [r4]
	cmp	r1, #0
	bne	.LBB49_33
.Ltmp2347:
	.loc	18 316 30
	cmp	r0, #0
.Ltmp2348:
	.loc	9 4339 23
	dmb	ish
.Ltmp2349:
	.loc	18 316 30
	beq	.LBB49_38
.Ltmp2350:
	.loc	10 1935 53
	ldr	r1, [sp, #12]
	ldr	r1, [r1, #8]
.Ltmp2351:
	.loc	10 1940 18
	add	r1, r1, #8
.Ltmp2352:
.LBB49_36:
	.loc	9 4320 24
	ldr	r2, [r0, #16]
	dmb	ish
.Ltmp2353:
	.loc	24 154 16
	cmp	r2, r1
	beq	.LBB49_36
.Ltmp2354:
	.loc	18 322 17
	ldr	r1, [r0, #24]
	add	r1, r1, #1
.Ltmp2355:
	.loc	18 324 13
	str	r1, [r10, #24]
.Ltmp2356:
	.loc	9 4304 24
	dmb	ish
	str	r0, [r10, #16]
.Ltmp2357:
	.loc	18 333 17
	str	r10, [r0, #20]
	ldr	r7, [sp, #4]
.Ltmp2358:
	.loc	18 556 24
	cmp	r11, #1
	bls	.LBB49_39
	b	.LBB49_47
.LBB49_38:
.Ltmp2359:
	.loc	18 324 13
	mov	r0, #1
	str	r0, [r10, #24]
.Ltmp2360:
	.loc	9 4304 24
	dmb	ish
	str	r6, [r10, #16]
	ldr	r7, [sp, #4]
.Ltmp2361:
	.loc	18 556 24
	cmp	r11, #1
	bhi	.LBB49_47
.LBB49_39:
	ldr	r0, [sp, #8]
	cmp	r9, r0
	beq	.LBB49_47
.Ltmp2362:
	.loc	14 454 20
	ldr	r5, [r7]
.Ltmp2363:
	.loc	41 0 0 is_stmt 0
	b	.LBB49_7
.LBB49_41:
.Ltmp2364:
	.loc	18 365 17 is_stmt 1
	str	r6, [r4]
.Ltmp2365:
	.loc	18 370 17
	b	.LBB49_26
.Ltmp2366:
.LBB49_42:
	.loc	3 978 49
	str	r6, [r10, #8]
	mov	r10, r0
.Ltmp2367:
	.loc	18 509 36
	mov	r0, r7
	mov	r9, r1
	bl	_RNvMs4_NtNtCs23Qzwsa11nr_12futures_util6stream17futures_unorderedINtB5_16FuturesUnorderedINtNtNtB7_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEE12release_taskCs4ssB4Iq2ArV_5mgasm
.Ltmp2368:
	.loc	43 95 19
	cmp	r10, #0
	bne	.LBB49_51
.Ltmp2369:
	.loc	2 848 1
	ldr	r1, [r8]
	cmp	r1, #0
	beq	.LBB49_45
.Ltmp730:
	mov	r0, r5
	blx	r1
.Ltmp731:
.LBB49_45:
.Ltmp2370:
	.loc	3 468 14
	ldr	r1, [r8, #4]
	ldr	r7, [sp, #4]
	ldr	r9, [sp]
.Ltmp2371:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB49_1
.Ltmp2372:
	.loc	3 642 14
	ldr	r2, [r8, #8]
.Ltmp2373:
	.loc	5 205 14
	mov	r0, r5
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
.Ltmp2374:
	.loc	4 2069 9
	b	.LBB49_1
.Ltmp2375:
.LBB49_47:
	.loc	23 464 18
	ldr	r0, [sp]
	ldrd	r0, r1, [r0]
	ldr	r2, [r0, #8]
	mov	r0, r1
	blx	r2
.Ltmp2376:
.LBB49_48:
	.loc	23 0 18 is_stmt 0
	mov	r0, #2
	.loc	43 109 6 epilogue_begin is_stmt 1
	add	sp, sp, #44
	pop	{r4, r5, r6, r7, r8, r9, r10, r11, pc}
.LBB49_49:
.Ltmp2377:
	.loc	9 4319 24
	ldr	r0, [r4]
.Ltmp2378:
	.loc	18 427 24
	cmp	r0, #0
	bne	.LBB49_48
	.loc	18 430 25
	mov	r0, #1
	strb	r0, [r7, #8]
	mov	r0, #0
.Ltmp2379:
	.loc	43 109 6 epilogue_begin
	add	sp, sp, #44
	pop	{r4, r5, r6, r7, r8, r9, r10, r11, pc}
.LBB49_51:
	.loc	43 95 19
	cmn	r10, #1
	beq	.LBB49_48
.Ltmp2380:
	.loc	43 65 20
	ldr	r0, [sp, #4]
	mov	r1, r5
	mov	r2, r8
	bl	_RNvMs4_NtNtCs23Qzwsa11nr_12futures_util6stream17futures_unorderedINtB5_16FuturesUnorderedINtNtNtB7_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEE4pushCs4ssB4Iq2ArV_5mgasm
	mov	r0, #1
	mov	r1, r9
.Ltmp2381:
	.loc	43 109 6 epilogue_begin
	add	sp, sp, #44
	pop	{r4, r5, r6, r7, r8, r9, r10, r11, pc}
.LBB49_53:
.Ltmp2382:
	.loc	18 485 13
	ldr	r0, .LCPI49_0
	ldr	r2, .LCPI49_1
.LPC49_0:
	add	r0, pc, r0
.LPC49_1:
	add	r2, pc, r2
.Ltmp738:
	mov	r1, #22
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking5panic
.Ltmp739:
	b	.LBB49_55
.LBB49_54:
.Ltmp2383:
	.loc	32 971 21
	ldr	r0, .LCPI49_3
	ldr	r2, .LCPI49_4
.LPC49_3:
	add	r0, pc, r0
.LPC49_4:
	add	r2, pc, r2
.Ltmp733:
	mov	r1, #26
	bl	_RNvNtCsiK91Hj7JRZu_4core6option13expect_failed
.Ltmp2384:
.Ltmp734:
.LBB49_55:
	.loc	32 0 21 is_stmt 0
	.inst	0xe7ffdefe
.LBB49_56:
.Ltmp732:
.Ltmp2385:
	.loc	3 468 14 is_stmt 1
	ldr	r1, [r8, #4]
	mov	r4, r0
.Ltmp2386:
	.loc	4 2069 12
	cmp	r1, #0
	beq	.LBB49_65
.Ltmp2387:
	.loc	3 642 14
	ldr	r2, [r8, #8]
.Ltmp2388:
	.loc	5 205 14
	mov	r0, r5
	bl	_RNvCs6dWlJzLIJ2Z_7___rustc14___rust_dealloc
	mov	r0, r4
	bl	_Unwind_Resume
.Ltmp2389:
.LBB49_58:
.Ltmp729:
	.loc	5 0 14 is_stmt 0
	b	.LBB49_60
.LBB49_59:
.Ltmp735:
.LBB49_60:
	mov	r4, r0
.Ltmp736:
.Ltmp2390:
	.loc	18 509 36 is_stmt 1
	mov	r0, r7
	bl	_RNvMs4_NtNtCs23Qzwsa11nr_12futures_util6stream17futures_unorderedINtB5_16FuturesUnorderedINtNtNtB7_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEE12release_taskCs4ssB4Iq2ArV_5mgasm
.Ltmp737:
	b	.LBB49_65
.Ltmp2391:
.LBB49_61:
.Ltmp740:
	.loc	18 0 36 is_stmt 0
	mov	r4, r0
.Ltmp2392:
	.loc	9 4374 24 is_stmt 1
	dmb	ish
.LBB49_62:
	ldrex	r0, [r7]
	sub	r1, r0, #1
	strex	r2, r1, [r7]
	cmp	r2, #0
	bne	.LBB49_62
.Ltmp2393:
	.loc	10 2986 12
	cmp	r0, #1
	bne	.LBB49_65
.Ltmp2394:
	.loc	9 4818 24
	dmb	ish
.Ltmp741:
	add	r0, sp, #16
.Ltmp2395:
	.loc	10 3030 18
	bl	_RNvMsn_NtCslvomK0CpVM2_5alloc4syncINtB5_3ArcINtNtNtNtCs23Qzwsa11nr_12futures_util6stream17futures_unordered4task4TaskINtNtNtBN_6stream11into_future12StreamFutureINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtB7_5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEEE9drop_slowCs4ssB4Iq2ArV_5mgasm
.Ltmp2396:
.Ltmp742:
.LBB49_65:
	.loc	10 0 18 is_stmt 0
	mov	r0, r4
	bl	_Unwind_Resume
.LBB49_66:
.Ltmp743:
	.loc	18 411 5 is_stmt 1
	bl	_RNvNtCsiK91Hj7JRZu_4core9panicking16panic_in_cleanup
.Ltmp2397:
	.loc	18 0 5 is_stmt 0
.Ltmp2398:
	.p2align	2
.LCPI49_0:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.45-(.LPC49_0+8)
.LCPI49_1:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.47-(.LPC49_1+8)
.LCPI49_2:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.16-(.LPC49_2+8)
.LCPI49_3:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.39-(.LPC49_3+8)
.LCPI49_4:
	.long	.Lanon.f531372c1edce36b1850749aa3e137e0.41-(.LPC49_4+8)
.Lfunc_end49:
	.size	_RNvXs1_NtNtCs23Qzwsa11nr_12futures_util6stream10select_allINtB5_9SelectAllINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEB2g_9poll_nextCs4ssB4Iq2ArV_5mgasm, .Lfunc_end49-_RNvXs1_NtNtCs23Qzwsa11nr_12futures_util6stream10select_allINtB5_9SelectAllINtNtCsiK91Hj7JRZu_4core3pin3PinINtNtCslvomK0CpVM2_5alloc5boxed3BoxDNtNtCserejeuTvu0n_12futures_core6stream6Streamp4ItemlEL_EEEB2g_9poll_nextCs4ssB4Iq2ArV_5mgasm
	.cfi_endproc

_RNvXs1_NtNtNtCs23Qzwsa11nr_12futures_util6stream6stream3mapINtB5_3MapINtNtB9_4iter4IterINtNtNtCsiK91Hj7JRZu_4core3ops5range5RangelEENvNCNCNvCs4ssB4Iq2ArV_5mgasm4main006doubleENtNtCserejeuTvu0n_12futures_core6stream6Stream9poll_nextB2e_:
.Lfunc_begin50:
	.fnstart
	.cfi_startproc
	.loc	74 2215 50 prologue_end is_stmt 1
	ldrd	r2, r3, [r0]
.Ltmp2399:
	.loc	73 1100 12
	cmp	r2, r3
	bge	.LBB50_2
.Ltmp2400:
	.loc	47 2557 26
	add	r1, r2, #1
.Ltmp2401:
	.loc	73 1103 13
	str	r1, [r0]
.Ltmp2402:
	.loc	42 3 32
	lsl	r1, r2, #1
	mov	r0, #1
.Ltmp2403:
	.file	84 "/cargo/registry/futures-util-0.3.34" "src/stream/stream/map.rs"
	.loc	84 60 6
	bx	lr
.LBB50_2:
	.loc	84 0 6 is_stmt 0
	mov	r0, #0
	.loc	84 60 6 is_stmt 1
	bx	lr
.Ltmp2404:
.Lfunc_end50:
	.size	_RNvXs1_NtNtNtCs23Qzwsa11nr_12futures_util6stream6stream3mapINtB5_3MapINtNtB9_4iter4IterINtNtNtCsiK91Hj7JRZu_4core3ops5range5RangelEENvNCNCNvCs4ssB4Iq2ArV_5mgasm4main006doubleENtNtCserejeuTvu0n_12futures_core6stream6Stream9poll_nextB2e_, .Lfunc_end50-_RNvXs1_NtNtNtCs23Qzwsa11nr_12futures_util6stream6stream3mapINtB5_3MapINtNtB9_4iter4IterINtNtNtCsiK91Hj7JRZu_4core3ops5range5RangelEENvNCNCNvCs4ssB4Iq2ArV_5mgasm4main006doubleENtNtCserejeuTvu0n_12futures_core6stream6Stream9poll_nextB2e_
	.cfi_endproc

