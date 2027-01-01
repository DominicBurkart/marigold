	.section	__TEXT,__text,regular,pure_instructions
	.macosx_version_min 10, 4
	.globl	_sum                            ## -- Begin function sum
	.p2align	4, 0x90
_sum:                                   ## @sum
Lfunc_begin0:
	.file	0 "/work/clangfx" "dir with space/ex.c" md5 0xe7d4b30d358aa7fe8c681e30ffef9cc2
	.loc	0 2 0                           ## dir with space/ex.c:2:0
	.cfi_sections .debug_frame
	.cfi_startproc
## %bb.0:
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $esi
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset %rbp, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register %rbp
Ltmp0:
	##DEBUG_VALUE: sum:t <- 0
	##DEBUG_VALUE: i <- 0
	.loc	0 4 23 prologue_end             ## dir with space/ex.c:4:23
	testl	%esi, %esi
Ltmp1:
	.loc	0 4 5 is_stmt 0                 ## dir with space/ex.c:4:5
	jle	LBB0_1
Ltmp2:
## %bb.2:
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $esi
	##DEBUG_VALUE: sum:t <- 0
	##DEBUG_VALUE: i <- 0
	.loc	0 4 23                          ## dir with space/ex.c:4:23
	movl	%esi, %ecx
Ltmp3:
	.loc	0 4 5                           ## dir with space/ex.c:4:5
	cmpl	$8, %esi
	jae	LBB0_4
Ltmp4:
## %bb.3:
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $esi
	##DEBUG_VALUE: sum:t <- 0
	##DEBUG_VALUE: i <- 0
	.loc	0 0 5                           ## dir with space/ex.c:0:5
	xorl	%edx, %edx
	xorl	%eax, %eax
	jmp	LBB0_7
Ltmp5:
LBB0_1:
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $esi
	##DEBUG_VALUE: sum:t <- 0
	xorl	%eax, %eax
	.loc	0 6 5 epilogue_begin is_stmt 1  ## dir with space/ex.c:6:5
	popq	%rbp
	retq
Ltmp6:
LBB0_4:
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $esi
	##DEBUG_VALUE: sum:t <- 0
	##DEBUG_VALUE: i <- 0
	.loc	0 4 5                           ## dir with space/ex.c:4:5
	movl	%ecx, %edx
	andl	$2147483640, %edx               ## imm = 0x7FFFFFF8
	movl	%ecx, %eax
	shrl	$3, %eax
	andl	$268435455, %eax                ## imm = 0xFFFFFFF
	shlq	$5, %rax
	pxor	%xmm0, %xmm0
	xorl	%esi, %esi
Ltmp7:
	##DEBUG_VALUE: sum:n <- $ecx
	.loc	0 0 5 is_stmt 0                 ## dir with space/ex.c:0:5
	pxor	%xmm1, %xmm1
Ltmp8:
	.p2align	4, 0x90
LBB0_5:                                 ## =>This Inner Loop Header: Depth=1
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $ecx
	##DEBUG_VALUE: sum:t <- 0
	##DEBUG_VALUE: i <- 0
	.loc	0 5 17 is_stmt 1                ## dir with space/ex.c:5:17
	movdqu	(%rdi,%rsi), %xmm2
	movdqu	16(%rdi,%rsi), %xmm3
Ltmp9:
	.loc	0 1 33                          ## dir with space/ex.c:1:33
	pshufd	$245, %xmm2, %xmm4              ## xmm4 = xmm2[1,1,3,3]
	pmuludq	%xmm2, %xmm2
	pshufd	$232, %xmm2, %xmm2              ## xmm2 = xmm2[0,2,2,3]
	pmuludq	%xmm4, %xmm4
	pshufd	$232, %xmm4, %xmm4              ## xmm4 = xmm4[0,2,2,3]
	punpckldq	%xmm4, %xmm2            ## xmm2 = xmm2[0],xmm4[0],xmm2[1],xmm4[1]
Ltmp10:
	.loc	0 5 11                          ## dir with space/ex.c:5:11
	paddd	%xmm2, %xmm0
Ltmp11:
	.loc	0 1 33                          ## dir with space/ex.c:1:33
	pshufd	$245, %xmm3, %xmm2              ## xmm2 = xmm3[1,1,3,3]
	pmuludq	%xmm3, %xmm3
	pshufd	$232, %xmm3, %xmm3              ## xmm3 = xmm3[0,2,2,3]
	pmuludq	%xmm2, %xmm2
	pshufd	$232, %xmm2, %xmm2              ## xmm2 = xmm2[0,2,2,3]
	punpckldq	%xmm2, %xmm3            ## xmm3 = xmm3[0],xmm2[0],xmm3[1],xmm2[1]
Ltmp12:
	.loc	0 5 11                          ## dir with space/ex.c:5:11
	paddd	%xmm3, %xmm1
	.loc	0 4 29                          ## dir with space/ex.c:4:29
	addq	$32, %rsi
	cmpq	%rsi, %rax
	jne	LBB0_5
Ltmp13:
## %bb.6:
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $ecx
	##DEBUG_VALUE: sum:t <- 0
	##DEBUG_VALUE: i <- 0
	.loc	0 4 5 is_stmt 0                 ## dir with space/ex.c:4:5
	paddd	%xmm0, %xmm1
	pshufd	$238, %xmm1, %xmm0              ## xmm0 = xmm1[2,3,2,3]
	paddd	%xmm1, %xmm0
	pshufd	$85, %xmm0, %xmm1               ## xmm1 = xmm0[1,1,1,1]
	paddd	%xmm0, %xmm1
	movd	%xmm1, %eax
	cmpq	%rcx, %rdx
	je	LBB0_8
Ltmp14:
	.p2align	4, 0x90
LBB0_7:                                 ## =>This Inner Loop Header: Depth=1
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $ecx
	##DEBUG_VALUE: i <- $rdx
	##DEBUG_VALUE: sum:t <- $eax
	.loc	0 5 17 is_stmt 1                ## dir with space/ex.c:5:17
	movl	(%rdi,%rdx,4), %esi
Ltmp15:
	##DEBUG_VALUE: sq:x <- $esi
	.loc	0 1 33                          ## dir with space/ex.c:1:33
	imull	%esi, %esi
Ltmp16:
	.loc	0 5 11                          ## dir with space/ex.c:5:11
	addl	%esi, %eax
Ltmp17:
	##DEBUG_VALUE: sum:t <- $eax
	.loc	0 4 29                          ## dir with space/ex.c:4:29
	incq	%rdx
Ltmp18:
	##DEBUG_VALUE: i <- $rdx
	.loc	0 4 23 is_stmt 0                ## dir with space/ex.c:4:23
	cmpq	%rdx, %rcx
Ltmp19:
	.loc	0 4 5                           ## dir with space/ex.c:4:5
	jne	LBB0_7
Ltmp20:
LBB0_8:
	##DEBUG_VALUE: sum:v <- $rdi
	##DEBUG_VALUE: sum:n <- $ecx
	.loc	0 6 5 epilogue_begin is_stmt 1  ## dir with space/ex.c:6:5
	popq	%rbp
	retq
Ltmp21:
Lfunc_end0:
	.cfi_endproc
                                        ## -- End function
	.globl	_twice                          ## -- Begin function twice
	.p2align	4, 0x90
_twice:                                 ## @twice
Lfunc_begin1:
	.loc	0 8 0                           ## dir with space/ex.c:8:0
	.cfi_startproc
## %bb.0:
	##DEBUG_VALUE: twice:x <- $edi
	pushq	%rbp
	.cfi_def_cfa_offset 16
	.cfi_offset %rbp, -16
	movq	%rsp, %rbp
	.cfi_def_cfa_register %rbp
                                        ## kill: def $edi killed $edi def $rdi
	imull	%edi, %edi
Ltmp22:
	##DEBUG_VALUE: twice:x <- [DW_OP_LLVM_entry_value 1] $edi
	.loc	0 8 38 prologue_end             ## dir with space/ex.c:8:38
	leal	(%rdi,%rdi), %eax
	.loc	0 8 20 epilogue_begin is_stmt 0 ## dir with space/ex.c:8:20
	popq	%rbp
	retq
Ltmp23:
Lfunc_end1:
	.cfi_endproc
                                        ## -- End function
	.section	__DWARF,__debug_loclists,regular,debug
Lsection_debug_loc0:
.set Lset0, Ldebug_list_header_end0-Ldebug_list_header_start0 ## Length
	.long	Lset0
Ldebug_list_header_start0:
	.short	5                               ## Version
	.byte	8                               ## Address size
	.byte	0                               ## Segment selector size
	.long	5                               ## Offset entry count
Lloclists_table_base0:
.set Lset1, Ldebug_loc0-Lloclists_table_base0
	.long	Lset1
.set Lset2, Ldebug_loc1-Lloclists_table_base0
	.long	Lset2
.set Lset3, Ldebug_loc2-Lloclists_table_base0
	.long	Lset3
.set Lset4, Ldebug_loc3-Lloclists_table_base0
	.long	Lset4
.set Lset5, Ldebug_loc4-Lloclists_table_base0
	.long	Lset5
Ldebug_loc0:
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Lfunc_begin0-Lfunc_begin0      ##   starting offset
	.uleb128 Ltmp7-Lfunc_begin0             ##   ending offset
	.byte	1                               ## Loc expr size
	.byte	84                              ## super-register DW_OP_reg4
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Ltmp7-Lfunc_begin0             ##   starting offset
	.uleb128 Lfunc_end0-Lfunc_begin0        ##   ending offset
	.byte	1                               ## Loc expr size
	.byte	82                              ## super-register DW_OP_reg2
	.byte	0                               ## DW_LLE_end_of_list
Ldebug_loc1:
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Ltmp0-Lfunc_begin0             ##   starting offset
	.uleb128 Ltmp14-Lfunc_begin0            ##   ending offset
	.byte	3                               ## Loc expr size
	.byte	17                              ## DW_OP_consts
	.byte	0                               ## 0
	.byte	159                             ## DW_OP_stack_value
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Ltmp14-Lfunc_begin0            ##   starting offset
	.uleb128 Ltmp20-Lfunc_begin0            ##   ending offset
	.byte	1                               ## Loc expr size
	.byte	80                              ## super-register DW_OP_reg0
	.byte	0                               ## DW_LLE_end_of_list
Ldebug_loc2:
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Ltmp0-Lfunc_begin0             ##   starting offset
	.uleb128 Ltmp4-Lfunc_begin0             ##   ending offset
	.byte	3                               ## Loc expr size
	.byte	17                              ## DW_OP_consts
	.byte	0                               ## 0
	.byte	159                             ## DW_OP_stack_value
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Ltmp6-Lfunc_begin0             ##   starting offset
	.uleb128 Ltmp14-Lfunc_begin0            ##   ending offset
	.byte	3                               ## Loc expr size
	.byte	17                              ## DW_OP_consts
	.byte	0                               ## 0
	.byte	159                             ## DW_OP_stack_value
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Ltmp14-Lfunc_begin0            ##   starting offset
	.uleb128 Ltmp20-Lfunc_begin0            ##   ending offset
	.byte	1                               ## Loc expr size
	.byte	81                              ## DW_OP_reg1
	.byte	0                               ## DW_LLE_end_of_list
Ldebug_loc3:
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Ltmp15-Lfunc_begin0            ##   starting offset
	.uleb128 Ltmp16-Lfunc_begin0            ##   ending offset
	.byte	1                               ## Loc expr size
	.byte	84                              ## super-register DW_OP_reg4
	.byte	0                               ## DW_LLE_end_of_list
Ldebug_loc4:
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Lfunc_begin1-Lfunc_begin0      ##   starting offset
	.uleb128 Ltmp22-Lfunc_begin0            ##   ending offset
	.byte	1                               ## Loc expr size
	.byte	85                              ## super-register DW_OP_reg5
	.byte	4                               ## DW_LLE_offset_pair
	.uleb128 Ltmp22-Lfunc_begin0            ##   starting offset
	.uleb128 Lfunc_end1-Lfunc_begin0        ##   ending offset
	.byte	4                               ## Loc expr size
	.byte	163                             ## DW_OP_entry_value
	.byte	1                               ## 1
	.byte	85                              ## super-register DW_OP_reg5
	.byte	159                             ## DW_OP_stack_value
	.byte	0                               ## DW_LLE_end_of_list
Ldebug_list_header_end0:
	.section	__DWARF,__debug_abbrev,regular,debug
Lsection_abbrev:
	.byte	1                               ## Abbreviation Code
	.byte	17                              ## DW_TAG_compile_unit
	.byte	1                               ## DW_CHILDREN_yes
	.byte	37                              ## DW_AT_producer
	.byte	37                              ## DW_FORM_strx1
	.byte	19                              ## DW_AT_language
	.byte	5                               ## DW_FORM_data2
	.byte	3                               ## DW_AT_name
	.byte	37                              ## DW_FORM_strx1
	.ascii	"\202|"                         ## DW_AT_LLVM_sysroot
	.byte	37                              ## DW_FORM_strx1
	.byte	114                             ## DW_AT_str_offsets_base
	.byte	23                              ## DW_FORM_sec_offset
	.byte	16                              ## DW_AT_stmt_list
	.byte	23                              ## DW_FORM_sec_offset
	.byte	27                              ## DW_AT_comp_dir
	.byte	37                              ## DW_FORM_strx1
	.ascii	"\341\177"                      ## DW_AT_APPLE_optimized
	.byte	25                              ## DW_FORM_flag_present
	.byte	17                              ## DW_AT_low_pc
	.byte	27                              ## DW_FORM_addrx
	.byte	18                              ## DW_AT_high_pc
	.byte	6                               ## DW_FORM_data4
	.byte	115                             ## DW_AT_addr_base
	.byte	23                              ## DW_FORM_sec_offset
	.byte	116                             ## DW_AT_rnglists_base
	.byte	23                              ## DW_FORM_sec_offset
	.ascii	"\214\001"                      ## DW_AT_loclists_base
	.byte	23                              ## DW_FORM_sec_offset
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	2                               ## Abbreviation Code
	.byte	46                              ## DW_TAG_subprogram
	.byte	1                               ## DW_CHILDREN_yes
	.byte	3                               ## DW_AT_name
	.byte	37                              ## DW_FORM_strx1
	.byte	58                              ## DW_AT_decl_file
	.byte	11                              ## DW_FORM_data1
	.byte	59                              ## DW_AT_decl_line
	.byte	11                              ## DW_FORM_data1
	.byte	39                              ## DW_AT_prototyped
	.byte	25                              ## DW_FORM_flag_present
	.byte	73                              ## DW_AT_type
	.byte	19                              ## DW_FORM_ref4
	.ascii	"\341\177"                      ## DW_AT_APPLE_optimized
	.byte	25                              ## DW_FORM_flag_present
	.byte	32                              ## DW_AT_inline
	.byte	33                              ## DW_FORM_implicit_const
	.byte	1
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	3                               ## Abbreviation Code
	.byte	5                               ## DW_TAG_formal_parameter
	.byte	0                               ## DW_CHILDREN_no
	.byte	3                               ## DW_AT_name
	.byte	37                              ## DW_FORM_strx1
	.byte	58                              ## DW_AT_decl_file
	.byte	11                              ## DW_FORM_data1
	.byte	59                              ## DW_AT_decl_line
	.byte	11                              ## DW_FORM_data1
	.byte	73                              ## DW_AT_type
	.byte	19                              ## DW_FORM_ref4
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	4                               ## Abbreviation Code
	.byte	36                              ## DW_TAG_base_type
	.byte	0                               ## DW_CHILDREN_no
	.byte	3                               ## DW_AT_name
	.byte	37                              ## DW_FORM_strx1
	.byte	62                              ## DW_AT_encoding
	.byte	11                              ## DW_FORM_data1
	.byte	11                              ## DW_AT_byte_size
	.byte	11                              ## DW_FORM_data1
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	5                               ## Abbreviation Code
	.byte	46                              ## DW_TAG_subprogram
	.byte	1                               ## DW_CHILDREN_yes
	.byte	17                              ## DW_AT_low_pc
	.byte	27                              ## DW_FORM_addrx
	.byte	18                              ## DW_AT_high_pc
	.byte	6                               ## DW_FORM_data4
	.byte	64                              ## DW_AT_frame_base
	.byte	24                              ## DW_FORM_exprloc
	.byte	122                             ## DW_AT_call_all_calls
	.byte	25                              ## DW_FORM_flag_present
	.byte	3                               ## DW_AT_name
	.byte	37                              ## DW_FORM_strx1
	.byte	58                              ## DW_AT_decl_file
	.byte	11                              ## DW_FORM_data1
	.byte	59                              ## DW_AT_decl_line
	.byte	11                              ## DW_FORM_data1
	.byte	39                              ## DW_AT_prototyped
	.byte	25                              ## DW_FORM_flag_present
	.byte	73                              ## DW_AT_type
	.byte	19                              ## DW_FORM_ref4
	.byte	63                              ## DW_AT_external
	.byte	25                              ## DW_FORM_flag_present
	.ascii	"\341\177"                      ## DW_AT_APPLE_optimized
	.byte	25                              ## DW_FORM_flag_present
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	6                               ## Abbreviation Code
	.byte	5                               ## DW_TAG_formal_parameter
	.byte	0                               ## DW_CHILDREN_no
	.byte	2                               ## DW_AT_location
	.byte	24                              ## DW_FORM_exprloc
	.byte	3                               ## DW_AT_name
	.byte	37                              ## DW_FORM_strx1
	.byte	58                              ## DW_AT_decl_file
	.byte	11                              ## DW_FORM_data1
	.byte	59                              ## DW_AT_decl_line
	.byte	11                              ## DW_FORM_data1
	.byte	73                              ## DW_AT_type
	.byte	19                              ## DW_FORM_ref4
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	7                               ## Abbreviation Code
	.byte	5                               ## DW_TAG_formal_parameter
	.byte	0                               ## DW_CHILDREN_no
	.byte	2                               ## DW_AT_location
	.byte	34                              ## DW_FORM_loclistx
	.byte	3                               ## DW_AT_name
	.byte	37                              ## DW_FORM_strx1
	.byte	58                              ## DW_AT_decl_file
	.byte	11                              ## DW_FORM_data1
	.byte	59                              ## DW_AT_decl_line
	.byte	11                              ## DW_FORM_data1
	.byte	73                              ## DW_AT_type
	.byte	19                              ## DW_FORM_ref4
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	8                               ## Abbreviation Code
	.byte	52                              ## DW_TAG_variable
	.byte	0                               ## DW_CHILDREN_no
	.byte	2                               ## DW_AT_location
	.byte	34                              ## DW_FORM_loclistx
	.byte	3                               ## DW_AT_name
	.byte	37                              ## DW_FORM_strx1
	.byte	58                              ## DW_AT_decl_file
	.byte	11                              ## DW_FORM_data1
	.byte	59                              ## DW_AT_decl_line
	.byte	11                              ## DW_FORM_data1
	.byte	73                              ## DW_AT_type
	.byte	19                              ## DW_FORM_ref4
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	9                               ## Abbreviation Code
	.byte	11                              ## DW_TAG_lexical_block
	.byte	1                               ## DW_CHILDREN_yes
	.byte	85                              ## DW_AT_ranges
	.byte	35                              ## DW_FORM_rnglistx
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	10                              ## Abbreviation Code
	.byte	29                              ## DW_TAG_inlined_subroutine
	.byte	1                               ## DW_CHILDREN_yes
	.byte	49                              ## DW_AT_abstract_origin
	.byte	19                              ## DW_FORM_ref4
	.byte	85                              ## DW_AT_ranges
	.byte	35                              ## DW_FORM_rnglistx
	.byte	88                              ## DW_AT_call_file
	.byte	11                              ## DW_FORM_data1
	.byte	89                              ## DW_AT_call_line
	.byte	11                              ## DW_FORM_data1
	.byte	87                              ## DW_AT_call_column
	.byte	11                              ## DW_FORM_data1
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	11                              ## Abbreviation Code
	.byte	5                               ## DW_TAG_formal_parameter
	.byte	0                               ## DW_CHILDREN_no
	.byte	2                               ## DW_AT_location
	.byte	34                              ## DW_FORM_loclistx
	.byte	49                              ## DW_AT_abstract_origin
	.byte	19                              ## DW_FORM_ref4
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	12                              ## Abbreviation Code
	.byte	15                              ## DW_TAG_pointer_type
	.byte	0                               ## DW_CHILDREN_no
	.byte	73                              ## DW_AT_type
	.byte	19                              ## DW_FORM_ref4
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	13                              ## Abbreviation Code
	.byte	38                              ## DW_TAG_const_type
	.byte	0                               ## DW_CHILDREN_no
	.byte	73                              ## DW_AT_type
	.byte	19                              ## DW_FORM_ref4
	.byte	0                               ## EOM(1)
	.byte	0                               ## EOM(2)
	.byte	0                               ## EOM(3)
	.section	__DWARF,__debug_info,regular,debug
Lsection_info:
Lcu_begin0:
.set Lset6, Ldebug_info_end0-Ldebug_info_start0 ## Length of Unit
	.long	Lset6
Ldebug_info_start0:
	.short	5                               ## DWARF version number
	.byte	1                               ## DWARF Unit Type
	.byte	8                               ## Address Size (in bytes)
.set Lset7, Lsection_abbrev-Lsection_abbrev ## Offset Into Abbrev. Section
	.long	Lset7
	.byte	1                               ## Abbrev [1] 0xc:0xa1 DW_TAG_compile_unit
	.byte	0                               ## DW_AT_producer
	.short	29                              ## DW_AT_language
	.byte	1                               ## DW_AT_name
	.byte	2                               ## DW_AT_LLVM_sysroot
.set Lset8, Lstr_offsets_base0-Lsection_str_off ## DW_AT_str_offsets_base
	.long	Lset8
.set Lset9, Lline_table_start0-Lsection_line ## DW_AT_stmt_list
	.long	Lset9
	.byte	3                               ## DW_AT_comp_dir
                                        ## DW_AT_APPLE_optimized
	.byte	0                               ## DW_AT_low_pc
.set Lset10, Lfunc_end1-Lfunc_begin0    ## DW_AT_high_pc
	.long	Lset10
.set Lset11, Laddr_table_base0-Lsection_info0 ## DW_AT_addr_base
	.long	Lset11
.set Lset12, Lrnglists_table_base0-Ldebug_range0 ## DW_AT_rnglists_base
	.long	Lset12
.set Lset13, Lloclists_table_base0-Lsection_debug_loc0 ## DW_AT_loclists_base
	.long	Lset13
	.byte	2                               ## Abbrev [2] 0x2c:0x11 DW_TAG_subprogram
	.byte	4                               ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	1                               ## DW_AT_decl_line
                                        ## DW_AT_prototyped
	.long	61                              ## DW_AT_type
                                        ## DW_AT_APPLE_optimized
                                        ## DW_AT_inline
	.byte	3                               ## Abbrev [3] 0x34:0x8 DW_TAG_formal_parameter
	.byte	6                               ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	1                               ## DW_AT_decl_line
	.long	61                              ## DW_AT_type
	.byte	0                               ## End Of Children Mark
	.byte	4                               ## Abbrev [4] 0x3d:0x4 DW_TAG_base_type
	.byte	5                               ## DW_AT_name
	.byte	5                               ## DW_AT_encoding
	.byte	4                               ## DW_AT_byte_size
	.byte	5                               ## Abbrev [5] 0x41:0x48 DW_TAG_subprogram
	.byte	0                               ## DW_AT_low_pc
.set Lset14, Lfunc_end0-Lfunc_begin0    ## DW_AT_high_pc
	.long	Lset14
	.byte	1                               ## DW_AT_frame_base
	.byte	86
                                        ## DW_AT_call_all_calls
	.byte	7                               ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	2                               ## DW_AT_decl_line
                                        ## DW_AT_prototyped
	.long	61                              ## DW_AT_type
                                        ## DW_AT_external
                                        ## DW_AT_APPLE_optimized
	.byte	6                               ## Abbrev [6] 0x50:0xa DW_TAG_formal_parameter
	.byte	1                               ## DW_AT_location
	.byte	85
	.byte	9                               ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	2                               ## DW_AT_decl_line
	.long	162                             ## DW_AT_type
	.byte	7                               ## Abbrev [7] 0x5a:0x9 DW_TAG_formal_parameter
	.byte	0                               ## DW_AT_location
	.byte	10                              ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	2                               ## DW_AT_decl_line
	.long	61                              ## DW_AT_type
	.byte	8                               ## Abbrev [8] 0x63:0x9 DW_TAG_variable
	.byte	1                               ## DW_AT_location
	.byte	11                              ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	3                               ## DW_AT_decl_line
	.long	61                              ## DW_AT_type
	.byte	9                               ## Abbrev [9] 0x6c:0x1c DW_TAG_lexical_block
	.byte	0                               ## DW_AT_ranges
	.byte	8                               ## Abbrev [8] 0x6e:0x9 DW_TAG_variable
	.byte	2                               ## DW_AT_location
	.byte	12                              ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	4                               ## DW_AT_decl_line
	.long	61                              ## DW_AT_type
	.byte	10                              ## Abbrev [10] 0x77:0x10 DW_TAG_inlined_subroutine
	.long	44                              ## DW_AT_abstract_origin
	.byte	1                               ## DW_AT_ranges
	.byte	0                               ## DW_AT_call_file
	.byte	5                               ## DW_AT_call_line
	.byte	14                              ## DW_AT_call_column
	.byte	11                              ## Abbrev [11] 0x80:0x6 DW_TAG_formal_parameter
	.byte	3                               ## DW_AT_location
	.long	52                              ## DW_AT_abstract_origin
	.byte	0                               ## End Of Children Mark
	.byte	0                               ## End Of Children Mark
	.byte	0                               ## End Of Children Mark
	.byte	5                               ## Abbrev [5] 0x89:0x19 DW_TAG_subprogram
	.byte	1                               ## DW_AT_low_pc
.set Lset15, Lfunc_end1-Lfunc_begin1    ## DW_AT_high_pc
	.long	Lset15
	.byte	1                               ## DW_AT_frame_base
	.byte	86
                                        ## DW_AT_call_all_calls
	.byte	8                               ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	8                               ## DW_AT_decl_line
                                        ## DW_AT_prototyped
	.long	61                              ## DW_AT_type
                                        ## DW_AT_external
                                        ## DW_AT_APPLE_optimized
	.byte	7                               ## Abbrev [7] 0x98:0x9 DW_TAG_formal_parameter
	.byte	4                               ## DW_AT_location
	.byte	6                               ## DW_AT_name
	.byte	0                               ## DW_AT_decl_file
	.byte	8                               ## DW_AT_decl_line
	.long	61                              ## DW_AT_type
	.byte	0                               ## End Of Children Mark
	.byte	12                              ## Abbrev [12] 0xa2:0x5 DW_TAG_pointer_type
	.long	167                             ## DW_AT_type
	.byte	13                              ## Abbrev [13] 0xa7:0x5 DW_TAG_const_type
	.long	61                              ## DW_AT_type
	.byte	0                               ## End Of Children Mark
Ldebug_info_end0:
	.section	__DWARF,__debug_rnglists,regular,debug
Ldebug_range0:
.set Lset16, Ldebug_list_header_end1-Ldebug_list_header_start1 ## Length
	.long	Lset16
Ldebug_list_header_start1:
	.short	5                               ## Version
	.byte	8                               ## Address size
	.byte	0                               ## Segment selector size
	.long	2                               ## Offset entry count
Lrnglists_table_base0:
.set Lset17, Ldebug_ranges0-Lrnglists_table_base0
	.long	Lset17
.set Lset18, Ldebug_ranges1-Lrnglists_table_base0
	.long	Lset18
Ldebug_ranges0:
	.byte	4                               ## DW_RLE_offset_pair
	.uleb128 Ltmp0-Lfunc_begin0             ##   starting offset
	.uleb128 Ltmp4-Lfunc_begin0             ##   ending offset
	.byte	4                               ## DW_RLE_offset_pair
	.uleb128 Ltmp6-Lfunc_begin0             ##   starting offset
	.uleb128 Ltmp20-Lfunc_begin0            ##   ending offset
	.byte	0                               ## DW_RLE_end_of_list
Ldebug_ranges1:
	.byte	4                               ## DW_RLE_offset_pair
	.uleb128 Ltmp9-Lfunc_begin0             ##   starting offset
	.uleb128 Ltmp10-Lfunc_begin0            ##   ending offset
	.byte	4                               ## DW_RLE_offset_pair
	.uleb128 Ltmp11-Lfunc_begin0            ##   starting offset
	.uleb128 Ltmp12-Lfunc_begin0            ##   ending offset
	.byte	4                               ## DW_RLE_offset_pair
	.uleb128 Ltmp15-Lfunc_begin0            ##   starting offset
	.uleb128 Ltmp16-Lfunc_begin0            ##   ending offset
	.byte	0                               ## DW_RLE_end_of_list
Ldebug_list_header_end1:
	.section	__DWARF,__debug_str_offs,regular,debug
Lsection_str_off:
	.long	56                              ## Length of String Offsets Set
	.short	5
	.short	0
Lstr_offsets_base0:
	.section	__DWARF,__debug_str,regular,debug
Linfo_string:
	.asciz	"Ubuntu clang version 18.1.3 (1ubuntu1)" ## string offset=0
	.asciz	"dir with space/ex.c"           ## string offset=39
	.asciz	"/"                             ## string offset=59
	.asciz	"/work/clangfx" ## string offset=61
	.asciz	"sq"                            ## string offset=109
	.asciz	"int"                           ## string offset=112
	.asciz	"x"                             ## string offset=116
	.asciz	"sum"                           ## string offset=118
	.asciz	"twice"                         ## string offset=122
	.asciz	"v"                             ## string offset=128
	.asciz	"n"                             ## string offset=130
	.asciz	"t"                             ## string offset=132
	.asciz	"i"                             ## string offset=134
	.section	__DWARF,__debug_str_offs,regular,debug
	.long	0
	.long	39
	.long	59
	.long	61
	.long	109
	.long	112
	.long	116
	.long	118
	.long	122
	.long	128
	.long	130
	.long	132
	.long	134
	.section	__DWARF,__debug_addr,regular,debug
Lsection_info0:
.set Lset19, Ldebug_addr_end0-Ldebug_addr_start0 ## Length of contribution
	.long	Lset19
Ldebug_addr_start0:
	.short	5                               ## DWARF version number
	.byte	8                               ## Address size
	.byte	0                               ## Segment selector size
Laddr_table_base0:
	.quad	Lfunc_begin0
	.quad	Lfunc_begin1
Ldebug_addr_end0:
	.section	__DWARF,__debug_names,regular,debug
Ldebug_names_begin:
.set Lset20, Lnames_end0-Lnames_start0  ## Header: unit length
	.long	Lset20
Lnames_start0:
	.short	5                               ## Header: version
	.short	0                               ## Header: padding
	.long	1                               ## Header: compilation unit count
	.long	0                               ## Header: local type unit count
	.long	0                               ## Header: foreign type unit count
	.long	4                               ## Header: bucket count
	.long	4                               ## Header: name count
.set Lset21, Lnames_abbrev_end0-Lnames_abbrev_start0 ## Header: abbreviation table size
	.long	Lset21
	.long	8                               ## Header: augmentation string size
	.ascii	"LLVM0700"                      ## Header: augmentation string
.set Lset22, Lcu_begin0-Lsection_info   ## Compilation unit 0
	.long	Lset22
	.long	1                               ## Bucket 0
	.long	2                               ## Bucket 1
	.long	4                               ## Bucket 2
	.long	0                               ## Bucket 3
	.long	193495088                       ## Hash in Bucket 0
	.long	5863817                         ## Hash in Bucket 1
	.long	276113281                       ## Hash in Bucket 1
	.long	193506202                       ## Hash in Bucket 2
	.long	112                             ## String in Bucket 0: int
	.long	109                             ## String in Bucket 1: sq
	.long	122                             ## String in Bucket 1: twice
	.long	118                             ## String in Bucket 2: sum
.set Lset23, Lnames0-Lnames_entries0    ## Offset in Bucket 0
	.long	Lset23
.set Lset24, Lnames2-Lnames_entries0    ## Offset in Bucket 1
	.long	Lset24
.set Lset25, Lnames3-Lnames_entries0    ## Offset in Bucket 1
	.long	Lset25
.set Lset26, Lnames1-Lnames_entries0    ## Offset in Bucket 2
	.long	Lset26
Lnames_abbrev_start0:
	.ascii	"\230$"                         ## Abbrev code
	.byte	36                              ## DW_TAG_base_type
	.byte	3                               ## DW_IDX_die_offset
	.byte	19                              ## DW_FORM_ref4
	.byte	4                               ## DW_IDX_parent
	.byte	25                              ## DW_FORM_flag_present
	.byte	0                               ## End of abbrev
	.byte	0                               ## End of abbrev
	.ascii	"\230\035"                      ## Abbrev code
	.byte	29                              ## DW_TAG_inlined_subroutine
	.byte	3                               ## DW_IDX_die_offset
	.byte	19                              ## DW_FORM_ref4
	.byte	4                               ## DW_IDX_parent
	.byte	25                              ## DW_FORM_flag_present
	.byte	0                               ## End of abbrev
	.byte	0                               ## End of abbrev
	.ascii	"\230."                         ## Abbrev code
	.byte	46                              ## DW_TAG_subprogram
	.byte	3                               ## DW_IDX_die_offset
	.byte	19                              ## DW_FORM_ref4
	.byte	4                               ## DW_IDX_parent
	.byte	25                              ## DW_FORM_flag_present
	.byte	0                               ## End of abbrev
	.byte	0                               ## End of abbrev
	.byte	0                               ## End of abbrev list
Lnames_abbrev_end0:
Lnames_entries0:
Lnames0:
L0:
	.ascii	"\230$"                         ## Abbreviation code
	.long	61                              ## DW_IDX_die_offset
	.byte	0                               ## DW_IDX_parent
                                        ## End of list: int
Lnames2:
L1:
	.ascii	"\230\035"                      ## Abbreviation code
	.long	119                             ## DW_IDX_die_offset
	.byte	0                               ## DW_IDX_parent
                                        ## End of list: sq
Lnames3:
L3:
	.ascii	"\230."                         ## Abbreviation code
	.long	137                             ## DW_IDX_die_offset
	.byte	0                               ## DW_IDX_parent
                                        ## End of list: twice
Lnames1:
L2:
	.ascii	"\230."                         ## Abbreviation code
	.long	65                              ## DW_IDX_die_offset
	.byte	0                               ## DW_IDX_parent
                                        ## End of list: sum
	.p2align	2, 0x0
Lnames_end0:
.subsections_via_symbols
	.section	__DWARF,__debug_line,regular,debug
Lsection_line:
Lline_table_start0:
