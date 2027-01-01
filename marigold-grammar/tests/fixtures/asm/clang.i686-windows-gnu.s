	.text
	.def	@feat.00;
	.scl	3;
	.type	0;
	.endef
	.globl	@feat.00
.set @feat.00, 1
	.file	"ex.c"
	.def	_sum;
	.scl	2;
	.type	32;
	.endef
	.globl	_sum                            # -- Begin function sum
	.p2align	4, 0x90
_sum:                                   # @sum
Lfunc_begin0:
	.file	0 "/work/clangfx" "dir with space/ex.c" md5 0xe7d4b30d358aa7fe8c681e30ffef9cc2
	.loc	0 2 0                           # dir with space/ex.c:2:0
	.cfi_sections .debug_frame
	.cfi_startproc
# %bb.0:
	pushl	%ebp
	.cfi_def_cfa_offset 8
	pushl	%ebx
	.cfi_def_cfa_offset 12
	pushl	%edi
	.cfi_def_cfa_offset 16
	pushl	%esi
	.cfi_def_cfa_offset 20
	pushl	%eax
	.cfi_def_cfa_offset 24
	.cfi_offset %esi, -20
	.cfi_offset %edi, -16
	.cfi_offset %ebx, -12
	.cfi_offset %ebp, -8
Ltmp0:
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	movl	28(%esp), %edi
Ltmp1:
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:t <- 0
	.loc	0 4 23 prologue_end             # dir with space/ex.c:4:23
	testl	%edi, %edi
Ltmp2:
	.loc	0 4 5 is_stmt 0                 # dir with space/ex.c:4:5
	jle	LBB0_1
Ltmp3:
# %bb.2:
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	.loc	0 0 5                           # dir with space/ex.c:0:5
	movl	24(%esp), %edx
	.loc	0 4 5                           # dir with space/ex.c:4:5
	movl	%edi, %eax
	andl	$3, %eax
	movl	%eax, (%esp)                    # 4-byte Spill
	cmpl	$4, %edi
	jae	LBB0_8
Ltmp4:
# %bb.3:
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	.loc	0 0 5                           # dir with space/ex.c:0:5
	xorl	%esi, %esi
	xorl	%eax, %eax
	jmp	LBB0_4
Ltmp5:
LBB0_1:
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	xorl	%eax, %eax
	jmp	LBB0_7
Ltmp6:
LBB0_8:
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	.loc	0 4 5                           # dir with space/ex.c:4:5
	andl	$2147483644, %edi               # imm = 0x7FFFFFFC
	xorl	%esi, %esi
	xorl	%eax, %eax
Ltmp7:
	.p2align	4, 0x90
LBB0_9:                                 # =>This Inner Loop Header: Depth=1
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	#DEBUG_VALUE: sum:t <- $eax
	#DEBUG_VALUE: i <- $esi
	.loc	0 5 17 is_stmt 1                # dir with space/ex.c:5:17
	movl	(%edx,%esi,4), %ebx
	#DEBUG_VALUE: sq:x <- $ebx
Ltmp8:
	#DEBUG_VALUE: i <- [DW_OP_constu 1, DW_OP_or, DW_OP_stack_value] $esi
	movl	4(%edx,%esi,4), %ebp
Ltmp9:
	#DEBUG_VALUE: sq:x <- $ebp
	.loc	0 1 33                          # dir with space/ex.c:1:33
	imull	%ebx, %ebx
Ltmp10:
	.loc	0 5 11                          # dir with space/ex.c:5:11
	addl	%eax, %ebx
Ltmp11:
	#DEBUG_VALUE: sum:t <- $ebx
	.loc	0 1 33                          # dir with space/ex.c:1:33
	imull	%ebp, %ebp
Ltmp12:
	#DEBUG_VALUE: sq:x <- $ebp
	#DEBUG_VALUE: i <- [DW_OP_constu 2, DW_OP_or, DW_OP_stack_value] $esi
	#DEBUG_VALUE: sum:t <- undef
	.loc	0 5 17                          # dir with space/ex.c:5:17
	movl	8(%edx,%esi,4), %ecx
Ltmp13:
	#DEBUG_VALUE: sq:x <- $ecx
	.loc	0 1 33                          # dir with space/ex.c:1:33
	imull	%ecx, %ecx
Ltmp14:
	.loc	0 5 11                          # dir with space/ex.c:5:11
	addl	%ebp, %ecx
	addl	%ebx, %ecx
Ltmp15:
	#DEBUG_VALUE: i <- [DW_OP_constu 3, DW_OP_or, DW_OP_stack_value] $esi
	#DEBUG_VALUE: sum:t <- $ecx
	.loc	0 5 17 is_stmt 0                # dir with space/ex.c:5:17
	movl	12(%edx,%esi,4), %eax
Ltmp16:
	#DEBUG_VALUE: sq:x <- $eax
	.loc	0 1 33 is_stmt 1                # dir with space/ex.c:1:33
	imull	%eax, %eax
Ltmp17:
	.loc	0 5 11                          # dir with space/ex.c:5:11
	addl	%ecx, %eax
Ltmp18:
	#DEBUG_VALUE: sum:t <- $eax
	.loc	0 4 29                          # dir with space/ex.c:4:29
	addl	$4, %esi
Ltmp19:
	#DEBUG_VALUE: i <- $esi
	.loc	0 4 5 is_stmt 0                 # dir with space/ex.c:4:5
	cmpl	%esi, %edi
	jne	LBB0_9
Ltmp20:
LBB0_4:
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	.loc	0 0 5                           # dir with space/ex.c:0:5
	movl	(%esp), %ecx                    # 4-byte Reload
	.loc	0 4 5                           # dir with space/ex.c:4:5
	testl	%ecx, %ecx
	je	LBB0_7
Ltmp21:
# %bb.5:
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	leal	(%edx,%esi,4), %edx
	xorl	%esi, %esi
Ltmp22:
	.p2align	4, 0x90
LBB0_6:                                 # =>This Inner Loop Header: Depth=1
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	#DEBUG_VALUE: sum:t <- $eax
	#DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_stack_value] undef
	.loc	0 5 17 is_stmt 1                # dir with space/ex.c:5:17
	movl	(%edx,%esi,4), %edi
Ltmp23:
	#DEBUG_VALUE: sq:x <- $edi
	.loc	0 1 33                          # dir with space/ex.c:1:33
	imull	%edi, %edi
Ltmp24:
	.loc	0 5 11                          # dir with space/ex.c:5:11
	addl	%edi, %eax
Ltmp25:
	#DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_consts 1, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_plus, DW_OP_stack_value] undef
	#DEBUG_VALUE: sum:t <- $eax
	.loc	0 4 5                           # dir with space/ex.c:4:5
	incl	%esi
	cmpl	%esi, %ecx
	jne	LBB0_6
Ltmp26:
LBB0_7:
	#DEBUG_VALUE: sum:n <- [DW_OP_plus_uconst 28] [$esp+0]
	#DEBUG_VALUE: sum:v <- [DW_OP_plus_uconst 24] [$esp+0]
	.loc	0 6 5 epilogue_begin            # dir with space/ex.c:6:5
	addl	$4, %esp
	popl	%esi
	popl	%edi
	popl	%ebx
	popl	%ebp
	retl
Ltmp27:
Lfunc_end0:
	.cfi_endproc
                                        # -- End function
	.def	_twice;
	.scl	2;
	.type	32;
	.endef
	.globl	_twice                          # -- Begin function twice
	.p2align	4, 0x90
_twice:                                 # @twice
Lfunc_begin1:
	.loc	0 8 0                           # dir with space/ex.c:8:0
	.cfi_startproc
# %bb.0:
	#DEBUG_VALUE: twice:x <- [DW_OP_plus_uconst 4] [$esp+0]
	movl	4(%esp), %eax
	imull	%eax, %eax
Ltmp28:
	.loc	0 8 38 prologue_end             # dir with space/ex.c:8:38
	addl	%eax, %eax
	.loc	0 8 20 is_stmt 0                # dir with space/ex.c:8:20
	retl
Ltmp29:
Lfunc_end1:
	.cfi_endproc
                                        # -- End function
	.section	.debug_loclists,"dr"
Lsection_debug_loclists:
	.long	Ldebug_list_header_end0-Ldebug_list_header_start0 # Length
Ldebug_list_header_start0:
	.short	5                               # Version
	.byte	4                               # Address size
	.byte	0                               # Segment selector size
	.long	3                               # Offset entry count
Lloclists_table_base0:
	.long	Ldebug_loc0-Lloclists_table_base0
	.long	Ldebug_loc1-Lloclists_table_base0
	.long	Ldebug_loc2-Lloclists_table_base0
Ldebug_loc0:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp1-Lfunc_begin0             #   starting offset
	.uleb128 Ltmp7-Lfunc_begin0             #   ending offset
	.byte	3                               # Loc expr size
	.byte	17                              # DW_OP_consts
	.byte	0                               # 0
	.byte	159                             # DW_OP_stack_value
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp7-Lfunc_begin0             #   starting offset
	.uleb128 Ltmp8-Lfunc_begin0             #   ending offset
	.byte	1                               # Loc expr size
	.byte	86                              # DW_OP_reg6
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp8-Lfunc_begin0             #   starting offset
	.uleb128 Ltmp12-Lfunc_begin0            #   ending offset
	.byte	5                               # Loc expr size
	.byte	118                             # DW_OP_breg6
	.byte	0                               # 0
	.byte	49                              # DW_OP_lit1
	.byte	33                              # DW_OP_or
	.byte	159                             # DW_OP_stack_value
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp12-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp15-Lfunc_begin0            #   ending offset
	.byte	5                               # Loc expr size
	.byte	118                             # DW_OP_breg6
	.byte	0                               # 0
	.byte	50                              # DW_OP_lit2
	.byte	33                              # DW_OP_or
	.byte	159                             # DW_OP_stack_value
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp15-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp19-Lfunc_begin0            #   ending offset
	.byte	5                               # Loc expr size
	.byte	118                             # DW_OP_breg6
	.byte	0                               # 0
	.byte	51                              # DW_OP_lit3
	.byte	33                              # DW_OP_or
	.byte	159                             # DW_OP_stack_value
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp19-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp20-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	86                              # DW_OP_reg6
	.byte	0                               # DW_LLE_end_of_list
Ldebug_loc1:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp1-Lfunc_begin0             #   starting offset
	.uleb128 Ltmp7-Lfunc_begin0             #   ending offset
	.byte	3                               # Loc expr size
	.byte	17                              # DW_OP_consts
	.byte	0                               # 0
	.byte	159                             # DW_OP_stack_value
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp7-Lfunc_begin0             #   starting offset
	.uleb128 Ltmp11-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	80                              # DW_OP_reg0
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp11-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp12-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	83                              # DW_OP_reg3
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp15-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp18-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	81                              # DW_OP_reg1
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp18-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp20-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	80                              # DW_OP_reg0
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp22-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp26-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	80                              # DW_OP_reg0
	.byte	0                               # DW_LLE_end_of_list
Ldebug_loc2:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp9-Lfunc_begin0             #   starting offset
	.uleb128 Ltmp12-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	85                              # DW_OP_reg5
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp13-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp14-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	81                              # DW_OP_reg1
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp16-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp17-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	80                              # DW_OP_reg0
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 Ltmp23-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp24-Lfunc_begin0            #   ending offset
	.byte	1                               # Loc expr size
	.byte	87                              # DW_OP_reg7
	.byte	0                               # DW_LLE_end_of_list
Ldebug_list_header_end0:
	.section	.debug_abbrev,"dr"
Lsection_abbrev:
	.byte	1                               # Abbreviation Code
	.byte	17                              # DW_TAG_compile_unit
	.byte	1                               # DW_CHILDREN_yes
	.byte	37                              # DW_AT_producer
	.byte	37                              # DW_FORM_strx1
	.byte	19                              # DW_AT_language
	.byte	5                               # DW_FORM_data2
	.byte	3                               # DW_AT_name
	.byte	37                              # DW_FORM_strx1
	.byte	114                             # DW_AT_str_offsets_base
	.byte	23                              # DW_FORM_sec_offset
	.byte	16                              # DW_AT_stmt_list
	.byte	23                              # DW_FORM_sec_offset
	.byte	27                              # DW_AT_comp_dir
	.byte	37                              # DW_FORM_strx1
	.byte	17                              # DW_AT_low_pc
	.byte	27                              # DW_FORM_addrx
	.byte	18                              # DW_AT_high_pc
	.byte	6                               # DW_FORM_data4
	.byte	115                             # DW_AT_addr_base
	.byte	23                              # DW_FORM_sec_offset
	.byte	116                             # DW_AT_rnglists_base
	.byte	23                              # DW_FORM_sec_offset
	.ascii	"\214\001"                      # DW_AT_loclists_base
	.byte	23                              # DW_FORM_sec_offset
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	2                               # Abbreviation Code
	.byte	46                              # DW_TAG_subprogram
	.byte	1                               # DW_CHILDREN_yes
	.byte	3                               # DW_AT_name
	.byte	37                              # DW_FORM_strx1
	.byte	58                              # DW_AT_decl_file
	.byte	11                              # DW_FORM_data1
	.byte	59                              # DW_AT_decl_line
	.byte	11                              # DW_FORM_data1
	.byte	39                              # DW_AT_prototyped
	.byte	25                              # DW_FORM_flag_present
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	32                              # DW_AT_inline
	.byte	33                              # DW_FORM_implicit_const
	.byte	1
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	3                               # Abbreviation Code
	.byte	5                               # DW_TAG_formal_parameter
	.byte	0                               # DW_CHILDREN_no
	.byte	3                               # DW_AT_name
	.byte	37                              # DW_FORM_strx1
	.byte	58                              # DW_AT_decl_file
	.byte	11                              # DW_FORM_data1
	.byte	59                              # DW_AT_decl_line
	.byte	11                              # DW_FORM_data1
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	4                               # Abbreviation Code
	.byte	36                              # DW_TAG_base_type
	.byte	0                               # DW_CHILDREN_no
	.byte	3                               # DW_AT_name
	.byte	37                              # DW_FORM_strx1
	.byte	62                              # DW_AT_encoding
	.byte	11                              # DW_FORM_data1
	.byte	11                              # DW_AT_byte_size
	.byte	11                              # DW_FORM_data1
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	5                               # Abbreviation Code
	.byte	46                              # DW_TAG_subprogram
	.byte	1                               # DW_CHILDREN_yes
	.byte	17                              # DW_AT_low_pc
	.byte	27                              # DW_FORM_addrx
	.byte	18                              # DW_AT_high_pc
	.byte	6                               # DW_FORM_data4
	.byte	64                              # DW_AT_frame_base
	.byte	24                              # DW_FORM_exprloc
	.byte	122                             # DW_AT_call_all_calls
	.byte	25                              # DW_FORM_flag_present
	.byte	3                               # DW_AT_name
	.byte	37                              # DW_FORM_strx1
	.byte	58                              # DW_AT_decl_file
	.byte	11                              # DW_FORM_data1
	.byte	59                              # DW_AT_decl_line
	.byte	11                              # DW_FORM_data1
	.byte	39                              # DW_AT_prototyped
	.byte	25                              # DW_FORM_flag_present
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	63                              # DW_AT_external
	.byte	25                              # DW_FORM_flag_present
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	6                               # Abbreviation Code
	.byte	5                               # DW_TAG_formal_parameter
	.byte	0                               # DW_CHILDREN_no
	.byte	2                               # DW_AT_location
	.byte	24                              # DW_FORM_exprloc
	.byte	3                               # DW_AT_name
	.byte	37                              # DW_FORM_strx1
	.byte	58                              # DW_AT_decl_file
	.byte	11                              # DW_FORM_data1
	.byte	59                              # DW_AT_decl_line
	.byte	11                              # DW_FORM_data1
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	7                               # Abbreviation Code
	.byte	52                              # DW_TAG_variable
	.byte	0                               # DW_CHILDREN_no
	.byte	2                               # DW_AT_location
	.byte	34                              # DW_FORM_loclistx
	.byte	3                               # DW_AT_name
	.byte	37                              # DW_FORM_strx1
	.byte	58                              # DW_AT_decl_file
	.byte	11                              # DW_FORM_data1
	.byte	59                              # DW_AT_decl_line
	.byte	11                              # DW_FORM_data1
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	8                               # Abbreviation Code
	.byte	11                              # DW_TAG_lexical_block
	.byte	1                               # DW_CHILDREN_yes
	.byte	17                              # DW_AT_low_pc
	.byte	27                              # DW_FORM_addrx
	.byte	18                              # DW_AT_high_pc
	.byte	6                               # DW_FORM_data4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	9                               # Abbreviation Code
	.byte	29                              # DW_TAG_inlined_subroutine
	.byte	1                               # DW_CHILDREN_yes
	.byte	49                              # DW_AT_abstract_origin
	.byte	19                              # DW_FORM_ref4
	.byte	85                              # DW_AT_ranges
	.byte	35                              # DW_FORM_rnglistx
	.byte	88                              # DW_AT_call_file
	.byte	11                              # DW_FORM_data1
	.byte	89                              # DW_AT_call_line
	.byte	11                              # DW_FORM_data1
	.byte	87                              # DW_AT_call_column
	.byte	11                              # DW_FORM_data1
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	10                              # Abbreviation Code
	.byte	5                               # DW_TAG_formal_parameter
	.byte	0                               # DW_CHILDREN_no
	.byte	2                               # DW_AT_location
	.byte	34                              # DW_FORM_loclistx
	.byte	49                              # DW_AT_abstract_origin
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	11                              # Abbreviation Code
	.byte	15                              # DW_TAG_pointer_type
	.byte	0                               # DW_CHILDREN_no
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	12                              # Abbreviation Code
	.byte	38                              # DW_TAG_const_type
	.byte	0                               # DW_CHILDREN_no
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	0                               # EOM(3)
	.section	.debug_info,"dr"
Lsection_info:
Lcu_begin0:
	.long	Ldebug_info_end0-Ldebug_info_start0 # Length of Unit
Ldebug_info_start0:
	.short	5                               # DWARF version number
	.byte	1                               # DWARF Unit Type
	.byte	4                               # Address Size (in bytes)
	.secrel32	Lsection_abbrev         # Offset Into Abbrev. Section
	.byte	1                               # Abbrev [1] 0xc:0xa9 DW_TAG_compile_unit
	.byte	0                               # DW_AT_producer
	.short	29                              # DW_AT_language
	.byte	1                               # DW_AT_name
	.secrel32	Lstr_offsets_base0      # DW_AT_str_offsets_base
	.secrel32	Lline_table_start0      # DW_AT_stmt_list
	.byte	2                               # DW_AT_comp_dir
	.byte	0                               # DW_AT_low_pc
	.long	Lfunc_end1-Lfunc_begin0         # DW_AT_high_pc
	.secrel32	Laddr_table_base0       # DW_AT_addr_base
	.secrel32	Lrnglists_table_base0   # DW_AT_rnglists_base
	.secrel32	Lloclists_table_base0   # DW_AT_loclists_base
	.byte	2                               # Abbrev [2] 0x2b:0x11 DW_TAG_subprogram
	.byte	3                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	1                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.long	60                              # DW_AT_type
                                        # DW_AT_inline
	.byte	3                               # Abbrev [3] 0x33:0x8 DW_TAG_formal_parameter
	.byte	5                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	1                               # DW_AT_decl_line
	.long	60                              # DW_AT_type
	.byte	0                               # End Of Children Mark
	.byte	4                               # Abbrev [4] 0x3c:0x4 DW_TAG_base_type
	.byte	4                               # DW_AT_name
	.byte	5                               # DW_AT_encoding
	.byte	4                               # DW_AT_byte_size
	.byte	5                               # Abbrev [5] 0x40:0x4f DW_TAG_subprogram
	.byte	0                               # DW_AT_low_pc
	.long	Lfunc_end0-Lfunc_begin0         # DW_AT_high_pc
	.byte	1                               # DW_AT_frame_base
	.byte	84
                                        # DW_AT_call_all_calls
	.byte	6                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.long	60                              # DW_AT_type
                                        # DW_AT_external
	.byte	6                               # Abbrev [6] 0x4f:0xb DW_TAG_formal_parameter
	.byte	2                               # DW_AT_location
	.byte	145
	.byte	24
	.byte	8                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
	.long	170                             # DW_AT_type
	.byte	6                               # Abbrev [6] 0x5a:0xb DW_TAG_formal_parameter
	.byte	2                               # DW_AT_location
	.byte	145
	.byte	28
	.byte	9                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
	.long	60                              # DW_AT_type
	.byte	7                               # Abbrev [7] 0x65:0x9 DW_TAG_variable
	.byte	1                               # DW_AT_location
	.byte	11                              # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	3                               # DW_AT_decl_line
	.long	60                              # DW_AT_type
	.byte	8                               # Abbrev [8] 0x6e:0x20 DW_TAG_lexical_block
	.byte	1                               # DW_AT_low_pc
	.long	Ltmp26-Ltmp1                    # DW_AT_high_pc
	.byte	7                               # Abbrev [7] 0x74:0x9 DW_TAG_variable
	.byte	0                               # DW_AT_location
	.byte	10                              # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	4                               # DW_AT_decl_line
	.long	60                              # DW_AT_type
	.byte	9                               # Abbrev [9] 0x7d:0x10 DW_TAG_inlined_subroutine
	.long	43                              # DW_AT_abstract_origin
	.byte	0                               # DW_AT_ranges
	.byte	0                               # DW_AT_call_file
	.byte	5                               # DW_AT_call_line
	.byte	14                              # DW_AT_call_column
	.byte	10                              # Abbrev [10] 0x86:0x6 DW_TAG_formal_parameter
	.byte	2                               # DW_AT_location
	.long	51                              # DW_AT_abstract_origin
	.byte	0                               # End Of Children Mark
	.byte	0                               # End Of Children Mark
	.byte	0                               # End Of Children Mark
	.byte	5                               # Abbrev [5] 0x8f:0x1b DW_TAG_subprogram
	.byte	2                               # DW_AT_low_pc
	.long	Lfunc_end1-Lfunc_begin1         # DW_AT_high_pc
	.byte	1                               # DW_AT_frame_base
	.byte	84
                                        # DW_AT_call_all_calls
	.byte	7                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	8                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.long	60                              # DW_AT_type
                                        # DW_AT_external
	.byte	6                               # Abbrev [6] 0x9e:0xb DW_TAG_formal_parameter
	.byte	2                               # DW_AT_location
	.byte	145
	.byte	4
	.byte	5                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	8                               # DW_AT_decl_line
	.long	60                              # DW_AT_type
	.byte	0                               # End Of Children Mark
	.byte	11                              # Abbrev [11] 0xaa:0x5 DW_TAG_pointer_type
	.long	175                             # DW_AT_type
	.byte	12                              # Abbrev [12] 0xaf:0x5 DW_TAG_const_type
	.long	60                              # DW_AT_type
	.byte	0                               # End Of Children Mark
Ldebug_info_end0:
	.section	.debug_rnglists,"dr"
Ldebug_rnglists:
	.long	Ldebug_list_header_end1-Ldebug_list_header_start1 # Length
Ldebug_list_header_start1:
	.short	5                               # Version
	.byte	4                               # Address size
	.byte	0                               # Segment selector size
	.long	1                               # Offset entry count
Lrnglists_table_base0:
	.long	Ldebug_ranges0-Lrnglists_table_base0
Ldebug_ranges0:
	.byte	4                               # DW_RLE_offset_pair
	.uleb128 Ltmp9-Lfunc_begin0             #   starting offset
	.uleb128 Ltmp10-Lfunc_begin0            #   ending offset
	.byte	4                               # DW_RLE_offset_pair
	.uleb128 Ltmp11-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp12-Lfunc_begin0            #   ending offset
	.byte	4                               # DW_RLE_offset_pair
	.uleb128 Ltmp13-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp14-Lfunc_begin0            #   ending offset
	.byte	4                               # DW_RLE_offset_pair
	.uleb128 Ltmp16-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp17-Lfunc_begin0            #   ending offset
	.byte	4                               # DW_RLE_offset_pair
	.uleb128 Ltmp23-Lfunc_begin0            #   starting offset
	.uleb128 Ltmp24-Lfunc_begin0            #   ending offset
	.byte	0                               # DW_RLE_end_of_list
Ldebug_list_header_end1:
	.section	.debug_str_offsets,"dr"
Lsection_str_off:
	.long	52                              # Length of String Offsets Set
	.short	5
	.short	0
Lstr_offsets_base0:
	.section	.debug_str,"dr"
Linfo_string:
Linfo_string0:
	.asciz	"Ubuntu clang version 18.1.3 (1ubuntu1)" # string offset=0
Linfo_string1:
	.asciz	"dir with space/ex.c"           # string offset=39
Linfo_string2:
	.asciz	"/work/clangfx" # string offset=59
Linfo_string3:
	.asciz	"sq"                            # string offset=107
Linfo_string4:
	.asciz	"int"                           # string offset=110
Linfo_string5:
	.asciz	"x"                             # string offset=114
Linfo_string6:
	.asciz	"sum"                           # string offset=116
Linfo_string7:
	.asciz	"twice"                         # string offset=120
Linfo_string8:
	.asciz	"v"                             # string offset=126
Linfo_string9:
	.asciz	"n"                             # string offset=128
Linfo_string10:
	.asciz	"i"                             # string offset=130
Linfo_string11:
	.asciz	"t"                             # string offset=132
	.section	.debug_str_offsets,"dr"
	.secrel32	Linfo_string0
	.secrel32	Linfo_string1
	.secrel32	Linfo_string2
	.secrel32	Linfo_string3
	.secrel32	Linfo_string4
	.secrel32	Linfo_string5
	.secrel32	Linfo_string6
	.secrel32	Linfo_string7
	.secrel32	Linfo_string8
	.secrel32	Linfo_string9
	.secrel32	Linfo_string10
	.secrel32	Linfo_string11
	.section	.debug_addr,"dr"
Laddr_sec:
	.long	Ldebug_addr_end0-Ldebug_addr_start0 # Length of contribution
Ldebug_addr_start0:
	.short	5                               # DWARF version number
	.byte	4                               # Address size
	.byte	0                               # Segment selector size
Laddr_table_base0:
	.long	Lfunc_begin0
	.long	Ltmp1
	.long	Lfunc_begin1
Ldebug_addr_end0:
	.addrsig
	.section	.debug_line,"dr"
Lsection_line:
Lline_table_start0:
