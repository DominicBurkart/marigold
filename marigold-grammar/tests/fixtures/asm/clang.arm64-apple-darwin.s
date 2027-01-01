	.section	__TEXT,__text,regular,pure_instructions
	.build_version macos, 11, 0
	.globl	_sum                            ; -- Begin function sum
	.p2align	2
_sum:                                   ; @sum
Lfunc_begin0:
	.file	0 "/work/clangfx" "dir with space/ex.c" md5 0xe7d4b30d358aa7fe8c681e30ffef9cc2
	.cfi_sections .debug_frame
	.cfi_startproc
; %bb.0:
	;DEBUG_VALUE: sum:v <- $x0
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:t <- 0
	;DEBUG_VALUE: i <- 0
	.loc	0 4 5 prologue_end              ; dir with space/ex.c:4:5
	cmp	w1, #1
	b.lt	LBB0_3
Ltmp0:
; %bb.1:
	;DEBUG_VALUE: i <- 0
	;DEBUG_VALUE: sum:t <- 0
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	.loc	0 4 23 is_stmt 0                ; dir with space/ex.c:4:23
	mov	w9, w1
Ltmp1:
	.loc	0 4 5                           ; dir with space/ex.c:4:5
	cmp	w1, #16
	b.hs	LBB0_4
Ltmp2:
; %bb.2:
	;DEBUG_VALUE: i <- 0
	;DEBUG_VALUE: sum:t <- 0
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	.loc	0 0 5                           ; dir with space/ex.c:0:5
	mov	x10, #0                         ; =0x0
	mov	w8, #0                          ; =0x0
	b	LBB0_7
Ltmp3:
LBB0_3:
	;DEBUG_VALUE: sum:t <- 0
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	mov	w8, #0                          ; =0x0
	.loc	0 6 5 is_stmt 1                 ; dir with space/ex.c:6:5
	mov	x0, x8
Ltmp4:
	;DEBUG_VALUE: sum:v <- [DW_OP_LLVM_entry_value 1] $x0
	ret
Ltmp5:
LBB0_4:
	;DEBUG_VALUE: i <- 0
	;DEBUG_VALUE: sum:t <- 0
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	.loc	0 4 5                           ; dir with space/ex.c:4:5
	and	x10, x9, #0x7ffffff0
	add	x8, x0, #32
	movi.2d	v0, #0000000000000000
	mov	x11, x10
	movi.2d	v1, #0000000000000000
	movi.2d	v2, #0000000000000000
	movi.2d	v3, #0000000000000000
Ltmp6:
LBB0_5:                                 ; =>This Inner Loop Header: Depth=1
	;DEBUG_VALUE: i <- 0
	;DEBUG_VALUE: sum:t <- 0
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	.loc	0 5 17                          ; dir with space/ex.c:5:17
	ldp	q4, q5, [x8, #-32]
	ldp	q6, q7, [x8], #64
	.loc	0 5 11 is_stmt 0                ; dir with space/ex.c:5:11
	mla.4s	v0, v4, v4
	mla.4s	v1, v5, v5
	mla.4s	v2, v6, v6
	mla.4s	v3, v7, v7
	.loc	0 4 29 is_stmt 1                ; dir with space/ex.c:4:29
	subs	x11, x11, #16
	b.ne	LBB0_5
Ltmp7:
; %bb.6:
	;DEBUG_VALUE: i <- 0
	;DEBUG_VALUE: sum:t <- 0
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	.loc	0 4 5 is_stmt 0                 ; dir with space/ex.c:4:5
	add.4s	v0, v1, v0
	add.4s	v1, v3, v2
	add.4s	v0, v1, v0
	addv.4s	s0, v0
	fmov	w8, s0
	cmp	x10, x9
	b.eq	LBB0_9
Ltmp8:
LBB0_7:
	;DEBUG_VALUE: i <- 0
	;DEBUG_VALUE: sum:t <- 0
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	add	x11, x0, x10, lsl #2
	sub	x9, x9, x10
Ltmp9:
LBB0_8:                                 ; =>This Inner Loop Header: Depth=1
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	;DEBUG_VALUE: sum:t <- $w8
	;DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_consts 4, DW_OP_LLVM_arg 0, DW_OP_mul, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_minus, DW_OP_consts 4, DW_OP_div, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_stack_value] undef
	.loc	0 5 17 is_stmt 1                ; dir with space/ex.c:5:17
	ldr	w10, [x11], #4
Ltmp10:
	;DEBUG_VALUE: sq:x <- $w10
	.loc	0 5 11 is_stmt 0                ; dir with space/ex.c:5:11
	madd	w8, w10, w10, w8
Ltmp11:
	;DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_consts 4, DW_OP_LLVM_arg 0, DW_OP_mul, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_minus, DW_OP_consts 4, DW_OP_div, DW_OP_consts 1, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_plus, DW_OP_stack_value] undef
	;DEBUG_VALUE: sum:t <- $w8
	.loc	0 4 23 is_stmt 1                ; dir with space/ex.c:4:23
	subs	x9, x9, #1
Ltmp12:
	.loc	0 4 5 is_stmt 0                 ; dir with space/ex.c:4:5
	b.ne	LBB0_8
Ltmp13:
LBB0_9:
	;DEBUG_VALUE: sum:n <- $w1
	;DEBUG_VALUE: sum:v <- $x0
	.loc	0 6 5 is_stmt 1                 ; dir with space/ex.c:6:5
	mov	x0, x8
Ltmp14:
	;DEBUG_VALUE: sum:v <- [DW_OP_LLVM_entry_value 1] $x0
	ret
Ltmp15:
Lfunc_end0:
	.cfi_endproc
                                        ; -- End function
	.globl	_twice                          ; -- Begin function twice
	.p2align	2
_twice:                                 ; @twice
Lfunc_begin1:
	.loc	0 8 0                           ; dir with space/ex.c:8:0
	.cfi_startproc
; %bb.0:
	;DEBUG_VALUE: twice:x <- $w0
	mul	w8, w0, w0
Ltmp16:
	.loc	0 8 38 prologue_end             ; dir with space/ex.c:8:38
	lsl	w0, w8, #1
Ltmp17:
	;DEBUG_VALUE: twice:x <- [DW_OP_LLVM_entry_value 1] $w0
	.loc	0 8 20 is_stmt 0                ; dir with space/ex.c:8:20
	ret
Ltmp18:
Lfunc_end1:
	.cfi_endproc
                                        ; -- End function
	.section	__DWARF,__debug_loclists,regular,debug
Lsection_debug_loc0:
.set Lset0, Ldebug_list_header_end0-Ldebug_list_header_start0 ; Length
	.long	Lset0
Ldebug_list_header_start0:
	.short	5                               ; Version
	.byte	8                               ; Address size
	.byte	0                               ; Segment selector size
	.long	4                               ; Offset entry count
Lloclists_table_base0:
.set Lset1, Ldebug_loc0-Lloclists_table_base0
	.long	Lset1
.set Lset2, Ldebug_loc1-Lloclists_table_base0
	.long	Lset2
.set Lset3, Ldebug_loc2-Lloclists_table_base0
	.long	Lset3
.set Lset4, Ldebug_loc3-Lloclists_table_base0
	.long	Lset4
Ldebug_loc0:
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Lfunc_begin0-Lfunc_begin0      ;   starting offset
	.uleb128 Ltmp4-Lfunc_begin0             ;   ending offset
	.byte	1                               ; Loc expr size
	.byte	80                              ; DW_OP_reg0
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Ltmp4-Lfunc_begin0             ;   starting offset
	.uleb128 Ltmp5-Lfunc_begin0             ;   ending offset
	.byte	4                               ; Loc expr size
	.byte	163                             ; DW_OP_entry_value
	.byte	1                               ; 1
	.byte	80                              ; DW_OP_reg0
	.byte	159                             ; DW_OP_stack_value
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Ltmp5-Lfunc_begin0             ;   starting offset
	.uleb128 Ltmp14-Lfunc_begin0            ;   ending offset
	.byte	1                               ; Loc expr size
	.byte	80                              ; DW_OP_reg0
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Ltmp14-Lfunc_begin0            ;   starting offset
	.uleb128 Lfunc_end0-Lfunc_begin0        ;   ending offset
	.byte	4                               ; Loc expr size
	.byte	163                             ; DW_OP_entry_value
	.byte	1                               ; 1
	.byte	80                              ; DW_OP_reg0
	.byte	159                             ; DW_OP_stack_value
	.byte	0                               ; DW_LLE_end_of_list
Ldebug_loc1:
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Lfunc_begin0-Lfunc_begin0      ;   starting offset
	.uleb128 Ltmp9-Lfunc_begin0             ;   ending offset
	.byte	3                               ; Loc expr size
	.byte	17                              ; DW_OP_consts
	.byte	0                               ; 0
	.byte	159                             ; DW_OP_stack_value
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Ltmp9-Lfunc_begin0             ;   starting offset
	.uleb128 Ltmp13-Lfunc_begin0            ;   ending offset
	.byte	1                               ; Loc expr size
	.byte	88                              ; DW_OP_reg8
	.byte	0                               ; DW_LLE_end_of_list
Ldebug_loc2:
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Lfunc_begin0-Lfunc_begin0      ;   starting offset
	.uleb128 Ltmp2-Lfunc_begin0             ;   ending offset
	.byte	3                               ; Loc expr size
	.byte	17                              ; DW_OP_consts
	.byte	0                               ; 0
	.byte	159                             ; DW_OP_stack_value
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Ltmp5-Lfunc_begin0             ;   starting offset
	.uleb128 Ltmp9-Lfunc_begin0             ;   ending offset
	.byte	3                               ; Loc expr size
	.byte	17                              ; DW_OP_consts
	.byte	0                               ; 0
	.byte	159                             ; DW_OP_stack_value
	.byte	0                               ; DW_LLE_end_of_list
Ldebug_loc3:
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Lfunc_begin1-Lfunc_begin0      ;   starting offset
	.uleb128 Ltmp17-Lfunc_begin0            ;   ending offset
	.byte	1                               ; Loc expr size
	.byte	80                              ; DW_OP_reg0
	.byte	4                               ; DW_LLE_offset_pair
	.uleb128 Ltmp17-Lfunc_begin0            ;   starting offset
	.uleb128 Lfunc_end1-Lfunc_begin0        ;   ending offset
	.byte	4                               ; Loc expr size
	.byte	163                             ; DW_OP_entry_value
	.byte	1                               ; 1
	.byte	80                              ; DW_OP_reg0
	.byte	159                             ; DW_OP_stack_value
	.byte	0                               ; DW_LLE_end_of_list
Ldebug_list_header_end0:
	.section	__DWARF,__debug_abbrev,regular,debug
Lsection_abbrev:
	.byte	1                               ; Abbreviation Code
	.byte	17                              ; DW_TAG_compile_unit
	.byte	1                               ; DW_CHILDREN_yes
	.byte	37                              ; DW_AT_producer
	.byte	37                              ; DW_FORM_strx1
	.byte	19                              ; DW_AT_language
	.byte	5                               ; DW_FORM_data2
	.byte	3                               ; DW_AT_name
	.byte	37                              ; DW_FORM_strx1
	.ascii	"\202|"                         ; DW_AT_LLVM_sysroot
	.byte	37                              ; DW_FORM_strx1
	.byte	114                             ; DW_AT_str_offsets_base
	.byte	23                              ; DW_FORM_sec_offset
	.byte	16                              ; DW_AT_stmt_list
	.byte	23                              ; DW_FORM_sec_offset
	.byte	27                              ; DW_AT_comp_dir
	.byte	37                              ; DW_FORM_strx1
	.ascii	"\341\177"                      ; DW_AT_APPLE_optimized
	.byte	25                              ; DW_FORM_flag_present
	.byte	17                              ; DW_AT_low_pc
	.byte	27                              ; DW_FORM_addrx
	.byte	18                              ; DW_AT_high_pc
	.byte	6                               ; DW_FORM_data4
	.byte	115                             ; DW_AT_addr_base
	.byte	23                              ; DW_FORM_sec_offset
	.byte	116                             ; DW_AT_rnglists_base
	.byte	23                              ; DW_FORM_sec_offset
	.ascii	"\214\001"                      ; DW_AT_loclists_base
	.byte	23                              ; DW_FORM_sec_offset
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	2                               ; Abbreviation Code
	.byte	46                              ; DW_TAG_subprogram
	.byte	1                               ; DW_CHILDREN_yes
	.byte	17                              ; DW_AT_low_pc
	.byte	27                              ; DW_FORM_addrx
	.byte	18                              ; DW_AT_high_pc
	.byte	6                               ; DW_FORM_data4
	.ascii	"\347\177"                      ; DW_AT_APPLE_omit_frame_ptr
	.byte	25                              ; DW_FORM_flag_present
	.byte	64                              ; DW_AT_frame_base
	.byte	24                              ; DW_FORM_exprloc
	.byte	122                             ; DW_AT_call_all_calls
	.byte	25                              ; DW_FORM_flag_present
	.byte	3                               ; DW_AT_name
	.byte	37                              ; DW_FORM_strx1
	.byte	58                              ; DW_AT_decl_file
	.byte	11                              ; DW_FORM_data1
	.byte	59                              ; DW_AT_decl_line
	.byte	11                              ; DW_FORM_data1
	.byte	39                              ; DW_AT_prototyped
	.byte	25                              ; DW_FORM_flag_present
	.byte	73                              ; DW_AT_type
	.byte	19                              ; DW_FORM_ref4
	.byte	63                              ; DW_AT_external
	.byte	25                              ; DW_FORM_flag_present
	.ascii	"\341\177"                      ; DW_AT_APPLE_optimized
	.byte	25                              ; DW_FORM_flag_present
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	3                               ; Abbreviation Code
	.byte	5                               ; DW_TAG_formal_parameter
	.byte	0                               ; DW_CHILDREN_no
	.byte	2                               ; DW_AT_location
	.byte	34                              ; DW_FORM_loclistx
	.byte	3                               ; DW_AT_name
	.byte	37                              ; DW_FORM_strx1
	.byte	58                              ; DW_AT_decl_file
	.byte	11                              ; DW_FORM_data1
	.byte	59                              ; DW_AT_decl_line
	.byte	11                              ; DW_FORM_data1
	.byte	73                              ; DW_AT_type
	.byte	19                              ; DW_FORM_ref4
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	4                               ; Abbreviation Code
	.byte	5                               ; DW_TAG_formal_parameter
	.byte	0                               ; DW_CHILDREN_no
	.byte	2                               ; DW_AT_location
	.byte	24                              ; DW_FORM_exprloc
	.byte	3                               ; DW_AT_name
	.byte	37                              ; DW_FORM_strx1
	.byte	58                              ; DW_AT_decl_file
	.byte	11                              ; DW_FORM_data1
	.byte	59                              ; DW_AT_decl_line
	.byte	11                              ; DW_FORM_data1
	.byte	73                              ; DW_AT_type
	.byte	19                              ; DW_FORM_ref4
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	5                               ; Abbreviation Code
	.byte	52                              ; DW_TAG_variable
	.byte	0                               ; DW_CHILDREN_no
	.byte	2                               ; DW_AT_location
	.byte	34                              ; DW_FORM_loclistx
	.byte	3                               ; DW_AT_name
	.byte	37                              ; DW_FORM_strx1
	.byte	58                              ; DW_AT_decl_file
	.byte	11                              ; DW_FORM_data1
	.byte	59                              ; DW_AT_decl_line
	.byte	11                              ; DW_FORM_data1
	.byte	73                              ; DW_AT_type
	.byte	19                              ; DW_FORM_ref4
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	6                               ; Abbreviation Code
	.byte	11                              ; DW_TAG_lexical_block
	.byte	1                               ; DW_CHILDREN_yes
	.byte	85                              ; DW_AT_ranges
	.byte	35                              ; DW_FORM_rnglistx
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	7                               ; Abbreviation Code
	.byte	36                              ; DW_TAG_base_type
	.byte	0                               ; DW_CHILDREN_no
	.byte	3                               ; DW_AT_name
	.byte	37                              ; DW_FORM_strx1
	.byte	62                              ; DW_AT_encoding
	.byte	11                              ; DW_FORM_data1
	.byte	11                              ; DW_AT_byte_size
	.byte	11                              ; DW_FORM_data1
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	8                               ; Abbreviation Code
	.byte	15                              ; DW_TAG_pointer_type
	.byte	0                               ; DW_CHILDREN_no
	.byte	73                              ; DW_AT_type
	.byte	19                              ; DW_FORM_ref4
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	9                               ; Abbreviation Code
	.byte	38                              ; DW_TAG_const_type
	.byte	0                               ; DW_CHILDREN_no
	.byte	73                              ; DW_AT_type
	.byte	19                              ; DW_FORM_ref4
	.byte	0                               ; EOM(1)
	.byte	0                               ; EOM(2)
	.byte	0                               ; EOM(3)
	.section	__DWARF,__debug_info,regular,debug
Lsection_info:
Lcu_begin0:
.set Lset5, Ldebug_info_end0-Ldebug_info_start0 ; Length of Unit
	.long	Lset5
Ldebug_info_start0:
	.short	5                               ; DWARF version number
	.byte	1                               ; DWARF Unit Type
	.byte	8                               ; Address Size (in bytes)
.set Lset6, Lsection_abbrev-Lsection_abbrev ; Offset Into Abbrev. Section
	.long	Lset6
	.byte	1                               ; Abbrev [1] 0xc:0x80 DW_TAG_compile_unit
	.byte	0                               ; DW_AT_producer
	.short	29                              ; DW_AT_language
	.byte	1                               ; DW_AT_name
	.byte	2                               ; DW_AT_LLVM_sysroot
.set Lset7, Lstr_offsets_base0-Lsection_str_off ; DW_AT_str_offsets_base
	.long	Lset7
.set Lset8, Lline_table_start0-Lsection_line ; DW_AT_stmt_list
	.long	Lset8
	.byte	3                               ; DW_AT_comp_dir
                                        ; DW_AT_APPLE_optimized
	.byte	0                               ; DW_AT_low_pc
.set Lset9, Lfunc_end1-Lfunc_begin0     ; DW_AT_high_pc
	.long	Lset9
.set Lset10, Laddr_table_base0-Lsection_info0 ; DW_AT_addr_base
	.long	Lset10
.set Lset11, Lrnglists_table_base0-Ldebug_range0 ; DW_AT_rnglists_base
	.long	Lset11
.set Lset12, Lloclists_table_base0-Lsection_debug_loc0 ; DW_AT_loclists_base
	.long	Lset12
	.byte	2                               ; Abbrev [2] 0x2c:0x38 DW_TAG_subprogram
	.byte	0                               ; DW_AT_low_pc
.set Lset13, Lfunc_end0-Lfunc_begin0    ; DW_AT_high_pc
	.long	Lset13
                                        ; DW_AT_APPLE_omit_frame_ptr
	.byte	1                               ; DW_AT_frame_base
	.byte	111
                                        ; DW_AT_call_all_calls
	.byte	4                               ; DW_AT_name
	.byte	0                               ; DW_AT_decl_file
	.byte	2                               ; DW_AT_decl_line
                                        ; DW_AT_prototyped
	.long	125                             ; DW_AT_type
                                        ; DW_AT_external
                                        ; DW_AT_APPLE_optimized
	.byte	3                               ; Abbrev [3] 0x3b:0x9 DW_TAG_formal_parameter
	.byte	0                               ; DW_AT_location
	.byte	7                               ; DW_AT_name
	.byte	0                               ; DW_AT_decl_file
	.byte	2                               ; DW_AT_decl_line
	.long	129                             ; DW_AT_type
	.byte	4                               ; Abbrev [4] 0x44:0xa DW_TAG_formal_parameter
	.byte	1                               ; DW_AT_location
	.byte	81
	.byte	8                               ; DW_AT_name
	.byte	0                               ; DW_AT_decl_file
	.byte	2                               ; DW_AT_decl_line
	.long	125                             ; DW_AT_type
	.byte	5                               ; Abbrev [5] 0x4e:0x9 DW_TAG_variable
	.byte	1                               ; DW_AT_location
	.byte	9                               ; DW_AT_name
	.byte	0                               ; DW_AT_decl_file
	.byte	3                               ; DW_AT_decl_line
	.long	125                             ; DW_AT_type
	.byte	6                               ; Abbrev [6] 0x57:0xc DW_TAG_lexical_block
	.byte	0                               ; DW_AT_ranges
	.byte	5                               ; Abbrev [5] 0x59:0x9 DW_TAG_variable
	.byte	2                               ; DW_AT_location
	.byte	10                              ; DW_AT_name
	.byte	0                               ; DW_AT_decl_file
	.byte	4                               ; DW_AT_decl_line
	.long	125                             ; DW_AT_type
	.byte	0                               ; End Of Children Mark
	.byte	0                               ; End Of Children Mark
	.byte	2                               ; Abbrev [2] 0x64:0x19 DW_TAG_subprogram
	.byte	1                               ; DW_AT_low_pc
.set Lset14, Lfunc_end1-Lfunc_begin1    ; DW_AT_high_pc
	.long	Lset14
                                        ; DW_AT_APPLE_omit_frame_ptr
	.byte	1                               ; DW_AT_frame_base
	.byte	111
                                        ; DW_AT_call_all_calls
	.byte	6                               ; DW_AT_name
	.byte	0                               ; DW_AT_decl_file
	.byte	8                               ; DW_AT_decl_line
                                        ; DW_AT_prototyped
	.long	125                             ; DW_AT_type
                                        ; DW_AT_external
                                        ; DW_AT_APPLE_optimized
	.byte	3                               ; Abbrev [3] 0x73:0x9 DW_TAG_formal_parameter
	.byte	3                               ; DW_AT_location
	.byte	11                              ; DW_AT_name
	.byte	0                               ; DW_AT_decl_file
	.byte	8                               ; DW_AT_decl_line
	.long	125                             ; DW_AT_type
	.byte	0                               ; End Of Children Mark
	.byte	7                               ; Abbrev [7] 0x7d:0x4 DW_TAG_base_type
	.byte	5                               ; DW_AT_name
	.byte	5                               ; DW_AT_encoding
	.byte	4                               ; DW_AT_byte_size
	.byte	8                               ; Abbrev [8] 0x81:0x5 DW_TAG_pointer_type
	.long	134                             ; DW_AT_type
	.byte	9                               ; Abbrev [9] 0x86:0x5 DW_TAG_const_type
	.long	125                             ; DW_AT_type
	.byte	0                               ; End Of Children Mark
Ldebug_info_end0:
	.section	__DWARF,__debug_rnglists,regular,debug
Ldebug_range0:
.set Lset15, Ldebug_list_header_end1-Ldebug_list_header_start1 ; Length
	.long	Lset15
Ldebug_list_header_start1:
	.short	5                               ; Version
	.byte	8                               ; Address size
	.byte	0                               ; Segment selector size
	.long	1                               ; Offset entry count
Lrnglists_table_base0:
.set Lset16, Ldebug_ranges0-Lrnglists_table_base0
	.long	Lset16
Ldebug_ranges0:
	.byte	4                               ; DW_RLE_offset_pair
	.uleb128 Lfunc_begin0-Lfunc_begin0      ;   starting offset
	.uleb128 Ltmp2-Lfunc_begin0             ;   ending offset
	.byte	4                               ; DW_RLE_offset_pair
	.uleb128 Ltmp5-Lfunc_begin0             ;   starting offset
	.uleb128 Ltmp13-Lfunc_begin0            ;   ending offset
	.byte	0                               ; DW_RLE_end_of_list
Ldebug_list_header_end1:
	.section	__DWARF,__debug_str_offs,regular,debug
Lsection_str_off:
	.long	52                              ; Length of String Offsets Set
	.short	5
	.short	0
Lstr_offsets_base0:
	.section	__DWARF,__debug_str,regular,debug
Linfo_string:
	.asciz	"Ubuntu clang version 18.1.3 (1ubuntu1)" ; string offset=0
	.asciz	"dir with space/ex.c"           ; string offset=39
	.asciz	"/"                             ; string offset=59
	.asciz	"/work/clangfx" ; string offset=61
	.asciz	"sum"                           ; string offset=109
	.asciz	"twice"                         ; string offset=113
	.asciz	"int"                           ; string offset=119
	.asciz	"v"                             ; string offset=123
	.asciz	"n"                             ; string offset=125
	.asciz	"t"                             ; string offset=127
	.asciz	"i"                             ; string offset=129
	.asciz	"x"                             ; string offset=131
	.section	__DWARF,__debug_str_offs,regular,debug
	.long	0
	.long	39
	.long	59
	.long	61
	.long	109
	.long	119
	.long	113
	.long	123
	.long	125
	.long	127
	.long	129
	.long	131
	.section	__DWARF,__debug_addr,regular,debug
Lsection_info0:
.set Lset17, Ldebug_addr_end0-Ldebug_addr_start0 ; Length of contribution
	.long	Lset17
Ldebug_addr_start0:
	.short	5                               ; DWARF version number
	.byte	8                               ; Address size
	.byte	0                               ; Segment selector size
Laddr_table_base0:
	.quad	Lfunc_begin0
	.quad	Lfunc_begin1
Ldebug_addr_end0:
	.section	__DWARF,__debug_names,regular,debug
Ldebug_names_begin:
.set Lset18, Lnames_end0-Lnames_start0  ; Header: unit length
	.long	Lset18
Lnames_start0:
	.short	5                               ; Header: version
	.short	0                               ; Header: padding
	.long	1                               ; Header: compilation unit count
	.long	0                               ; Header: local type unit count
	.long	0                               ; Header: foreign type unit count
	.long	3                               ; Header: bucket count
	.long	3                               ; Header: name count
.set Lset19, Lnames_abbrev_end0-Lnames_abbrev_start0 ; Header: abbreviation table size
	.long	Lset19
	.long	8                               ; Header: augmentation string size
	.ascii	"LLVM0700"                      ; Header: augmentation string
.set Lset20, Lcu_begin0-Lsection_info   ; Compilation unit 0
	.long	Lset20
	.long	0                               ; Bucket 0
	.long	1                               ; Bucket 1
	.long	3                               ; Bucket 2
	.long	193506202                       ; Hash in Bucket 1
	.long	276113281                       ; Hash in Bucket 1
	.long	193495088                       ; Hash in Bucket 2
	.long	109                             ; String in Bucket 1: sum
	.long	113                             ; String in Bucket 1: twice
	.long	119                             ; String in Bucket 2: int
.set Lset21, Lnames0-Lnames_entries0    ; Offset in Bucket 1
	.long	Lset21
.set Lset22, Lnames1-Lnames_entries0    ; Offset in Bucket 1
	.long	Lset22
.set Lset23, Lnames2-Lnames_entries0    ; Offset in Bucket 2
	.long	Lset23
Lnames_abbrev_start0:
	.ascii	"\230."                         ; Abbrev code
	.byte	46                              ; DW_TAG_subprogram
	.byte	3                               ; DW_IDX_die_offset
	.byte	19                              ; DW_FORM_ref4
	.byte	4                               ; DW_IDX_parent
	.byte	25                              ; DW_FORM_flag_present
	.byte	0                               ; End of abbrev
	.byte	0                               ; End of abbrev
	.ascii	"\230$"                         ; Abbrev code
	.byte	36                              ; DW_TAG_base_type
	.byte	3                               ; DW_IDX_die_offset
	.byte	19                              ; DW_FORM_ref4
	.byte	4                               ; DW_IDX_parent
	.byte	25                              ; DW_FORM_flag_present
	.byte	0                               ; End of abbrev
	.byte	0                               ; End of abbrev
	.byte	0                               ; End of abbrev list
Lnames_abbrev_end0:
Lnames_entries0:
Lnames0:
L2:
	.ascii	"\230."                         ; Abbreviation code
	.long	44                              ; DW_IDX_die_offset
	.byte	0                               ; DW_IDX_parent
                                        ; End of list: sum
Lnames1:
L0:
	.ascii	"\230."                         ; Abbreviation code
	.long	100                             ; DW_IDX_die_offset
	.byte	0                               ; DW_IDX_parent
                                        ; End of list: twice
Lnames2:
L1:
	.ascii	"\230$"                         ; Abbreviation code
	.long	125                             ; DW_IDX_die_offset
	.byte	0                               ; DW_IDX_parent
                                        ; End of list: int
	.p2align	2, 0x0
Lnames_end0:
.subsections_via_symbols
	.section	__DWARF,__debug_line,regular,debug
Lsection_line:
Lline_table_start0:
