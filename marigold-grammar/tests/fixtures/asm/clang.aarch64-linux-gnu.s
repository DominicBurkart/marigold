	.text
	.file	"ex.c"
	.globl	sum                             // -- Begin function sum
	.p2align	2
	.type	sum,@function
sum:                                    // @sum
.Lfunc_begin0:
	.file	0 "/work/clangfx" "dir with space/ex.c" md5 0xe7d4b30d358aa7fe8c681e30ffef9cc2
	.cfi_sections .debug_frame
	.cfi_startproc
// %bb.0:
	//DEBUG_VALUE: sum:v <- $x0
	//DEBUG_VALUE: sum:n <- $w1
	.loc	0 4 5 prologue_end              // dir with space/ex.c:4:5
	cmp	w1, #1
.Ltmp0:
	//DEBUG_VALUE: i <- 0
	//DEBUG_VALUE: sum:t <- 0
	b.lt	.LBB0_3
.Ltmp1:
// %bb.1:
	//DEBUG_VALUE: sum:t <- 0
	//DEBUG_VALUE: i <- 0
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	cmp	w1, #8
.Ltmp2:
	.loc	0 4 23 is_stmt 0                // dir with space/ex.c:4:23
	mov	w9, w1
.Ltmp3:
	.loc	0 4 5                           // dir with space/ex.c:4:5
	b.hs	.LBB0_4
.Ltmp4:
// %bb.2:
	//DEBUG_VALUE: sum:t <- 0
	//DEBUG_VALUE: i <- 0
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	.loc	0 0 5                           // dir with space/ex.c:0:5
	mov	x10, xzr
	mov	w8, wzr
	b	.LBB0_7
.Ltmp5:
.LBB0_3:
	//DEBUG_VALUE: sum:t <- 0
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	mov	w8, wzr
	.loc	0 6 5 is_stmt 1                 // dir with space/ex.c:6:5
	mov	w0, w8
.Ltmp6:
	//DEBUG_VALUE: sum:v <- [DW_OP_LLVM_entry_value 1] $x0
	ret
.Ltmp7:
.LBB0_4:
	//DEBUG_VALUE: sum:t <- 0
	//DEBUG_VALUE: i <- 0
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	.loc	0 0 5 is_stmt 0                 // dir with space/ex.c:0:5
	movi	v0.2d, #0000000000000000
	movi	v1.2d, #0000000000000000
.Ltmp8:
	.loc	0 4 5 is_stmt 1                 // dir with space/ex.c:4:5
	and	x10, x9, #0x7ffffff8
	add	x8, x0, #16
	mov	x11, x10
.Ltmp9:
.LBB0_5:                                // =>This Inner Loop Header: Depth=1
	//DEBUG_VALUE: sum:t <- 0
	//DEBUG_VALUE: i <- 0
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	.loc	0 5 17                          // dir with space/ex.c:5:17
	ldp	q2, q3, [x8, #-16]
	.loc	0 4 29                          // dir with space/ex.c:4:29
	subs	x11, x11, #8
	add	x8, x8, #32
	.loc	0 5 11                          // dir with space/ex.c:5:11
	mla	v0.4s, v2.4s, v2.4s
	mla	v1.4s, v3.4s, v3.4s
	.loc	0 4 29                          // dir with space/ex.c:4:29
	b.ne	.LBB0_5
.Ltmp10:
// %bb.6:
	//DEBUG_VALUE: sum:t <- 0
	//DEBUG_VALUE: i <- 0
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	.loc	0 4 5 is_stmt 0                 // dir with space/ex.c:4:5
	add	v0.4s, v1.4s, v0.4s
	cmp	x10, x9
	addv	s0, v0.4s
	fmov	w8, s0
	b.eq	.LBB0_9
.Ltmp11:
.LBB0_7:
	//DEBUG_VALUE: sum:t <- 0
	//DEBUG_VALUE: i <- 0
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	add	x11, x0, x10, lsl #2
	sub	x9, x9, x10
.Ltmp12:
.LBB0_8:                                // =>This Inner Loop Header: Depth=1
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	//DEBUG_VALUE: sum:t <- $w8
	//DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_consts 4, DW_OP_LLVM_arg 0, DW_OP_mul, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_minus, DW_OP_consts 4, DW_OP_div, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_stack_value] undef
	.loc	0 5 17 is_stmt 1                // dir with space/ex.c:5:17
	ldr	w10, [x11], #4
.Ltmp13:
	//DEBUG_VALUE: sq:x <- $w10
	.loc	0 4 23                          // dir with space/ex.c:4:23
	subs	x9, x9, #1
	.loc	0 5 11                          // dir with space/ex.c:5:11
	madd	w8, w10, w10, w8
.Ltmp14:
	//DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_consts 4, DW_OP_LLVM_arg 0, DW_OP_mul, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_minus, DW_OP_consts 4, DW_OP_div, DW_OP_consts 1, DW_OP_LLVM_arg 0, DW_OP_plus, DW_OP_plus, DW_OP_stack_value] undef
	//DEBUG_VALUE: sum:t <- $w8
	.loc	0 4 5                           // dir with space/ex.c:4:5
	b.ne	.LBB0_8
.Ltmp15:
.LBB0_9:
	//DEBUG_VALUE: sum:n <- $w1
	//DEBUG_VALUE: sum:v <- $x0
	.loc	0 6 5                           // dir with space/ex.c:6:5
	mov	w0, w8
.Ltmp16:
	//DEBUG_VALUE: sum:v <- [DW_OP_LLVM_entry_value 1] $x0
	ret
.Ltmp17:
.Lfunc_end0:
	.size	sum, .Lfunc_end0-sum
	.cfi_endproc
                                        // -- End function
	.globl	twice                           // -- Begin function twice
	.p2align	2
	.type	twice,@function
twice:                                  // @twice
.Lfunc_begin1:
	.loc	0 8 0                           // dir with space/ex.c:8:0
	.cfi_startproc
// %bb.0:
	//DEBUG_VALUE: twice:x <- $w0
	mul	w8, w0, w0
.Ltmp18:
	.loc	0 8 38 prologue_end             // dir with space/ex.c:8:38
	lsl	w0, w8, #1
.Ltmp19:
	//DEBUG_VALUE: twice:x <- [DW_OP_LLVM_entry_value 1] $w0
	.loc	0 8 20 is_stmt 0                // dir with space/ex.c:8:20
	ret
.Ltmp20:
.Lfunc_end1:
	.size	twice, .Lfunc_end1-twice
	.cfi_endproc
                                        // -- End function
	.section	.debug_loclists,"",@progbits
	.word	.Ldebug_list_header_end0-.Ldebug_list_header_start0 // Length
.Ldebug_list_header_start0:
	.hword	5                               // Version
	.byte	8                               // Address size
	.byte	0                               // Segment selector size
	.word	4                               // Offset entry count
.Lloclists_table_base0:
	.word	.Ldebug_loc0-.Lloclists_table_base0
	.word	.Ldebug_loc1-.Lloclists_table_base0
	.word	.Ldebug_loc2-.Lloclists_table_base0
	.word	.Ldebug_loc3-.Lloclists_table_base0
.Ldebug_loc0:
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Lfunc_begin0-.Lfunc_begin0    //   starting offset
	.uleb128 .Ltmp6-.Lfunc_begin0           //   ending offset
	.byte	1                               // Loc expr size
	.byte	80                              // DW_OP_reg0
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Ltmp6-.Lfunc_begin0           //   starting offset
	.uleb128 .Ltmp7-.Lfunc_begin0           //   ending offset
	.byte	4                               // Loc expr size
	.byte	163                             // DW_OP_entry_value
	.byte	1                               // 1
	.byte	80                              // DW_OP_reg0
	.byte	159                             // DW_OP_stack_value
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Ltmp7-.Lfunc_begin0           //   starting offset
	.uleb128 .Ltmp16-.Lfunc_begin0          //   ending offset
	.byte	1                               // Loc expr size
	.byte	80                              // DW_OP_reg0
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Ltmp16-.Lfunc_begin0          //   starting offset
	.uleb128 .Lfunc_end0-.Lfunc_begin0      //   ending offset
	.byte	4                               // Loc expr size
	.byte	163                             // DW_OP_entry_value
	.byte	1                               // 1
	.byte	80                              // DW_OP_reg0
	.byte	159                             // DW_OP_stack_value
	.byte	0                               // DW_LLE_end_of_list
.Ldebug_loc1:
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Ltmp0-.Lfunc_begin0           //   starting offset
	.uleb128 .Ltmp4-.Lfunc_begin0           //   ending offset
	.byte	3                               // Loc expr size
	.byte	17                              // DW_OP_consts
	.byte	0                               // 0
	.byte	159                             // DW_OP_stack_value
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Ltmp7-.Lfunc_begin0           //   starting offset
	.uleb128 .Ltmp12-.Lfunc_begin0          //   ending offset
	.byte	3                               // Loc expr size
	.byte	17                              // DW_OP_consts
	.byte	0                               // 0
	.byte	159                             // DW_OP_stack_value
	.byte	0                               // DW_LLE_end_of_list
.Ldebug_loc2:
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Ltmp0-.Lfunc_begin0           //   starting offset
	.uleb128 .Ltmp12-.Lfunc_begin0          //   ending offset
	.byte	3                               // Loc expr size
	.byte	17                              // DW_OP_consts
	.byte	0                               // 0
	.byte	159                             // DW_OP_stack_value
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Ltmp12-.Lfunc_begin0          //   starting offset
	.uleb128 .Ltmp15-.Lfunc_begin0          //   ending offset
	.byte	1                               // Loc expr size
	.byte	88                              // DW_OP_reg8
	.byte	0                               // DW_LLE_end_of_list
.Ldebug_loc3:
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Lfunc_begin1-.Lfunc_begin0    //   starting offset
	.uleb128 .Ltmp19-.Lfunc_begin0          //   ending offset
	.byte	1                               // Loc expr size
	.byte	80                              // DW_OP_reg0
	.byte	4                               // DW_LLE_offset_pair
	.uleb128 .Ltmp19-.Lfunc_begin0          //   starting offset
	.uleb128 .Lfunc_end1-.Lfunc_begin0      //   ending offset
	.byte	4                               // Loc expr size
	.byte	163                             // DW_OP_entry_value
	.byte	1                               // 1
	.byte	80                              // DW_OP_reg0
	.byte	159                             // DW_OP_stack_value
	.byte	0                               // DW_LLE_end_of_list
.Ldebug_list_header_end0:
	.section	.debug_abbrev,"",@progbits
	.byte	1                               // Abbreviation Code
	.byte	17                              // DW_TAG_compile_unit
	.byte	1                               // DW_CHILDREN_yes
	.byte	37                              // DW_AT_producer
	.byte	37                              // DW_FORM_strx1
	.byte	19                              // DW_AT_language
	.byte	5                               // DW_FORM_data2
	.byte	3                               // DW_AT_name
	.byte	37                              // DW_FORM_strx1
	.byte	114                             // DW_AT_str_offsets_base
	.byte	23                              // DW_FORM_sec_offset
	.byte	16                              // DW_AT_stmt_list
	.byte	23                              // DW_FORM_sec_offset
	.byte	27                              // DW_AT_comp_dir
	.byte	37                              // DW_FORM_strx1
	.byte	17                              // DW_AT_low_pc
	.byte	27                              // DW_FORM_addrx
	.byte	18                              // DW_AT_high_pc
	.byte	6                               // DW_FORM_data4
	.byte	115                             // DW_AT_addr_base
	.byte	23                              // DW_FORM_sec_offset
	.byte	116                             // DW_AT_rnglists_base
	.byte	23                              // DW_FORM_sec_offset
	.ascii	"\214\001"                      // DW_AT_loclists_base
	.byte	23                              // DW_FORM_sec_offset
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	2                               // Abbreviation Code
	.byte	46                              // DW_TAG_subprogram
	.byte	1                               // DW_CHILDREN_yes
	.byte	17                              // DW_AT_low_pc
	.byte	27                              // DW_FORM_addrx
	.byte	18                              // DW_AT_high_pc
	.byte	6                               // DW_FORM_data4
	.byte	64                              // DW_AT_frame_base
	.byte	24                              // DW_FORM_exprloc
	.byte	122                             // DW_AT_call_all_calls
	.byte	25                              // DW_FORM_flag_present
	.byte	3                               // DW_AT_name
	.byte	37                              // DW_FORM_strx1
	.byte	58                              // DW_AT_decl_file
	.byte	11                              // DW_FORM_data1
	.byte	59                              // DW_AT_decl_line
	.byte	11                              // DW_FORM_data1
	.byte	39                              // DW_AT_prototyped
	.byte	25                              // DW_FORM_flag_present
	.byte	73                              // DW_AT_type
	.byte	19                              // DW_FORM_ref4
	.byte	63                              // DW_AT_external
	.byte	25                              // DW_FORM_flag_present
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	3                               // Abbreviation Code
	.byte	5                               // DW_TAG_formal_parameter
	.byte	0                               // DW_CHILDREN_no
	.byte	2                               // DW_AT_location
	.byte	34                              // DW_FORM_loclistx
	.byte	3                               // DW_AT_name
	.byte	37                              // DW_FORM_strx1
	.byte	58                              // DW_AT_decl_file
	.byte	11                              // DW_FORM_data1
	.byte	59                              // DW_AT_decl_line
	.byte	11                              // DW_FORM_data1
	.byte	73                              // DW_AT_type
	.byte	19                              // DW_FORM_ref4
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	4                               // Abbreviation Code
	.byte	5                               // DW_TAG_formal_parameter
	.byte	0                               // DW_CHILDREN_no
	.byte	2                               // DW_AT_location
	.byte	24                              // DW_FORM_exprloc
	.byte	3                               // DW_AT_name
	.byte	37                              // DW_FORM_strx1
	.byte	58                              // DW_AT_decl_file
	.byte	11                              // DW_FORM_data1
	.byte	59                              // DW_AT_decl_line
	.byte	11                              // DW_FORM_data1
	.byte	73                              // DW_AT_type
	.byte	19                              // DW_FORM_ref4
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	5                               // Abbreviation Code
	.byte	52                              // DW_TAG_variable
	.byte	0                               // DW_CHILDREN_no
	.byte	2                               // DW_AT_location
	.byte	34                              // DW_FORM_loclistx
	.byte	3                               // DW_AT_name
	.byte	37                              // DW_FORM_strx1
	.byte	58                              // DW_AT_decl_file
	.byte	11                              // DW_FORM_data1
	.byte	59                              // DW_AT_decl_line
	.byte	11                              // DW_FORM_data1
	.byte	73                              // DW_AT_type
	.byte	19                              // DW_FORM_ref4
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	6                               // Abbreviation Code
	.byte	11                              // DW_TAG_lexical_block
	.byte	1                               // DW_CHILDREN_yes
	.byte	85                              // DW_AT_ranges
	.byte	35                              // DW_FORM_rnglistx
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	7                               // Abbreviation Code
	.byte	36                              // DW_TAG_base_type
	.byte	0                               // DW_CHILDREN_no
	.byte	3                               // DW_AT_name
	.byte	37                              // DW_FORM_strx1
	.byte	62                              // DW_AT_encoding
	.byte	11                              // DW_FORM_data1
	.byte	11                              // DW_AT_byte_size
	.byte	11                              // DW_FORM_data1
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	8                               // Abbreviation Code
	.byte	15                              // DW_TAG_pointer_type
	.byte	0                               // DW_CHILDREN_no
	.byte	73                              // DW_AT_type
	.byte	19                              // DW_FORM_ref4
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	9                               // Abbreviation Code
	.byte	38                              // DW_TAG_const_type
	.byte	0                               // DW_CHILDREN_no
	.byte	73                              // DW_AT_type
	.byte	19                              // DW_FORM_ref4
	.byte	0                               // EOM(1)
	.byte	0                               // EOM(2)
	.byte	0                               // EOM(3)
	.section	.debug_info,"",@progbits
.Lcu_begin0:
	.word	.Ldebug_info_end0-.Ldebug_info_start0 // Length of Unit
.Ldebug_info_start0:
	.hword	5                               // DWARF version number
	.byte	1                               // DWARF Unit Type
	.byte	8                               // Address Size (in bytes)
	.word	.debug_abbrev                   // Offset Into Abbrev. Section
	.byte	1                               // Abbrev [1] 0xc:0x7f DW_TAG_compile_unit
	.byte	0                               // DW_AT_producer
	.hword	29                              // DW_AT_language
	.byte	1                               // DW_AT_name
	.word	.Lstr_offsets_base0             // DW_AT_str_offsets_base
	.word	.Lline_table_start0             // DW_AT_stmt_list
	.byte	2                               // DW_AT_comp_dir
	.byte	0                               // DW_AT_low_pc
	.word	.Lfunc_end1-.Lfunc_begin0       // DW_AT_high_pc
	.word	.Laddr_table_base0              // DW_AT_addr_base
	.word	.Lrnglists_table_base0          // DW_AT_rnglists_base
	.word	.Lloclists_table_base0          // DW_AT_loclists_base
	.byte	2                               // Abbrev [2] 0x2b:0x38 DW_TAG_subprogram
	.byte	0                               // DW_AT_low_pc
	.word	.Lfunc_end0-.Lfunc_begin0       // DW_AT_high_pc
	.byte	1                               // DW_AT_frame_base
	.byte	111
                                        // DW_AT_call_all_calls
	.byte	3                               // DW_AT_name
	.byte	0                               // DW_AT_decl_file
	.byte	2                               // DW_AT_decl_line
                                        // DW_AT_prototyped
	.word	124                             // DW_AT_type
                                        // DW_AT_external
	.byte	3                               // Abbrev [3] 0x3a:0x9 DW_TAG_formal_parameter
	.byte	0                               // DW_AT_location
	.byte	6                               // DW_AT_name
	.byte	0                               // DW_AT_decl_file
	.byte	2                               // DW_AT_decl_line
	.word	128                             // DW_AT_type
	.byte	4                               // Abbrev [4] 0x43:0xa DW_TAG_formal_parameter
	.byte	1                               // DW_AT_location
	.byte	81
	.byte	7                               // DW_AT_name
	.byte	0                               // DW_AT_decl_file
	.byte	2                               // DW_AT_decl_line
	.word	124                             // DW_AT_type
	.byte	5                               // Abbrev [5] 0x4d:0x9 DW_TAG_variable
	.byte	2                               // DW_AT_location
	.byte	9                               // DW_AT_name
	.byte	0                               // DW_AT_decl_file
	.byte	3                               // DW_AT_decl_line
	.word	124                             // DW_AT_type
	.byte	6                               // Abbrev [6] 0x56:0xc DW_TAG_lexical_block
	.byte	0                               // DW_AT_ranges
	.byte	5                               // Abbrev [5] 0x58:0x9 DW_TAG_variable
	.byte	1                               // DW_AT_location
	.byte	8                               // DW_AT_name
	.byte	0                               // DW_AT_decl_file
	.byte	4                               // DW_AT_decl_line
	.word	124                             // DW_AT_type
	.byte	0                               // End Of Children Mark
	.byte	0                               // End Of Children Mark
	.byte	2                               // Abbrev [2] 0x63:0x19 DW_TAG_subprogram
	.byte	1                               // DW_AT_low_pc
	.word	.Lfunc_end1-.Lfunc_begin1       // DW_AT_high_pc
	.byte	1                               // DW_AT_frame_base
	.byte	111
                                        // DW_AT_call_all_calls
	.byte	5                               // DW_AT_name
	.byte	0                               // DW_AT_decl_file
	.byte	8                               // DW_AT_decl_line
                                        // DW_AT_prototyped
	.word	124                             // DW_AT_type
                                        // DW_AT_external
	.byte	3                               // Abbrev [3] 0x72:0x9 DW_TAG_formal_parameter
	.byte	3                               // DW_AT_location
	.byte	10                              // DW_AT_name
	.byte	0                               // DW_AT_decl_file
	.byte	8                               // DW_AT_decl_line
	.word	124                             // DW_AT_type
	.byte	0                               // End Of Children Mark
	.byte	7                               // Abbrev [7] 0x7c:0x4 DW_TAG_base_type
	.byte	4                               // DW_AT_name
	.byte	5                               // DW_AT_encoding
	.byte	4                               // DW_AT_byte_size
	.byte	8                               // Abbrev [8] 0x80:0x5 DW_TAG_pointer_type
	.word	133                             // DW_AT_type
	.byte	9                               // Abbrev [9] 0x85:0x5 DW_TAG_const_type
	.word	124                             // DW_AT_type
	.byte	0                               // End Of Children Mark
.Ldebug_info_end0:
	.section	.debug_rnglists,"",@progbits
	.word	.Ldebug_list_header_end1-.Ldebug_list_header_start1 // Length
.Ldebug_list_header_start1:
	.hword	5                               // Version
	.byte	8                               // Address size
	.byte	0                               // Segment selector size
	.word	1                               // Offset entry count
.Lrnglists_table_base0:
	.word	.Ldebug_ranges0-.Lrnglists_table_base0
.Ldebug_ranges0:
	.byte	4                               // DW_RLE_offset_pair
	.uleb128 .Lfunc_begin0-.Lfunc_begin0    //   starting offset
	.uleb128 .Ltmp4-.Lfunc_begin0           //   ending offset
	.byte	4                               // DW_RLE_offset_pair
	.uleb128 .Ltmp8-.Lfunc_begin0           //   starting offset
	.uleb128 .Ltmp15-.Lfunc_begin0          //   ending offset
	.byte	0                               // DW_RLE_end_of_list
.Ldebug_list_header_end1:
	.section	.debug_str_offsets,"",@progbits
	.word	48                              // Length of String Offsets Set
	.hword	5
	.hword	0
.Lstr_offsets_base0:
	.section	.debug_str,"MS",@progbits,1
.Linfo_string0:
	.asciz	"Ubuntu clang version 18.1.3 (1ubuntu1)" // string offset=0
.Linfo_string1:
	.asciz	"dir with space/ex.c"           // string offset=39
.Linfo_string2:
	.asciz	"/work/clangfx" // string offset=59
.Linfo_string3:
	.asciz	"sum"                           // string offset=107
.Linfo_string4:
	.asciz	"int"                           // string offset=111
.Linfo_string5:
	.asciz	"twice"                         // string offset=115
.Linfo_string6:
	.asciz	"v"                             // string offset=121
.Linfo_string7:
	.asciz	"n"                             // string offset=123
.Linfo_string8:
	.asciz	"i"                             // string offset=125
.Linfo_string9:
	.asciz	"t"                             // string offset=127
.Linfo_string10:
	.asciz	"x"                             // string offset=129
	.section	.debug_str_offsets,"",@progbits
	.word	.Linfo_string0
	.word	.Linfo_string1
	.word	.Linfo_string2
	.word	.Linfo_string3
	.word	.Linfo_string4
	.word	.Linfo_string5
	.word	.Linfo_string6
	.word	.Linfo_string7
	.word	.Linfo_string8
	.word	.Linfo_string9
	.word	.Linfo_string10
	.section	.debug_addr,"",@progbits
	.word	.Ldebug_addr_end0-.Ldebug_addr_start0 // Length of contribution
.Ldebug_addr_start0:
	.hword	5                               // DWARF version number
	.byte	8                               // Address size
	.byte	0                               // Segment selector size
.Laddr_table_base0:
	.xword	.Lfunc_begin0
	.xword	.Lfunc_begin1
.Ldebug_addr_end0:
	.ident	"Ubuntu clang version 18.1.3 (1ubuntu1)"
	.section	".note.GNU-stack","",@progbits
	.addrsig
	.section	.debug_line,"",@progbits
.Lline_table_start0:
