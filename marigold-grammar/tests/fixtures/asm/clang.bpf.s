	.text
	.file	"ex.c"
	.globl	sum                             # -- Begin function sum
	.p2align	3
	.type	sum,@function
sum:                                    # @sum
.Lfunc_begin0:
	.file	0 "/work/clangfx" "dir with space/ex.c" md5 0xe7d4b30d358aa7fe8c681e30ffef9cc2
	.loc	0 2 0                           # dir with space/ex.c:2:0
	.cfi_sections .debug_frame
	.cfi_startproc
# %bb.0:
	#DEBUG_VALUE: sum:v <- $r1
	#DEBUG_VALUE: sum:n <- $r2
	r0 = 0
	r2 <<= 32
.Ltmp0:
.Ltmp1:
	r3 = r2
	r3 s>>= 32
	r4 = 1
.Ltmp2:
.Ltmp3:
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:t <- 0
	.loc	0 4 5 prologue_end              # dir with space/ex.c:4:5
.Ltmp4:
	if r4 s> r3 goto LBB0_3
.Ltmp5:
.Ltmp6:
# %bb.1:
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:v <- $r1
	.loc	0 0 5 is_stmt 0                 # dir with space/ex.c:0:5
	r3 = 0
	.loc	0 4 5                           # dir with space/ex.c:4:5
	r2 >>= 32
	r4 = 0
.Ltmp7:
.Ltmp8:
LBB0_2:                                 # =>This Inner Loop Header: Depth=1
	#DEBUG_VALUE: sum:t <- $r4
	#DEBUG_VALUE: i <- $r3
	.loc	0 5 17 is_stmt 1                # dir with space/ex.c:5:17
.Ltmp9:
	r0 = *(u32 *)(r1 + 0)
.Ltmp10:
.Ltmp11:
	#DEBUG_VALUE: sq:x <- $r0
	.loc	0 1 33                          # dir with space/ex.c:1:33
.Ltmp12:
	r0 *= r0
.Ltmp13:
.Ltmp14:
	.loc	0 5 11                          # dir with space/ex.c:5:11
.Ltmp15:
	r0 += r4
.Ltmp16:
.Ltmp17:
	#DEBUG_VALUE: sum:t <- $r0
	.loc	0 4 23                          # dir with space/ex.c:4:23
.Ltmp18:
	r1 += 4
	.loc	0 4 29 is_stmt 0                # dir with space/ex.c:4:29
.Ltmp19:
	r3 += 1
.Ltmp20:
.Ltmp21:
	#DEBUG_VALUE: i <- $r3
	.loc	0 0 29                          # dir with space/ex.c:0:29
	r4 = r0
.Ltmp22:
.Ltmp23:
	.loc	0 4 5                           # dir with space/ex.c:4:5
.Ltmp24:
	if r2 > r3 goto LBB0_2
.Ltmp25:
.Ltmp26:
LBB0_3:
	.loc	0 6 5 is_stmt 1                 # dir with space/ex.c:6:5
.Ltmp27:
	exit
.Ltmp28:
.Ltmp29:
.Lfunc_end0:
	.size	sum, .Lfunc_end0-sum
	.cfi_endproc
                                        # -- End function
	.globl	twice                           # -- Begin function twice
	.p2align	3
	.type	twice,@function
twice:                                  # @twice
.Lfunc_begin1:
	.loc	0 8 0                           # dir with space/ex.c:8:0
	.cfi_startproc
# %bb.0:
	#DEBUG_VALUE: twice:x <- $r1
	#DEBUG_VALUE: sq:x <- $r1
	#DEBUG_VALUE: sq:x <- $r1
	r0 = r1
.Ltmp30:
.Ltmp31:
	#DEBUG_VALUE: i <- 1
	#DEBUG_VALUE: sum:n <- 1
	#DEBUG_VALUE: i <- 1
	#DEBUG_VALUE: sum:n <- 1
	#DEBUG_VALUE: sq:x <- $r0
	#DEBUG_VALUE: sq:x <- $r0
	#DEBUG_VALUE: twice:x <- $r0
	.loc	0 8 38 prologue_end             # dir with space/ex.c:8:38
.Ltmp32:
	r0 *= r0
.Ltmp33:
.Ltmp34:
	r0 <<= 1
	.loc	0 8 20 is_stmt 0                # dir with space/ex.c:8:20
.Ltmp35:
	exit
.Ltmp36:
.Ltmp37:
.Lfunc_end1:
	.size	twice, .Lfunc_end1-twice
	.cfi_endproc
                                        # -- End function
	.section	.debug_loclists,"",@progbits
	.long	.Ldebug_list_header_end0-.Ldebug_list_header_start0 # Length
.Ldebug_list_header_start0:
	.short	5                               # Version
	.byte	8                               # Address size
	.byte	0                               # Segment selector size
	.long	5                               # Offset entry count
.Lloclists_table_base0:
	.long	.Ldebug_loc0-.Lloclists_table_base0
	.long	.Ldebug_loc1-.Lloclists_table_base0
	.long	.Ldebug_loc2-.Lloclists_table_base0
	.long	.Ldebug_loc3-.Lloclists_table_base0
	.long	.Ldebug_loc4-.Lloclists_table_base0
.Ldebug_loc0:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Lfunc_begin0-.Lfunc_begin0    #   starting offset
	.uleb128 .Ltmp7-.Lfunc_begin0           #   ending offset
	.byte	1                               # Loc expr size
	.byte	81                              # DW_OP_reg1
	.byte	0                               # DW_LLE_end_of_list
.Ldebug_loc1:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Lfunc_begin0-.Lfunc_begin0    #   starting offset
	.uleb128 .Ltmp0-.Lfunc_begin0           #   ending offset
	.byte	1                               # Loc expr size
	.byte	82                              # DW_OP_reg2
	.byte	0                               # DW_LLE_end_of_list
.Ldebug_loc2:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp2-.Lfunc_begin0           #   starting offset
	.uleb128 .Ltmp7-.Lfunc_begin0           #   ending offset
	.byte	3                               # Loc expr size
	.byte	17                              # DW_OP_consts
	.byte	0                               # 0
	.byte	159                             # DW_OP_stack_value
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp7-.Lfunc_begin0           #   starting offset
	.uleb128 .Ltmp25-.Lfunc_begin0          #   ending offset
	.byte	1                               # Loc expr size
	.byte	83                              # DW_OP_reg3
	.byte	0                               # DW_LLE_end_of_list
.Ldebug_loc3:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp2-.Lfunc_begin0           #   starting offset
	.uleb128 .Ltmp7-.Lfunc_begin0           #   ending offset
	.byte	3                               # Loc expr size
	.byte	17                              # DW_OP_consts
	.byte	0                               # 0
	.byte	159                             # DW_OP_stack_value
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp7-.Lfunc_begin0           #   starting offset
	.uleb128 .Ltmp16-.Lfunc_begin0          #   ending offset
	.byte	1                               # Loc expr size
	.byte	84                              # DW_OP_reg4
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp16-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp25-.Lfunc_begin0          #   ending offset
	.byte	1                               # Loc expr size
	.byte	80                              # DW_OP_reg0
	.byte	0                               # DW_LLE_end_of_list
.Ldebug_loc4:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Lfunc_begin1-.Lfunc_begin0    #   starting offset
	.uleb128 .Ltmp30-.Lfunc_begin0          #   ending offset
	.byte	1                               # Loc expr size
	.byte	81                              # DW_OP_reg1
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp30-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp33-.Lfunc_begin0          #   ending offset
	.byte	1                               # Loc expr size
	.byte	80                              # DW_OP_reg0
	.byte	0                               # DW_LLE_end_of_list
.Ldebug_list_header_end0:
	.section	.debug_abbrev,"",@progbits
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
	.byte	17                              # DW_AT_low_pc
	.byte	27                              # DW_FORM_addrx
	.byte	18                              # DW_AT_high_pc
	.byte	6                               # DW_FORM_data4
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
	.byte	24                              # DW_FORM_exprloc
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
	.section	.debug_info,"",@progbits
.Lcu_begin0:
	.long	.Ldebug_info_end0-.Ldebug_info_start0 # Length of Unit
.Ldebug_info_start0:
	.short	5                               # DWARF version number
	.byte	1                               # DWARF Unit Type
	.byte	8                               # Address Size (in bytes)
	.long	.debug_abbrev                   # Offset Into Abbrev. Section
	.byte	1                               # Abbrev [1] 0xc:0xa4 DW_TAG_compile_unit
	.byte	0                               # DW_AT_producer
	.short	29                              # DW_AT_language
	.byte	1                               # DW_AT_name
	.long	.Lstr_offsets_base0             # DW_AT_str_offsets_base
	.long	.Lline_table_start0             # DW_AT_stmt_list
	.byte	2                               # DW_AT_comp_dir
	.byte	0                               # DW_AT_low_pc
	.long	.Lfunc_end1-.Lfunc_begin0       # DW_AT_high_pc
	.long	.Laddr_table_base0              # DW_AT_addr_base
	.long	.Lloclists_table_base0          # DW_AT_loclists_base
	.byte	2                               # Abbrev [2] 0x27:0x11 DW_TAG_subprogram
	.byte	3                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	1                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.long	56                              # DW_AT_type
                                        # DW_AT_inline
	.byte	3                               # Abbrev [3] 0x2f:0x8 DW_TAG_formal_parameter
	.byte	5                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	1                               # DW_AT_decl_line
	.long	56                              # DW_AT_type
	.byte	0                               # End Of Children Mark
	.byte	4                               # Abbrev [4] 0x38:0x4 DW_TAG_base_type
	.byte	4                               # DW_AT_name
	.byte	5                               # DW_AT_encoding
	.byte	4                               # DW_AT_byte_size
	.byte	5                               # Abbrev [5] 0x3c:0x50 DW_TAG_subprogram
	.byte	0                               # DW_AT_low_pc
	.long	.Lfunc_end0-.Lfunc_begin0       # DW_AT_high_pc
	.byte	1                               # DW_AT_frame_base
	.byte	90
                                        # DW_AT_call_all_calls
	.byte	6                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.long	56                              # DW_AT_type
                                        # DW_AT_external
	.byte	6                               # Abbrev [6] 0x4b:0x9 DW_TAG_formal_parameter
	.byte	0                               # DW_AT_location
	.byte	8                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
	.long	165                             # DW_AT_type
	.byte	6                               # Abbrev [6] 0x54:0x9 DW_TAG_formal_parameter
	.byte	1                               # DW_AT_location
	.byte	9                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
	.long	56                              # DW_AT_type
	.byte	7                               # Abbrev [7] 0x5d:0x9 DW_TAG_variable
	.byte	3                               # DW_AT_location
	.byte	11                              # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	3                               # DW_AT_decl_line
	.long	56                              # DW_AT_type
	.byte	8                               # Abbrev [8] 0x66:0x25 DW_TAG_lexical_block
	.byte	1                               # DW_AT_low_pc
	.long	.Ltmp25-.Ltmp2                  # DW_AT_high_pc
	.byte	7                               # Abbrev [7] 0x6c:0x9 DW_TAG_variable
	.byte	2                               # DW_AT_location
	.byte	10                              # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	4                               # DW_AT_decl_line
	.long	56                              # DW_AT_type
	.byte	9                               # Abbrev [9] 0x75:0x15 DW_TAG_inlined_subroutine
	.long	39                              # DW_AT_abstract_origin
	.byte	2                               # DW_AT_low_pc
	.long	.Ltmp13-.Ltmp10                 # DW_AT_high_pc
	.byte	0                               # DW_AT_call_file
	.byte	5                               # DW_AT_call_line
	.byte	14                              # DW_AT_call_column
	.byte	10                              # Abbrev [10] 0x82:0x7 DW_TAG_formal_parameter
	.byte	1                               # DW_AT_location
	.byte	80
	.long	47                              # DW_AT_abstract_origin
	.byte	0                               # End Of Children Mark
	.byte	0                               # End Of Children Mark
	.byte	0                               # End Of Children Mark
	.byte	5                               # Abbrev [5] 0x8c:0x19 DW_TAG_subprogram
	.byte	3                               # DW_AT_low_pc
	.long	.Lfunc_end1-.Lfunc_begin1       # DW_AT_high_pc
	.byte	1                               # DW_AT_frame_base
	.byte	90
                                        # DW_AT_call_all_calls
	.byte	7                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	8                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.long	56                              # DW_AT_type
                                        # DW_AT_external
	.byte	6                               # Abbrev [6] 0x9b:0x9 DW_TAG_formal_parameter
	.byte	4                               # DW_AT_location
	.byte	5                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	8                               # DW_AT_decl_line
	.long	56                              # DW_AT_type
	.byte	0                               # End Of Children Mark
	.byte	11                              # Abbrev [11] 0xa5:0x5 DW_TAG_pointer_type
	.long	170                             # DW_AT_type
	.byte	12                              # Abbrev [12] 0xaa:0x5 DW_TAG_const_type
	.long	56                              # DW_AT_type
	.byte	0                               # End Of Children Mark
.Ldebug_info_end0:
	.section	.debug_str_offsets,"",@progbits
	.long	52                              # Length of String Offsets Set
	.short	5
	.short	0
.Lstr_offsets_base0:
	.section	.debug_str,"MS",@progbits,1
.Linfo_string0:
	.asciz	"Ubuntu clang version 18.1.3 (1ubuntu1)" # string offset=0
.Linfo_string1:
	.asciz	"dir with space/ex.c"           # string offset=39
.Linfo_string2:
	.asciz	"/work/clangfx" # string offset=59
.Linfo_string3:
	.asciz	"sq"                            # string offset=107
.Linfo_string4:
	.asciz	"int"                           # string offset=110
.Linfo_string5:
	.asciz	"x"                             # string offset=114
.Linfo_string6:
	.asciz	"sum"                           # string offset=116
.Linfo_string7:
	.asciz	"twice"                         # string offset=120
.Linfo_string8:
	.asciz	"v"                             # string offset=126
.Linfo_string9:
	.asciz	"n"                             # string offset=128
.Linfo_string10:
	.asciz	"i"                             # string offset=130
.Linfo_string11:
	.asciz	"t"                             # string offset=132
	.section	.debug_str_offsets,"",@progbits
	.long	.Linfo_string0
	.long	.Linfo_string1
	.long	.Linfo_string2
	.long	.Linfo_string3
	.long	.Linfo_string4
	.long	.Linfo_string5
	.long	.Linfo_string6
	.long	.Linfo_string7
	.long	.Linfo_string8
	.long	.Linfo_string9
	.long	.Linfo_string10
	.long	.Linfo_string11
	.section	.debug_addr,"",@progbits
	.long	.Ldebug_addr_end0-.Ldebug_addr_start0 # Length of contribution
.Ldebug_addr_start0:
	.short	5                               # DWARF version number
	.byte	8                               # Address size
	.byte	0                               # Segment selector size
.Laddr_table_base0:
	.quad	.Lfunc_begin0
	.quad	.Ltmp2
	.quad	.Ltmp10
	.quad	.Lfunc_begin1
.Ldebug_addr_end0:
	.section	.BTF,"",@progbits
	.short	60319                           # 0xeb9f
	.byte	1
	.byte	0
	.long	24
	.long	0
	.long	112
	.long	112
	.long	287
	.long	0                               # BTF_KIND_PTR(id = 1)
	.long	33554432                        # 0x2000000
	.long	2
	.long	0                               # BTF_KIND_CONST(id = 2)
	.long	167772160                       # 0xa000000
	.long	3
	.long	1                               # BTF_KIND_INT(id = 3)
	.long	16777216                        # 0x1000000
	.long	4
	.long	16777248                        # 0x1000020
	.long	0                               # BTF_KIND_FUNC_PROTO(id = 4)
	.long	218103810                       # 0xd000002
	.long	3
	.long	5
	.long	1
	.long	7
	.long	3
	.long	9                               # BTF_KIND_FUNC(id = 5)
	.long	201326593                       # 0xc000001
	.long	4
	.long	0                               # BTF_KIND_FUNC_PROTO(id = 6)
	.long	218103809                       # 0xd000001
	.long	3
	.long	226
	.long	3
	.long	228                             # BTF_KIND_FUNC(id = 7)
	.long	201326593                       # 0xc000001
	.long	6
	.byte	0                               # string offset=0
	.ascii	"int"                           # string offset=1
	.byte	0
	.byte	118                             # string offset=5
	.byte	0
	.byte	110                             # string offset=7
	.byte	0
	.ascii	"sum"                           # string offset=9
	.byte	0
	.ascii	".text"                         # string offset=13
	.byte	0
	.ascii	"/work/clangfx/dir with space/ex.c" # string offset=19
	.byte	0
	.ascii	"int sum(const int *v, int n) {" # string offset=87
	.byte	0
	.ascii	"    for (int i = 0; i < n; i++)" # string offset=118
	.byte	0
	.ascii	"        t += sq(v[i]);"        # string offset=150
	.byte	0
	.ascii	"static int sq(int x) { return x * x; }" # string offset=173
	.byte	0
	.ascii	"    return t;"                 # string offset=212
	.byte	0
	.byte	120                             # string offset=226
	.byte	0
	.ascii	"twice"                         # string offset=228
	.byte	0
	.ascii	"int twice(int x) { return sum(&x, 1) + sum(&x, 1); }" # string offset=234
	.byte	0
	.section	.BTF.ext,"",@progbits
	.short	60319                           # 0xeb9f
	.byte	1
	.byte	0
	.long	32
	.long	0
	.long	28
	.long	28
	.long	204
	.long	232
	.long	0
	.long	8                               # FuncInfo
	.long	13                              # FuncInfo section string offset=13
	.long	2
	.long	.Lfunc_begin0
	.long	5
	.long	.Lfunc_begin1
	.long	7
	.long	16                              # LineInfo
	.long	13                              # LineInfo section string offset=13
	.long	12
	.long	.Lfunc_begin0
	.long	19
	.long	87
	.long	2048                            # Line 2 Col 0
	.long	.Ltmp4
	.long	19
	.long	118
	.long	4101                            # Line 4 Col 5
	.long	.Ltmp9
	.long	19
	.long	150
	.long	5137                            # Line 5 Col 17
	.long	.Ltmp12
	.long	19
	.long	173
	.long	1057                            # Line 1 Col 33
	.long	.Ltmp15
	.long	19
	.long	150
	.long	5131                            # Line 5 Col 11
	.long	.Ltmp18
	.long	19
	.long	118
	.long	4119                            # Line 4 Col 23
	.long	.Ltmp19
	.long	19
	.long	118
	.long	4125                            # Line 4 Col 29
	.long	.Ltmp24
	.long	19
	.long	118
	.long	4101                            # Line 4 Col 5
	.long	.Ltmp27
	.long	19
	.long	212
	.long	6149                            # Line 6 Col 5
	.long	.Lfunc_begin1
	.long	19
	.long	234
	.long	8192                            # Line 8 Col 0
	.long	.Ltmp32
	.long	19
	.long	234
	.long	8230                            # Line 8 Col 38
	.long	.Ltmp35
	.long	19
	.long	234
	.long	8212                            # Line 8 Col 20
	.addrsig
	.section	.debug_line,"",@progbits
.Lline_table_start0:
