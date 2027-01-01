	.text
	.abicalls
	.section	.mdebug.abi32,"",@progbits
	.nan	legacy
	.module	fp=xx
	.module	nooddspreg
	.text
	.file	"ex.c"
	.globl	sum                             # -- Begin function sum
	.p2align	2
	.type	sum,@function
	.set	nomicromips
	.set	nomips16
	.ent	sum
sum:                                    # @sum
$tmp0:
.set $func_begin0, ($tmp0)
	.file	0 "/work/clangfx" "dir with space/ex.c" md5 0xe7d4b30d358aa7fe8c681e30ffef9cc2
	.cfi_sections .debug_frame
	.cfi_startproc
	.frame	$sp,0,$ra
	.mask 	0x00000000,0
	.fmask	0x00000000,0
	.set	noreorder
	.set	nomacro
	.set	noat
# %bb.0:
	#DEBUG_VALUE: sum:v <- $a0
	#DEBUG_VALUE: sum:n <- $a1
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: i <- 0
	.loc	0 4 5 prologue_end              # dir with space/ex.c:4:5
	blez	$5, $BB0_2
	addiu	$2, $zero, 0
$tmp1:
$BB0_1:                                 # =>This Inner Loop Header: Depth=1
	#DEBUG_VALUE: sum:v <- $a0
	#DEBUG_VALUE: sum:t <- $v0
	#DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_LLVM_arg 0, DW_OP_minus, DW_OP_consts 18446744073709551615, DW_OP_div, DW_OP_stack_value] undef
	.loc	0 5 17                          # dir with space/ex.c:5:17
	lw	$1, 0($4)
$tmp2:
	#DEBUG_VALUE: sq:x <- $at
	.loc	0 1 33                          # dir with space/ex.c:1:33
	mul	$1, $1, $1
$tmp3:
	.loc	0 5 11                          # dir with space/ex.c:5:11
	addu	$2, $1, $2
$tmp4:
	#DEBUG_VALUE: sum:t <- $v0
	#DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_LLVM_arg 0, DW_OP_minus, DW_OP_consts 18446744073709551615, DW_OP_div, DW_OP_consts 1, DW_OP_plus, DW_OP_stack_value] undef
	.loc	0 4 23                          # dir with space/ex.c:4:23
	addiu	$5, $5, -1
$tmp5:
	#DEBUG_VALUE: sum:n <- [DW_OP_LLVM_entry_value 1] $a1
	.loc	0 4 5 is_stmt 0                 # dir with space/ex.c:4:5
	bnez	$5, $BB0_1
	addiu	$4, $4, 4
$tmp6:
$BB0_2:
	#DEBUG_VALUE: sum:v <- $a0
	.loc	0 6 5 is_stmt 1                 # dir with space/ex.c:6:5
	jr	$ra
	nop
$tmp7:
	.set	at
	.set	macro
	.set	reorder
	.end	sum
$func_end0:
	.size	sum, ($func_end0)-sum
	.cfi_endproc
                                        # -- End function
	.globl	twice                           # -- Begin function twice
	.p2align	2
	.type	twice,@function
	.set	nomicromips
	.set	nomips16
	.ent	twice
twice:                                  # @twice
$tmp8:
.set $func_begin1, ($tmp8)
	.loc	0 8 0                           # dir with space/ex.c:8:0
	.cfi_startproc
	.frame	$sp,0,$ra
	.mask 	0x00000000,0
	.fmask	0x00000000,0
	.set	noreorder
	.set	nomacro
	.set	noat
# %bb.0:
	#DEBUG_VALUE: twice:x <- $a0
	mul	$1, $4, $4
$tmp9:
	.loc	0 8 20 prologue_end             # dir with space/ex.c:8:20
	jr	$ra
	sll	$2, $1, 1
$tmp10:
	.set	at
	.set	macro
	.set	reorder
	.end	twice
$func_end1:
	.size	twice, ($func_end1)-twice
	.cfi_endproc
                                        # -- End function
	.section	.debug_loclists,"",@0x7000001e
	.4byte	($debug_list_header_end0)-($debug_list_header_start0) # Length
$debug_list_header_start0:
	.2byte	5                               # Version
	.byte	4                               # Address size
	.byte	0                               # Segment selector size
	.4byte	3                               # Offset entry count
$loclists_table_base0:
	.4byte	($debug_loc0)-($loclists_table_base0)
	.4byte	($debug_loc1)-($loclists_table_base0)
	.4byte	($debug_loc2)-($loclists_table_base0)
$debug_loc0:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 ($func_begin0)-($func_begin0)  #   starting offset
	.uleb128 ($tmp1)-($func_begin0)         #   ending offset
	.byte	1                               # Loc expr size
	.byte	85                              # DW_OP_reg5
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 ($tmp5)-($func_begin0)         #   starting offset
	.uleb128 ($tmp6)-($func_begin0)         #   ending offset
	.byte	4                               # Loc expr size
	.byte	163                             # DW_OP_entry_value
	.byte	1                               # 1
	.byte	85                              # DW_OP_reg5
	.byte	159                             # DW_OP_stack_value
	.byte	0                               # DW_LLE_end_of_list
$debug_loc1:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 ($func_begin0)-($func_begin0)  #   starting offset
	.uleb128 ($tmp1)-($func_begin0)         #   ending offset
	.byte	3                               # Loc expr size
	.byte	17                              # DW_OP_consts
	.byte	0                               # 0
	.byte	159                             # DW_OP_stack_value
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 ($tmp1)-($func_begin0)         #   starting offset
	.uleb128 ($tmp6)-($func_begin0)         #   ending offset
	.byte	1                               # Loc expr size
	.byte	82                              # DW_OP_reg2
	.byte	0                               # DW_LLE_end_of_list
$debug_loc2:
	.byte	4                               # DW_LLE_offset_pair
	.uleb128 ($func_begin0)-($func_begin0)  #   starting offset
	.uleb128 ($tmp1)-($func_begin0)         #   ending offset
	.byte	3                               # Loc expr size
	.byte	17                              # DW_OP_consts
	.byte	0                               # 0
	.byte	159                             # DW_OP_stack_value
	.byte	0                               # DW_LLE_end_of_list
$debug_list_header_end0:
	.section	.debug_abbrev,"",@0x7000001e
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
	.byte	8                               # Abbreviation Code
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
	.byte	9                               # Abbreviation Code
	.byte	11                              # DW_TAG_lexical_block
	.byte	1                               # DW_CHILDREN_yes
	.byte	17                              # DW_AT_low_pc
	.byte	27                              # DW_FORM_addrx
	.byte	18                              # DW_AT_high_pc
	.byte	6                               # DW_FORM_data4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	10                              # Abbreviation Code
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
	.byte	11                              # Abbreviation Code
	.byte	5                               # DW_TAG_formal_parameter
	.byte	0                               # DW_CHILDREN_no
	.byte	2                               # DW_AT_location
	.byte	24                              # DW_FORM_exprloc
	.byte	49                              # DW_AT_abstract_origin
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	12                              # Abbreviation Code
	.byte	15                              # DW_TAG_pointer_type
	.byte	0                               # DW_CHILDREN_no
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	13                              # Abbreviation Code
	.byte	38                              # DW_TAG_const_type
	.byte	0                               # DW_CHILDREN_no
	.byte	73                              # DW_AT_type
	.byte	19                              # DW_FORM_ref4
	.byte	0                               # EOM(1)
	.byte	0                               # EOM(2)
	.byte	0                               # EOM(3)
	.section	.debug_info,"",@0x7000001e
$cu_begin0:
	.4byte	($debug_info_end0)-($debug_info_start0) # Length of Unit
$debug_info_start0:
	.2byte	5                               # DWARF version number
	.byte	1                               # DWARF Unit Type
	.byte	4                               # Address Size (in bytes)
	.4byte	.debug_abbrev                   # Offset Into Abbrev. Section
	.byte	1                               # Abbrev [1] 0xc:0xa6 DW_TAG_compile_unit
	.byte	0                               # DW_AT_producer
	.2byte	29                              # DW_AT_language
	.byte	1                               # DW_AT_name
	.4byte	($str_offsets_base0)            # DW_AT_str_offsets_base
	.4byte	($line_table_start0)            # DW_AT_stmt_list
	.byte	2                               # DW_AT_comp_dir
	.byte	0                               # DW_AT_low_pc
	.4byte	($func_end1)-($func_begin0)     # DW_AT_high_pc
	.4byte	($addr_table_base0)             # DW_AT_addr_base
	.4byte	($loclists_table_base0)         # DW_AT_loclists_base
	.byte	2                               # Abbrev [2] 0x27:0x11 DW_TAG_subprogram
	.byte	3                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	1                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.4byte	56                              # DW_AT_type
                                        # DW_AT_inline
	.byte	3                               # Abbrev [3] 0x2f:0x8 DW_TAG_formal_parameter
	.byte	5                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	1                               # DW_AT_decl_line
	.4byte	56                              # DW_AT_type
	.byte	0                               # End Of Children Mark
	.byte	4                               # Abbrev [4] 0x38:0x4 DW_TAG_base_type
	.byte	4                               # DW_AT_name
	.byte	5                               # DW_AT_encoding
	.byte	4                               # DW_AT_byte_size
	.byte	5                               # Abbrev [5] 0x3c:0x51 DW_TAG_subprogram
	.byte	0                               # DW_AT_low_pc
	.4byte	($func_end0)-($func_begin0)     # DW_AT_high_pc
	.byte	1                               # DW_AT_frame_base
	.byte	109
                                        # DW_AT_call_all_calls
	.byte	6                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.4byte	56                              # DW_AT_type
                                        # DW_AT_external
	.byte	6                               # Abbrev [6] 0x4b:0xa DW_TAG_formal_parameter
	.byte	1                               # DW_AT_location
	.byte	84
	.byte	8                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
	.4byte	167                             # DW_AT_type
	.byte	7                               # Abbrev [7] 0x55:0x9 DW_TAG_formal_parameter
	.byte	0                               # DW_AT_location
	.byte	9                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	2                               # DW_AT_decl_line
	.4byte	56                              # DW_AT_type
	.byte	8                               # Abbrev [8] 0x5e:0x9 DW_TAG_variable
	.byte	1                               # DW_AT_location
	.byte	10                              # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	3                               # DW_AT_decl_line
	.4byte	56                              # DW_AT_type
	.byte	9                               # Abbrev [9] 0x67:0x25 DW_TAG_lexical_block
	.byte	0                               # DW_AT_low_pc
	.4byte	($tmp6)-($func_begin0)          # DW_AT_high_pc
	.byte	8                               # Abbrev [8] 0x6d:0x9 DW_TAG_variable
	.byte	2                               # DW_AT_location
	.byte	11                              # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	4                               # DW_AT_decl_line
	.4byte	56                              # DW_AT_type
	.byte	10                              # Abbrev [10] 0x76:0x15 DW_TAG_inlined_subroutine
	.4byte	39                              # DW_AT_abstract_origin
	.byte	1                               # DW_AT_low_pc
	.4byte	($tmp3)-($tmp2)                 # DW_AT_high_pc
	.byte	0                               # DW_AT_call_file
	.byte	5                               # DW_AT_call_line
	.byte	14                              # DW_AT_call_column
	.byte	11                              # Abbrev [11] 0x83:0x7 DW_TAG_formal_parameter
	.byte	1                               # DW_AT_location
	.byte	81
	.4byte	47                              # DW_AT_abstract_origin
	.byte	0                               # End Of Children Mark
	.byte	0                               # End Of Children Mark
	.byte	0                               # End Of Children Mark
	.byte	5                               # Abbrev [5] 0x8d:0x1a DW_TAG_subprogram
	.byte	2                               # DW_AT_low_pc
	.4byte	($func_end1)-($func_begin1)     # DW_AT_high_pc
	.byte	1                               # DW_AT_frame_base
	.byte	109
                                        # DW_AT_call_all_calls
	.byte	7                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	8                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.4byte	56                              # DW_AT_type
                                        # DW_AT_external
	.byte	6                               # Abbrev [6] 0x9c:0xa DW_TAG_formal_parameter
	.byte	1                               # DW_AT_location
	.byte	84
	.byte	5                               # DW_AT_name
	.byte	0                               # DW_AT_decl_file
	.byte	8                               # DW_AT_decl_line
	.4byte	56                              # DW_AT_type
	.byte	0                               # End Of Children Mark
	.byte	12                              # Abbrev [12] 0xa7:0x5 DW_TAG_pointer_type
	.4byte	172                             # DW_AT_type
	.byte	13                              # Abbrev [13] 0xac:0x5 DW_TAG_const_type
	.4byte	56                              # DW_AT_type
	.byte	0                               # End Of Children Mark
$debug_info_end0:
	.section	.debug_str_offsets,"",@0x7000001e
	.4byte	52                              # Length of String Offsets Set
	.2byte	5
	.2byte	0
$str_offsets_base0:
	.section	.debug_str,"MS",@0x7000001e,1
$info_string0:
	.asciz	"Ubuntu clang version 18.1.3 (1ubuntu1)" # string offset=0
$info_string1:
	.asciz	"dir with space/ex.c"           # string offset=39
$info_string2:
	.asciz	"/work/clangfx" # string offset=59
$info_string3:
	.asciz	"sq"                            # string offset=107
$info_string4:
	.asciz	"int"                           # string offset=110
$info_string5:
	.asciz	"x"                             # string offset=114
$info_string6:
	.asciz	"sum"                           # string offset=116
$info_string7:
	.asciz	"twice"                         # string offset=120
$info_string8:
	.asciz	"v"                             # string offset=126
$info_string9:
	.asciz	"n"                             # string offset=128
$info_string10:
	.asciz	"t"                             # string offset=130
$info_string11:
	.asciz	"i"                             # string offset=132
	.section	.debug_str_offsets,"",@0x7000001e
	.4byte	($info_string0)
	.4byte	($info_string1)
	.4byte	($info_string2)
	.4byte	($info_string3)
	.4byte	($info_string4)
	.4byte	($info_string5)
	.4byte	($info_string6)
	.4byte	($info_string7)
	.4byte	($info_string8)
	.4byte	($info_string9)
	.4byte	($info_string10)
	.4byte	($info_string11)
	.section	.debug_addr,"",@0x7000001e
	.4byte	($debug_addr_end0)-($debug_addr_start0) # Length of contribution
$debug_addr_start0:
	.2byte	5                               # DWARF version number
	.byte	4                               # Address size
	.byte	0                               # Segment selector size
$addr_table_base0:
	.4byte	($func_begin0)
	.4byte	($tmp2)
	.4byte	($func_begin1)
$debug_addr_end0:
	.ident	"Ubuntu clang version 18.1.3 (1ubuntu1)"
	.section	".note.GNU-stack","",@progbits
	.addrsig
	.text
	.section	.debug_line,"",@0x7000001e
$line_table_start0:
