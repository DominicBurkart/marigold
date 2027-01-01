	.text
	.file	"ex.c"
	.functype	sum (i32, i32) -> (i32)
	.functype	twice (i32) -> (i32)
	.section	.text.sum,"",@
	.hidden	sum                             # -- Begin function sum
	.globl	sum
	.type	sum,@function
sum:                                    # @sum
.Lfunc_begin0:
	.file	0 "/work/clangfx" "dir with space/ex.c" md5 0xe7d4b30d358aa7fe8c681e30ffef9cc2
	.loc	0 2 0                           # dir with space/ex.c:2:0
	.functype	sum (i32, i32) -> (i32)
	.local  	i32, i32, i32, i32, i32
# %bb.0:
	#DEBUG_VALUE: sum:n <- !target-index(0,1)
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	block   	
	local.get	1
	i32.const	1
.Ltmp0:
	.loc	0 4 23 prologue_end             # dir with space/ex.c:4:23
	i32.ge_s
.Ltmp1:
	.loc	0 4 5 is_stmt 0                 # dir with space/ex.c:4:5
	br_if   	0                               # 0: down to label0
.Ltmp2:
# %bb.1:
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: sum:n <- !target-index(0,1)
	.loc	0 0 5                           # dir with space/ex.c:0:5
	i32.const	0
	.loc	0 6 5 is_stmt 1                 # dir with space/ex.c:6:5
	return
.Ltmp3:
.LBB0_2:
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: sum:n <- !target-index(0,1)
	.loc	0 0 5 is_stmt 0                 # dir with space/ex.c:0:5
	end_block                               # label0:
	local.get	1
	i32.const	3
.Ltmp4:
	.loc	0 4 5 is_stmt 1                 # dir with space/ex.c:4:5
	i32.and 
	local.set	2
	block   	
	block   	
	local.get	1
	i32.const	4
	i32.ge_u
	br_if   	0                               # 0: down to label2
.Ltmp5:
# %bb.3:
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: sum:n <- !target-index(0,1)
	.loc	0 0 5 is_stmt 0                 # dir with space/ex.c:0:5
	i32.const	0
	local.set	3
	i32.const	0
	local.set	4
	br      	1                               # 1: down to label1
.Ltmp6:
.LBB0_4:
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	#DEBUG_VALUE: i <- 0
	#DEBUG_VALUE: sum:t <- 0
	#DEBUG_VALUE: sum:n <- !target-index(0,1)
	end_block                               # label2:
	local.get	1
	i32.const	2147483644
	.loc	0 4 5                           # dir with space/ex.c:4:5
	i32.and 
	local.set	5
	i32.const	0
	local.set	3
	local.get	0
	local.set	1
	i32.const	0
	local.set	4
.Ltmp7:
.LBB0_5:                                # =>This Inner Loop Header: Depth=1
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	.loc	0 0 5                           # dir with space/ex.c:0:5
	loop    	                                # label3:
.Ltmp8:
	#DEBUG_VALUE: i <- undef
	#DEBUG_VALUE: sum:t <- undef
	#DEBUG_VALUE: sq:x <- undef
	#DEBUG_VALUE: sum:t <- undef
	#DEBUG_VALUE: i <- [DW_OP_constu 1, DW_OP_or, DW_OP_stack_value] undef
	#DEBUG_VALUE: sq:x <- undef
	#DEBUG_VALUE: sum:t <- undef
	#DEBUG_VALUE: i <- [DW_OP_constu 2, DW_OP_or, DW_OP_stack_value] undef
	#DEBUG_VALUE: sq:x <- undef
	#DEBUG_VALUE: sum:t <- undef
	#DEBUG_VALUE: i <- [DW_OP_constu 3, DW_OP_or, DW_OP_stack_value] undef
	local.get	1
	i32.const	12
.Ltmp9:
	.loc	0 5 17 is_stmt 1                # dir with space/ex.c:5:17
	i32.add 
	i32.load	0
.Ltmp10:
	#DEBUG_VALUE: sq:x <- !target-index(2,0)
	.loc	0 1 33                          # dir with space/ex.c:1:33
	local.tee	6
.Ltmp11:
	#DEBUG_VALUE: sq:x <- undef
	#DEBUG_VALUE: sq:x <- !target-index(0,6)
	local.get	6
	i32.mul 
	local.get	1
	i32.const	8
.Ltmp12:
	.loc	0 5 17                          # dir with space/ex.c:5:17
	i32.add 
	i32.load	0
.Ltmp13:
	.loc	0 1 33                          # dir with space/ex.c:1:33
	local.tee	6
	local.get	6
	i32.mul 
	local.get	1
	i32.const	4
.Ltmp14:
	.loc	0 5 17                          # dir with space/ex.c:5:17
	i32.add 
	i32.load	0
.Ltmp15:
	.loc	0 1 33                          # dir with space/ex.c:1:33
	local.tee	6
	local.get	6
	i32.mul 
.Ltmp16:
	.loc	0 5 17                          # dir with space/ex.c:5:17
	local.get	1
	i32.load	0
.Ltmp17:
	.loc	0 1 33                          # dir with space/ex.c:1:33
	local.tee	6
	local.get	6
	i32.mul 
.Ltmp18:
	.loc	0 5 11                          # dir with space/ex.c:5:11
	local.get	4
	i32.add 
	i32.add 
	i32.add 
.Ltmp19:
	#DEBUG_VALUE: sum:t <- !target-index(2,1)
	i32.add 
.Ltmp20:
	#DEBUG_VALUE: sum:t <- undef
	local.set	4
.Ltmp21:
	#DEBUG_VALUE: sum:t <- !target-index(0,4)
	.loc	0 0 11 is_stmt 0                # dir with space/ex.c:0:11
	local.get	1
	i32.const	16
.Ltmp22:
	.loc	0 4 5 is_stmt 1                 # dir with space/ex.c:4:5
	i32.add 
	local.set	1
	local.get	5
	local.get	3
	i32.const	4
.Ltmp23:
	.loc	0 4 29 is_stmt 0                # dir with space/ex.c:4:29
	i32.add 
.Ltmp24:
	#DEBUG_VALUE: i <- !target-index(2,1)
	.loc	0 4 5                           # dir with space/ex.c:4:5
	local.tee	3
.Ltmp25:
	#DEBUG_VALUE: i <- undef
	#DEBUG_VALUE: i <- !target-index(0,3)
	i32.ne  
	br_if   	0                               # 0: up to label3
.Ltmp26:
.LBB0_6:
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	.loc	0 0 5                           # dir with space/ex.c:0:5
	end_loop
	end_block                               # label1:
	.loc	0 4 5                           # dir with space/ex.c:4:5
	block   	
	local.get	2
	i32.eqz
	br_if   	0                               # 0: down to label4
.Ltmp27:
# %bb.7:
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	.loc	0 0 5                           # dir with space/ex.c:0:5
	local.get	0
	local.get	3
	i32.const	2
	.loc	0 4 5                           # dir with space/ex.c:4:5
	i32.shl 
	i32.add 
	local.set	1
.Ltmp28:
.LBB0_8:                                # =>This Inner Loop Header: Depth=1
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	.loc	0 5 17 is_stmt 1                # dir with space/ex.c:5:17
	loop    	                                # label5:
.Ltmp29:
	#DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_consts 4, DW_OP_LLVM_arg 1, DW_OP_mul, DW_OP_LLVM_arg 2, DW_OP_plus, DW_OP_minus, DW_OP_consts 4, DW_OP_div, DW_OP_LLVM_arg 1, DW_OP_plus, DW_OP_stack_value] undef, undef, undef
	#DEBUG_VALUE: sum:t <- undef
	#DEBUG_VALUE: i <- [DW_OP_LLVM_arg 0, DW_OP_consts 4, DW_OP_LLVM_arg 1, DW_OP_mul, DW_OP_LLVM_arg 2, DW_OP_plus, DW_OP_minus, DW_OP_consts 4, DW_OP_div, DW_OP_consts 1, DW_OP_LLVM_arg 1, DW_OP_plus, DW_OP_plus, DW_OP_stack_value] undef, undef, undef
	local.get	1
	i32.load	0
.Ltmp30:
	#DEBUG_VALUE: sq:x <- !target-index(2,0)
	.loc	0 1 33                          # dir with space/ex.c:1:33
	local.tee	3
.Ltmp31:
	#DEBUG_VALUE: sq:x <- undef
	#DEBUG_VALUE: sq:x <- !target-index(0,3)
	local.get	3
	i32.mul 
.Ltmp32:
	.loc	0 5 11                          # dir with space/ex.c:5:11
	local.get	4
	i32.add 
	local.set	4
.Ltmp33:
	#DEBUG_VALUE: sum:t <- !target-index(0,4)
	.loc	0 0 11 is_stmt 0                # dir with space/ex.c:0:11
	local.get	1
	i32.const	4
.Ltmp34:
	.loc	0 4 5 is_stmt 1                 # dir with space/ex.c:4:5
	i32.add 
	local.set	1
	local.get	2
	i32.const	-1
	i32.add 
	local.tee	2
	br_if   	0                               # 0: up to label5
.Ltmp35:
.LBB0_9:
	#DEBUG_VALUE: sum:v <- !target-index(0,0)
	end_loop
	end_block                               # label4:
.Ltmp36:
	.loc	0 6 5                           # dir with space/ex.c:6:5
	local.get	4
                                        # fallthrough-return
	end_function
.Ltmp37:
.Lfunc_end0:
                                        # -- End function
	.section	.text.twice,"",@
	.hidden	twice                           # -- Begin function twice
	.globl	twice
	.type	twice,@function
twice:                                  # @twice
.Lfunc_begin1:
	.loc	0 8 0                           # dir with space/ex.c:8:0
	.functype	twice (i32) -> (i32)
# %bb.0:
	#DEBUG_VALUE: twice:x <- !target-index(0,0)
	local.get	0
	local.get	0
	i32.mul 
	i32.const	1
.Ltmp38:
	.loc	0 8 38 prologue_end             # dir with space/ex.c:8:38
	i32.shl 
	.loc	0 8 20 is_stmt 0                # dir with space/ex.c:8:20
                                        # fallthrough-return
	end_function
.Ltmp39:
.Lfunc_end1:
                                        # -- End function
	.section	.debug_loclists,"",@
	.int32	.Ldebug_list_header_end0-.Ldebug_list_header_start0 # Length
.Ldebug_list_header_start0:
	.int16	5                               # Version
	.int8	4                               # Address size
	.int8	0                               # Segment selector size
	.int32	4                               # Offset entry count
.Lloclists_table_base0:
	.int32	.Ldebug_loc0-.Lloclists_table_base0
	.int32	.Ldebug_loc1-.Lloclists_table_base0
	.int32	.Ldebug_loc2-.Lloclists_table_base0
	.int32	.Ldebug_loc3-.Lloclists_table_base0
.Ldebug_loc0:
	.int8	3                               # DW_LLE_startx_length
	.int8	0                               #   start index
	.uleb128 .Ltmp7-.Lfunc_begin0           #   length
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	0                               # 0
	.int8	1                               # 1
	.int8	159                             # DW_OP_stack_value
	.int8	0                               # DW_LLE_end_of_list
.Ldebug_loc1:
	.int8	1                               # DW_LLE_base_addressx
	.int8	0                               #   base address index
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Lfunc_begin0-.Lfunc_begin0    #   starting offset
	.uleb128 .Ltmp7-.Lfunc_begin0           #   ending offset
	.int8	3                               # Loc expr size
	.int8	17                              # DW_OP_consts
	.int8	0                               # 0
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp19-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp20-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	2                               # 2
	.int8	1                               # 1
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp21-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp26-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	0                               # 0
	.int8	4                               # 4
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp33-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp35-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	0                               # 0
	.int8	4                               # 4
	.int8	159                             # DW_OP_stack_value
	.int8	0                               # DW_LLE_end_of_list
.Ldebug_loc2:
	.int8	1                               # DW_LLE_base_addressx
	.int8	0                               #   base address index
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Lfunc_begin0-.Lfunc_begin0    #   starting offset
	.uleb128 .Ltmp2-.Lfunc_begin0           #   ending offset
	.int8	3                               # Loc expr size
	.int8	17                              # DW_OP_consts
	.int8	0                               # 0
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp3-.Lfunc_begin0           #   starting offset
	.uleb128 .Ltmp7-.Lfunc_begin0           #   ending offset
	.int8	3                               # Loc expr size
	.int8	17                              # DW_OP_consts
	.int8	0                               # 0
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp24-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp25-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	2                               # 2
	.int8	1                               # 1
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp25-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp26-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	0                               # 0
	.int8	3                               # 3
	.int8	159                             # DW_OP_stack_value
	.int8	0                               # DW_LLE_end_of_list
.Ldebug_loc3:
	.int8	1                               # DW_LLE_base_addressx
	.int8	0                               #   base address index
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp10-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp11-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	2                               # 2
	.int8	0                               # 0
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp11-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp26-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	0                               # 0
	.int8	6                               # 6
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp30-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp31-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	2                               # 2
	.int8	0                               # 0
	.int8	159                             # DW_OP_stack_value
	.int8	4                               # DW_LLE_offset_pair
	.uleb128 .Ltmp31-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp35-.Lfunc_begin0          #   ending offset
	.int8	4                               # Loc expr size
	.int8	237                             # DW_OP_WASM_location
	.int8	0                               # 0
	.int8	3                               # 3
	.int8	159                             # DW_OP_stack_value
	.int8	0                               # DW_LLE_end_of_list
.Ldebug_list_header_end0:
	.section	.debug_abbrev,"",@
	.int8	1                               # Abbreviation Code
	.int8	17                              # DW_TAG_compile_unit
	.int8	1                               # DW_CHILDREN_yes
	.int8	37                              # DW_AT_producer
	.int8	37                              # DW_FORM_strx1
	.int8	19                              # DW_AT_language
	.int8	5                               # DW_FORM_data2
	.int8	3                               # DW_AT_name
	.int8	37                              # DW_FORM_strx1
	.int8	114                             # DW_AT_str_offsets_base
	.int8	23                              # DW_FORM_sec_offset
	.int8	16                              # DW_AT_stmt_list
	.int8	23                              # DW_FORM_sec_offset
	.int8	27                              # DW_AT_comp_dir
	.int8	37                              # DW_FORM_strx1
	.int8	17                              # DW_AT_low_pc
	.int8	1                               # DW_FORM_addr
	.int8	85                              # DW_AT_ranges
	.int8	35                              # DW_FORM_rnglistx
	.int8	115                             # DW_AT_addr_base
	.int8	23                              # DW_FORM_sec_offset
	.int8	116                             # DW_AT_rnglists_base
	.int8	23                              # DW_FORM_sec_offset
	.ascii	"\214\001"                      # DW_AT_loclists_base
	.int8	23                              # DW_FORM_sec_offset
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	2                               # Abbreviation Code
	.int8	46                              # DW_TAG_subprogram
	.int8	1                               # DW_CHILDREN_yes
	.int8	3                               # DW_AT_name
	.int8	37                              # DW_FORM_strx1
	.int8	58                              # DW_AT_decl_file
	.int8	11                              # DW_FORM_data1
	.int8	59                              # DW_AT_decl_line
	.int8	11                              # DW_FORM_data1
	.int8	39                              # DW_AT_prototyped
	.int8	25                              # DW_FORM_flag_present
	.int8	73                              # DW_AT_type
	.int8	19                              # DW_FORM_ref4
	.int8	32                              # DW_AT_inline
	.int8	33                              # DW_FORM_implicit_const
	.int8	1
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	3                               # Abbreviation Code
	.int8	5                               # DW_TAG_formal_parameter
	.int8	0                               # DW_CHILDREN_no
	.int8	3                               # DW_AT_name
	.int8	37                              # DW_FORM_strx1
	.int8	58                              # DW_AT_decl_file
	.int8	11                              # DW_FORM_data1
	.int8	59                              # DW_AT_decl_line
	.int8	11                              # DW_FORM_data1
	.int8	73                              # DW_AT_type
	.int8	19                              # DW_FORM_ref4
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	4                               # Abbreviation Code
	.int8	36                              # DW_TAG_base_type
	.int8	0                               # DW_CHILDREN_no
	.int8	3                               # DW_AT_name
	.int8	37                              # DW_FORM_strx1
	.int8	62                              # DW_AT_encoding
	.int8	11                              # DW_FORM_data1
	.int8	11                              # DW_AT_byte_size
	.int8	11                              # DW_FORM_data1
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	5                               # Abbreviation Code
	.int8	46                              # DW_TAG_subprogram
	.int8	1                               # DW_CHILDREN_yes
	.int8	17                              # DW_AT_low_pc
	.int8	27                              # DW_FORM_addrx
	.int8	18                              # DW_AT_high_pc
	.int8	6                               # DW_FORM_data4
	.int8	64                              # DW_AT_frame_base
	.int8	24                              # DW_FORM_exprloc
	.int8	122                             # DW_AT_call_all_calls
	.int8	25                              # DW_FORM_flag_present
	.int8	3                               # DW_AT_name
	.int8	37                              # DW_FORM_strx1
	.int8	58                              # DW_AT_decl_file
	.int8	11                              # DW_FORM_data1
	.int8	59                              # DW_AT_decl_line
	.int8	11                              # DW_FORM_data1
	.int8	39                              # DW_AT_prototyped
	.int8	25                              # DW_FORM_flag_present
	.int8	73                              # DW_AT_type
	.int8	19                              # DW_FORM_ref4
	.int8	63                              # DW_AT_external
	.int8	25                              # DW_FORM_flag_present
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	6                               # Abbreviation Code
	.int8	5                               # DW_TAG_formal_parameter
	.int8	0                               # DW_CHILDREN_no
	.int8	2                               # DW_AT_location
	.int8	24                              # DW_FORM_exprloc
	.int8	3                               # DW_AT_name
	.int8	37                              # DW_FORM_strx1
	.int8	58                              # DW_AT_decl_file
	.int8	11                              # DW_FORM_data1
	.int8	59                              # DW_AT_decl_line
	.int8	11                              # DW_FORM_data1
	.int8	73                              # DW_AT_type
	.int8	19                              # DW_FORM_ref4
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	7                               # Abbreviation Code
	.int8	5                               # DW_TAG_formal_parameter
	.int8	0                               # DW_CHILDREN_no
	.int8	2                               # DW_AT_location
	.int8	34                              # DW_FORM_loclistx
	.int8	3                               # DW_AT_name
	.int8	37                              # DW_FORM_strx1
	.int8	58                              # DW_AT_decl_file
	.int8	11                              # DW_FORM_data1
	.int8	59                              # DW_AT_decl_line
	.int8	11                              # DW_FORM_data1
	.int8	73                              # DW_AT_type
	.int8	19                              # DW_FORM_ref4
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	8                               # Abbreviation Code
	.int8	52                              # DW_TAG_variable
	.int8	0                               # DW_CHILDREN_no
	.int8	2                               # DW_AT_location
	.int8	34                              # DW_FORM_loclistx
	.int8	3                               # DW_AT_name
	.int8	37                              # DW_FORM_strx1
	.int8	58                              # DW_AT_decl_file
	.int8	11                              # DW_FORM_data1
	.int8	59                              # DW_AT_decl_line
	.int8	11                              # DW_FORM_data1
	.int8	73                              # DW_AT_type
	.int8	19                              # DW_FORM_ref4
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	9                               # Abbreviation Code
	.int8	11                              # DW_TAG_lexical_block
	.int8	1                               # DW_CHILDREN_yes
	.int8	85                              # DW_AT_ranges
	.int8	35                              # DW_FORM_rnglistx
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	10                              # Abbreviation Code
	.int8	29                              # DW_TAG_inlined_subroutine
	.int8	1                               # DW_CHILDREN_yes
	.int8	49                              # DW_AT_abstract_origin
	.int8	19                              # DW_FORM_ref4
	.int8	85                              # DW_AT_ranges
	.int8	35                              # DW_FORM_rnglistx
	.int8	88                              # DW_AT_call_file
	.int8	11                              # DW_FORM_data1
	.int8	89                              # DW_AT_call_line
	.int8	11                              # DW_FORM_data1
	.int8	87                              # DW_AT_call_column
	.int8	11                              # DW_FORM_data1
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	11                              # Abbreviation Code
	.int8	5                               # DW_TAG_formal_parameter
	.int8	0                               # DW_CHILDREN_no
	.int8	2                               # DW_AT_location
	.int8	34                              # DW_FORM_loclistx
	.int8	49                              # DW_AT_abstract_origin
	.int8	19                              # DW_FORM_ref4
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	12                              # Abbreviation Code
	.int8	15                              # DW_TAG_pointer_type
	.int8	0                               # DW_CHILDREN_no
	.int8	73                              # DW_AT_type
	.int8	19                              # DW_FORM_ref4
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	13                              # Abbreviation Code
	.int8	38                              # DW_TAG_const_type
	.int8	0                               # DW_CHILDREN_no
	.int8	73                              # DW_AT_type
	.int8	19                              # DW_FORM_ref4
	.int8	0                               # EOM(1)
	.int8	0                               # EOM(2)
	.int8	0                               # EOM(3)
	.section	.debug_info,"",@
.Lcu_begin0:
	.int32	.Ldebug_info_end0-.Ldebug_info_start0 # Length of Unit
.Ldebug_info_start0:
	.int16	5                               # DWARF version number
	.int8	1                               # DWARF Unit Type
	.int8	4                               # Address Size (in bytes)
	.int32	.debug_abbrev0                  # Offset Into Abbrev. Section
	.int8	1                               # Abbrev [1] 0xc:0xb3 DW_TAG_compile_unit
	.int8	0                               # DW_AT_producer
	.int16	29                              # DW_AT_language
	.int8	1                               # DW_AT_name
	.int32	.Lstr_offsets_base0             # DW_AT_str_offsets_base
	.int32	.Lline_table_start0             # DW_AT_stmt_list
	.int8	2                               # DW_AT_comp_dir
	.int32	0                               # DW_AT_low_pc
	.int8	2                               # DW_AT_ranges
	.int32	.Laddr_table_base0              # DW_AT_addr_base
	.int32	.Lrnglists_table_base0          # DW_AT_rnglists_base
	.int32	.Lloclists_table_base0          # DW_AT_loclists_base
	.int8	2                               # Abbrev [2] 0x2b:0x11 DW_TAG_subprogram
	.int8	3                               # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	1                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.int32	60                              # DW_AT_type
                                        # DW_AT_inline
	.int8	3                               # Abbrev [3] 0x33:0x8 DW_TAG_formal_parameter
	.int8	5                               # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	1                               # DW_AT_decl_line
	.int32	60                              # DW_AT_type
	.int8	0                               # End Of Children Mark
	.int8	4                               # Abbrev [4] 0x3c:0x4 DW_TAG_base_type
	.int8	4                               # DW_AT_name
	.int8	5                               # DW_AT_encoding
	.int8	4                               # DW_AT_byte_size
	.int8	5                               # Abbrev [5] 0x40:0x51 DW_TAG_subprogram
	.int8	0                               # DW_AT_low_pc
	.int32	.Lfunc_end0-.Lfunc_begin0       # DW_AT_high_pc
	.int8	7                               # DW_AT_frame_base
	.int8	237
	.int8	3
	.int32	__stack_pointer
	.int8	159
                                        # DW_AT_call_all_calls
	.int8	6                               # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	2                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.int32	60                              # DW_AT_type
                                        # DW_AT_external
	.int8	6                               # Abbrev [6] 0x55:0xd DW_TAG_formal_parameter
	.int8	4                               # DW_AT_location
	.int8	237
	.int8	0
	.int8	0
	.int8	159
	.int8	11                              # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	2                               # DW_AT_decl_line
	.int32	180                             # DW_AT_type
	.int8	7                               # Abbrev [7] 0x62:0x9 DW_TAG_formal_parameter
	.int8	0                               # DW_AT_location
	.int8	8                               # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	2                               # DW_AT_decl_line
	.int32	60                              # DW_AT_type
	.int8	8                               # Abbrev [8] 0x6b:0x9 DW_TAG_variable
	.int8	1                               # DW_AT_location
	.int8	9                               # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	3                               # DW_AT_decl_line
	.int32	60                              # DW_AT_type
	.int8	9                               # Abbrev [9] 0x74:0x1c DW_TAG_lexical_block
	.int8	0                               # DW_AT_ranges
	.int8	8                               # Abbrev [8] 0x76:0x9 DW_TAG_variable
	.int8	2                               # DW_AT_location
	.int8	10                              # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	4                               # DW_AT_decl_line
	.int32	60                              # DW_AT_type
	.int8	10                              # Abbrev [10] 0x7f:0x10 DW_TAG_inlined_subroutine
	.int32	43                              # DW_AT_abstract_origin
	.int8	1                               # DW_AT_ranges
	.int8	0                               # DW_AT_call_file
	.int8	5                               # DW_AT_call_line
	.int8	14                              # DW_AT_call_column
	.int8	11                              # Abbrev [11] 0x88:0x6 DW_TAG_formal_parameter
	.int8	3                               # DW_AT_location
	.int32	51                              # DW_AT_abstract_origin
	.int8	0                               # End Of Children Mark
	.int8	0                               # End Of Children Mark
	.int8	0                               # End Of Children Mark
	.int8	5                               # Abbrev [5] 0x91:0x23 DW_TAG_subprogram
	.int8	1                               # DW_AT_low_pc
	.int32	.Lfunc_end1-.Lfunc_begin1       # DW_AT_high_pc
	.int8	7                               # DW_AT_frame_base
	.int8	237
	.int8	3
	.int32	__stack_pointer
	.int8	159
                                        # DW_AT_call_all_calls
	.int8	7                               # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	8                               # DW_AT_decl_line
                                        # DW_AT_prototyped
	.int32	60                              # DW_AT_type
                                        # DW_AT_external
	.int8	6                               # Abbrev [6] 0xa6:0xd DW_TAG_formal_parameter
	.int8	4                               # DW_AT_location
	.int8	237
	.int8	0
	.int8	0
	.int8	159
	.int8	5                               # DW_AT_name
	.int8	0                               # DW_AT_decl_file
	.int8	8                               # DW_AT_decl_line
	.int32	60                              # DW_AT_type
	.int8	0                               # End Of Children Mark
	.int8	12                              # Abbrev [12] 0xb4:0x5 DW_TAG_pointer_type
	.int32	185                             # DW_AT_type
	.int8	13                              # Abbrev [13] 0xb9:0x5 DW_TAG_const_type
	.int32	60                              # DW_AT_type
	.int8	0                               # End Of Children Mark
.Ldebug_info_end0:
	.section	.debug_rnglists,"",@
	.int32	.Ldebug_list_header_end1-.Ldebug_list_header_start1 # Length
.Ldebug_list_header_start1:
	.int16	5                               # Version
	.int8	4                               # Address size
	.int8	0                               # Segment selector size
	.int32	3                               # Offset entry count
.Lrnglists_table_base0:
	.int32	.Ldebug_ranges0-.Lrnglists_table_base0
	.int32	.Ldebug_ranges1-.Lrnglists_table_base0
	.int32	.Ldebug_ranges2-.Lrnglists_table_base0
.Ldebug_ranges0:
	.int8	1                               # DW_RLE_base_addressx
	.int8	0                               #   base address index
	.int8	4                               # DW_RLE_offset_pair
	.uleb128 .Ltmp0-.Lfunc_begin0           #   starting offset
	.uleb128 .Ltmp2-.Lfunc_begin0           #   ending offset
	.int8	4                               # DW_RLE_offset_pair
	.uleb128 .Ltmp4-.Lfunc_begin0           #   starting offset
	.uleb128 .Ltmp36-.Lfunc_begin0          #   ending offset
	.int8	0                               # DW_RLE_end_of_list
.Ldebug_ranges1:
	.int8	1                               # DW_RLE_base_addressx
	.int8	0                               #   base address index
	.int8	4                               # DW_RLE_offset_pair
	.uleb128 .Ltmp10-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp12-.Lfunc_begin0          #   ending offset
	.int8	4                               # DW_RLE_offset_pair
	.uleb128 .Ltmp13-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp14-.Lfunc_begin0          #   ending offset
	.int8	4                               # DW_RLE_offset_pair
	.uleb128 .Ltmp15-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp16-.Lfunc_begin0          #   ending offset
	.int8	4                               # DW_RLE_offset_pair
	.uleb128 .Ltmp17-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp18-.Lfunc_begin0          #   ending offset
	.int8	4                               # DW_RLE_offset_pair
	.uleb128 .Ltmp30-.Lfunc_begin0          #   starting offset
	.uleb128 .Ltmp32-.Lfunc_begin0          #   ending offset
	.int8	0                               # DW_RLE_end_of_list
.Ldebug_ranges2:
	.int8	3                               # DW_RLE_startx_length
	.int8	0                               #   start index
	.uleb128 .Lfunc_end0-.Lfunc_begin0      #   length
	.int8	3                               # DW_RLE_startx_length
	.int8	1                               #   start index
	.uleb128 .Lfunc_end1-.Lfunc_begin1      #   length
	.int8	0                               # DW_RLE_end_of_list
.Ldebug_list_header_end1:
	.section	.debug_str_offsets,"",@
	.int32	52                              # Length of String Offsets Set
	.int16	5
	.int16	0
.Lstr_offsets_base0:
	.section	.debug_str,"S",@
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
	.asciz	"n"                             # string offset=126
.Linfo_string9:
	.asciz	"t"                             # string offset=128
.Linfo_string10:
	.asciz	"i"                             # string offset=130
.Linfo_string11:
	.asciz	"v"                             # string offset=132
	.section	.debug_str_offsets,"",@
	.int32	.Linfo_string0
	.int32	.Linfo_string1
	.int32	.Linfo_string2
	.int32	.Linfo_string3
	.int32	.Linfo_string4
	.int32	.Linfo_string5
	.int32	.Linfo_string6
	.int32	.Linfo_string7
	.int32	.Linfo_string8
	.int32	.Linfo_string9
	.int32	.Linfo_string10
	.int32	.Linfo_string11
	.section	.debug_addr,"",@
	.int32	.Ldebug_addr_end0-.Ldebug_addr_start0 # Length of contribution
.Ldebug_addr_start0:
	.int16	5                               # DWARF version number
	.int8	4                               # Address size
	.int8	0                               # Segment selector size
.Laddr_table_base0:
	.int32	.Lfunc_begin0
	.int32	.Lfunc_begin1
.Ldebug_addr_end0:
	.ident	"Ubuntu clang version 18.1.3 (1ubuntu1)"
	.section	.custom_section.producers,"",@
	.int8	2
	.int8	8
	.ascii	"language"
	.int8	1
	.int8	3
	.ascii	"C11"
	.int8	0
	.int8	12
	.ascii	"processed-by"
	.int8	1
	.int8	12
	.ascii	"Ubuntu clang"
	.int8	17
	.ascii	"18.1.3 (1ubuntu1)"
	.section	.debug_addr,"",@
	.section	.custom_section.target_features,"",@
	.int8	2
	.int8	43
	.int8	15
	.ascii	"mutable-globals"
	.int8	43
	.int8	8
	.ascii	"sign-ext"
	.section	.debug_addr,"",@
	.section	.debug_line,"",@
.Lline_table_start0:
