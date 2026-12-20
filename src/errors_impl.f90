
!===============================================================================

submodule (syntran__errors_m) syntran__errors_impl_m

	implicit none

contains


!===============================================================================

module procedure err_pre
	! Coded prefix for a compile-time error, e.g. "Error[E42]: "
	pre = fg_bold_bright_red//'Error['//code//']'//fg_bold//': '
end procedure err_pre


!===============================================================================

module procedure err_rt_pre
	! Coded prefix for a runtime error, e.g. "Runtime error[R3]: "
	pre = fg_bold_bright_red//'Runtime error['//code//']'//fg_bold//': '
end procedure err_rt_pre


!===============================================================================

module procedure err_int_pre
	! Coded prefix for an internal "should never happen" error, e.g.
	! "Internal syntran error[I7]: "
	pre = fg_bold_bright_red//'Internal syntran error['//code//']'//fg_bold//': '
end procedure err_int_pre


!===============================================================================

module procedure warn_pre
	! Coded prefix for a warning, e.g. "Warning[W1]: "
	pre = fg_bold_yellow//'Warning['//code//']'//fg_bold//': '
end procedure warn_pre


!===============================================================================

module procedure err_int
	! Generic internal-error constructor for inline call sites (eval_*, vm_*,
	! value.f90, etc.) that don't have source context/span to underline.  Each
	! call site supplies its own unique code and message text
	err = err_int_pre(code)//msg//color_reset
end procedure err_int


!===============================================================================

module procedure err_rt
	! Generic runtime-error constructor for inline call sites.  Each call site
	! supplies its own unique code and message text
	err = err_rt_pre(code)//msg//color_reset
end procedure err_rt


!===============================================================================

function rt_line_of(context, pos) result(i)

	! Shared line-number lookup for src_loc_str()/rt_trace_snippet() below,
	! factored out of underline()'s identical maxloc trick.  Not part of the
	! parent module's interface -- a plain submodule-local helper, so it's
	! only reachable from procedures in this file

	type(text_context_t), intent(in) :: context
	integer, intent(in) :: pos
	integer :: i

	integer :: i1(1)

	i1 = maxloc(context%lines, context%lines <= pos)
	i = min(size(context%lines) - 1, max(1, i1(1)))

end function rt_line_of


!===============================================================================

module procedure register_src

	! Dedupe by (src_file, text): a module/include re-parsed on the parser's
	! second pass, or imported from two call sites, should not grow
	! src_registry again.  Each REPL line still gets its own entry since its
	! text differs even though src_file ("<stdin>") repeats across lines

	integer :: prev_id

	! src_registry is a bare `save` module variable (see its docstring in
	! errors.f90), never run through new_context_vector(), so %v starts
	! unallocated and %len_/%cap start undefined -- initialize both
	! registries on first use
	if (.not. allocated(src_registry%v)) src_registry = new_context_vector()
	if (src_registry_map%capacity <= 0) call src_registry_map%init(64)

	if (src_registry_map%get(context%src_file, prev_id)) then
		if (prev_id >= 1 .and. prev_id <= src_registry%len_) then
			if (src_registry%v(prev_id)%text == context%text) then
				id = prev_id
				return
			end if
		end if
	end if

	call src_registry%push(context)
	id = src_registry%len_
	call src_registry_map%set(context%src_file, id)

end procedure register_src


!===============================================================================

module procedure reset_src_registry

	! Reassigning src_registry its own fresh new_context_vector() frees the
	! old %v(:) (text_context_vector_t has no user-defined assignment, so
	! this is a plain structure assignment -- the old allocatable component
	! is deallocated before the new, empty one is assigned).  destroy()
	! zeroes src_registry_map%capacity, which doubles as the "uninitialized"
	! state register_src() already checks for, so the next register_src()
	! call reinitializes it lazily, same as on first use ever
	src_registry = new_context_vector()
	call src_registry_map%destroy()

end procedure reset_src_registry


!===============================================================================

module procedure src_loc_str

	integer :: i

	str_ = ''
	if (src_id < 1 .or. src_id > src_registry%len_) return

	i = rt_line_of(src_registry%v(src_id), pos)
	str_ = src_registry%v(src_id)%src_file//':'//str(i)

end procedure src_loc_str


!===============================================================================

module procedure rt_trace_snippet

	! Rust-style "--> file:line:col" + source-line snippet, no carets (there's
	! no token span here, just one position).  Shares its line-lookup/
	! tab-handling/trailing-newline-trim logic with underline() below, minus
	! the caret-underline tail

	character(len = :), allocatable :: str_i, spaces, fg1, rst, col, text
	integer :: i, str_i_len, start, last

	str_ = ''
	if (src_id < 1 .or. src_id > src_registry%len_) return

	associate (context => src_registry%v(src_id))

		i = rt_line_of(context, pos)

		str_i = str(i)
		str_i_len = len(str_i)
		spaces = repeat(' ', str_i_len + 2)

		start = context%lines(i)
		last  = context%lines(i+1) - 1

		do while (last > start .and. (context%text(last:last) == line_feed .or. &
		          context%text(last:last) == carriage_return))
			last = last - 1
		end do

		text = tabs2spaces(context%text(start: last))
		col  = str(pos - context%lines(i) + 1)

		fg1 = fg_bright_cyan
		rst = color_reset

		str_ = line_feed//fg1//spaces(2:)//"--> "//rst//context%src_file &
			//":"//str_i//":"//col//line_feed &
			//fg1//     spaces//"| "//line_feed &
			//fg1//" "//str_i//" | "//rst//text//line_feed &
			//fg1//     spaces//"| "//color_reset

	end associate

end procedure rt_trace_snippet


!===============================================================================

module procedure get_all_error_codes
	! Every error/warning code in the registry.  Used by the error-code unit
	! test to check uniqueness and format.  Keep this in sync with the
	! `parameter` declarations above
	codes = new_string_vector()
	call codes%push(EC_BAD_I32)
	call codes%push(EC_BAD_I64)
	call codes%push(EC_BAD_HEX32)
	call codes%push(EC_BAD_HEX64)
	call codes%push(EC_BAD_OCT32)
	call codes%push(EC_BAD_OCT64)
	call codes%push(EC_BAD_BIN32)
	call codes%push(EC_BAD_BIN64)
	call codes%push(EC_BAD_EXPR)
	call codes%push(EC_UNTERMINATED_STR)
	call codes%push(EC_UNTERMINATED_RAW_STR)
	call codes%push(EC_ARRAY_STRUCT_SLICE)
	call codes%push(EC_STRUCT_ARRAY_SLICE)
	call codes%push(EC_NON_INT_SUBSCRIPT)
	call codes%push(EC_BAD_F32)
	call codes%push(EC_BAD_F64)
	call codes%push(EC_BAD_TYPE)
	call codes%push(EC_BAD_TYPE_SUFFIX)
	call codes%push(EC_UNEXPECTED_CHAR)
	call codes%push(EC_UNEXPECTED_TOKEN)
	call codes%push(EC_VOID_ASSIGN)
	call codes%push(EC_REDECLARE_VAR)
	call codes%push(EC_REDECLARE_MEM)
	call codes%push(EC_REDECLARE_FN)
	call codes%push(EC_REDECLARE_INTR_FN)
	call codes%push(EC_REDECLARE_STRUCT)
	call codes%push(EC_REDECLARE_PRIMITIVE)
	call codes%push(EC_UNDECLARE_VAR)
	call codes%push(EC_UNDECLARE_FN)
	call codes%push(EC_STD_ONLY_FN)
	call codes%push(EC_NO_RETURN)
	call codes%push(EC_MISSING_RETURN)
	call codes%push(EC_BAD_ARG_COUNT)
	call codes%push(EC_TOO_FEW_ARGS)
	call codes%push(EC_TOO_MANY_ARGS)
	call codes%push(EC_BAD_SUB_COUNT)
	call codes%push(EC_BAD_SUB_RANK)
	call codes%push(EC_EMPTY_STEP)
	call codes%push(EC_SCALAR_SUBSCRIPT)
	call codes%push(EC_BAD_CAT_RANK)
	call codes%push(EC_BAD_RET_TYPE)
	call codes%push(EC_BAD_ARG_TYPE)
	call codes%push(EC_BAD_ARG_VAL)
	call codes%push(EC_BAD_ARG_REF)
	call codes%push(EC_NON_NAME_REF)
	call codes%push(EC_SUB_REF)
	call codes%push(EC_BAD_ARG_RANK)
	call codes%push(EC_BINARY_TYPES)
	call codes%push(EC_BINARY_RANKS)
	call codes%push(EC_UNARY_TYPES)
	call codes%push(EC_NON_ARRAY_LOOP)
	call codes%push(EC_NON_BOOL_CONDITION)
	call codes%push(EC_NON_FLOAT_LEN_RANGE)
	call codes%push(EC_NON_INT_LEN)
	call codes%push(EC_BOUND_TYPE_MISMATCH)
	call codes%push(EC_NON_NUM_RANGE)
	call codes%push(EC_NON_SCA_VAL)
	call codes%push(EC_NON_INT_RANGE)
	call codes%push(EC_HET_ARRAY)
	call codes%push(EC_UNSET_MEMBER)
	call codes%push(EC_RESET_MEMBER)
	call codes%push(EC_NON_STRUCT_DOT)
	call codes%push(EC_BAD_MEMBER_NAME)
	call codes%push(EC_BAD_MEMBER_NAME_SHORT)
	call codes%push(EC_BAD_MEMBER_TYPE)
	call codes%push(EC_INC_404)
	call codes%push(EC_INC_READ)
	call codes%push(EC_MOD_404)
	call codes%push(EC_MOD_READ)
	call codes%push(EC_CIRCULAR_IMPORT)
	call codes%push(EC_DUPLICATE_IMPORT)
	call codes%push(EC_MOD_HYPHEN)
	call codes%push(EC_MOD_KEYWORD)
	call codes%push(EC_MOD_RESERVED_STD)
	call codes%push(EC_MOD_SPACE)
	call codes%push(EC_ALIAS_KEYWORD)
	call codes%push(EC_ALIAS_RESERVED_STD)
	call codes%push(EC_ALIAS_HYPHEN)
	call codes%push(EC_ALIAS_SPACE)
	call codes%push(EC_ALIAS_WITH_DOUBLECOLON)
	call codes%push(EC_404)
	call codes%push(EC_IMMUTABLE_VAR)
	call codes%push(EC_CONST_ASSIGN)
	call codes%push(EC_MUTABLE_METHOD_ON_TEMP)
	call codes%push(EC_MEMBER_METHOD_CLASH)
	call codes%push(EC_MODULE_RETURN)
	call codes%push(EC_FN_PTR_UNSUPPORTED)
	call codes%push(EC_NOT_CALLABLE)
	call codes%push(EC_FN_PTR_ARRAY)
	call codes%push(EC_FN_PTR_STRUCT_MEMBER)
	call codes%push(EC_VOID_ARG)
	call codes%push(EC_REDECLARE_ENUM)
	call codes%push(EC_REDECLARE_VARIANT)
	call codes%push(EC_UNKNOWN_VARIANT)
	call codes%push(EC_DUPLICATE_ENUM_VALUE)
	call codes%push(EC_ENUM_CAST_RANGE)
	call codes%push(EC_ENUM_INDEX)
	call codes%push(EC_VAR_TYPE_CLASH)
	call codes%push(EC_ENUM_NAME_VALUE)
	call codes%push(EC_BAD_FILE_MEMBER)
	call codes%push(EC_READONLY_FILE_MEMBER)
	call codes%push(EC_EXPL_ARRAY_SIZE)
	call codes%push(EC_NON_INT_SIZE)
	call codes%push(EC_FLOAT_INT_SUFFIX)
	call codes%push(EC_REF_TYPE)
	call codes%push(EC_MISSING_FN_KW)
	call codes%push(EC_BAD_SWITCH_TYPE)
	call codes%push(EC_BAD_CASE_TYPE)
	call codes%push(EC_DUP_DEFAULT)
	call codes%push(EC_BAD_CASE_RANGE_TYPE)
	call codes%push(EC_COMPOUND_SUBSTR)
	call codes%push(EC_FN_MISSING_PARENS)
	call codes%push(EC_MISSING_LET_EQUALS)
	call codes%push(EC_MISSING_LET_NAME)
	call codes%push(EC_TRANSPILE_UNSUPPORTED)
	call codes%push(EC_REF_ALIAS)
	call codes%push(EC_FORMAT_NOT_LITERAL)
	call codes%push(EC_BAD_FORMAT)
	call codes%push(EC_FORMAT_TYPE)
	call codes%push(EC_FORMAT_COUNT)
	call codes%push(EC_RESHAPE_SHAPE_LIT)
	call codes%push(EC_STD_UNKNOWN_NAME)
	call codes%push(EC_MOD_IMPORT_NAME)
	call codes%push(EC_FILE_ARRAY)
	call codes%push(EC_TYPED_ARRAY_SIZE)
	call codes%push(EC_INFINITE_STRUCT)
	call codes%push(EC_BAD_OPTIONAL)
	call codes%push(EC_NULL_ARRAY)
	call codes%push(EC_UNTYPED_NULL)
	call codes%push(EC_NATIVE_UNSUPPORTED)
	call codes%push(EC_MOVE_NOT_VAR)
	call codes%push(EC_BREAK_OUTSIDE_LOOP)
	call codes%push(EC_IF_EXPR_NO_ELSE)
	call codes%push(EC_IF_EXPR_TYPES)
	call codes%push(EC_NAME_OF_NOT_NAME)
	call codes%push(EC_TYPE_OF_LET)
	call codes%push(IC_EVAL_UNARY_TYPE)
	call codes%push(IC_EVAL_BINARY_TYPES)
	call codes%push(IC_EVAL_LEN_ARRAY)
	call codes%push(IC_EVAL_UNARY_OP)
	call codes%push(IC_EVAL_NODE)
	call codes%push(IC_EVAL_BINARY_OP)
	call codes%push(IC_UNIT_STEP_TYPE)
	call codes%push(IC_FOR_STEP_ZERO)
	call codes%push(IC_FOR_STEP_ZERO_F)
	call codes%push(IC_STEP_ARRAY_TYPE)
	call codes%push(IC_BOUND_LEN_TYPE)
	call codes%push(IC_FOR_ARRAY_KIND)
	call codes%push(IC_STR_CHAR_SUBSCRIPT)
	call codes%push(IC_ARRAY_STEP_ZERO)
	call codes%push(IC_ARRAY_STEP_ZERO_F)
	call codes%push(IC_UNEXPECTED_ARRAY_KIND)
	call codes%push(IC_ALLOC_ARRAY_TYPE)
	call codes%push(IC_ARRAY_TYPE_NOT_IMPL)
	call codes%push(IC_UNEXPECTED_ASSIGN_OP)
	call codes%push(IC_SUBSCRIPT_STEP_ZERO)
	call codes%push(IC_BAD_ARRAY_SUBSCRIPT_TYPE)
	call codes%push(IC_EVAL_SUBSCRIPT_KIND)
	call codes%push(IC_BAD_ARRAY_VAL_TYPE)
	call codes%push(IC_UNKNOWN_NAME_EXPR_TYPE)
	call codes%push(IC_BAD_TYPE_EXPECT_ARRAY)
	call codes%push(IC_UNEXPECTED_USER_FN)
	call codes%push(IC_FN_END_REACHED)
	call codes%push(IC_UNEXPECTED_INTR_FN)
	call codes%push(IC_PUSH_ARRAY_TYPE)
	call codes%push(IC_TRIM_ARRAY_TYPE)
	call codes%push(IC_CONVERT_F32)
	call codes%push(IC_CONVERT_F64)
	call codes%push(IC_CONVERT_I32)
	call codes%push(IC_CONVERT_I32_ARR)
	call codes%push(IC_CONVERT_I64)
	call codes%push(IC_CONVERT_I64_ARR)
	call codes%push(IC_SCOPE_STACK_EMPTY)
	call codes%push(IC_UNREACHABLE_STRUCT_LOOKUP)
	call codes%push(IC_CONVERT_F32_ARR)
	call codes%push(IC_CONVERT_F64_ARR)
	call codes%push(IC_TRANSPOSE_ARRAY_TYPE)
	call codes%push(IC_FILE_MEMBER)
	call codes%push(IC_MISSING_RECV_SLOTS)
	call codes%push(RC_MATMUL_DIM)
	call codes%push(RC_PARSE_I32)
	call codes%push(RC_PARSE_I64)
	call codes%push(RC_PARSE_F32)
	call codes%push(RC_PARSE_F64)
	call codes%push(RC_BAD_FILE_MODE)
	call codes%push(RC_FILE_RW_MODE)
	call codes%push(RC_OPEN_FILE)
	call codes%push(RC_READLN_NOT_OPEN)
	call codes%push(RC_READLN_NOT_READ_MODE)
	call codes%push(RC_READLN_FAIL)
	call codes%push(RC_WRITELN_NOT_OPEN)
	call codes%push(RC_WRITELN_NOT_WRITE_MODE)
	call codes%push(RC_EOF_NOT_OPEN)
	call codes%push(RC_EOF_NOT_READ_MODE)
	call codes%push(RC_CLOSE_NOT_OPEN)
	call codes%push(RC_SIZE_RANK_MISMATCH)
	call codes%push(RC_TRANSPOSE_RANK)
	call codes%push(RC_RESHAPE_MISMATCH)
	call codes%push(RC_BAD_SUBSCRIPT_KIND)
	call codes%push(RC_ARRAY_SIZE_MISMATCH)
	call codes%push(RC_STRUCT_ARRAY_SLICE)
	call codes%push(RC_FOR_STEP_ZERO)
	call codes%push(RC_FOR_STEP_ZERO_F)
	call codes%push(RC_ARRAY_STEP_ZERO)
	call codes%push(RC_ARRAY_STEP_ZERO_F)
	call codes%push(RC_SUBSCRIPT_STEP_ZERO)
	call codes%push(RC_CLOSE_STANDARD)
	call codes%push(RC_GETENV_UNSET)
	call codes%push(RC_WRITELN_FAIL)
	call codes%push(RC_CLOSE_FAIL)
	call codes%push(RC_ENUM_CAST_RANGE)
	call codes%push(RC_SUBSCRIPT_OOB)
	call codes%push(RC_REDUCE_DIM_RANGE)
	call codes%push(RC_MASK_SHAPE_MISMATCH)
	call codes%push(RC_MINMAX_EMPTY)
	call codes%push(RC_BINOP_SHAPE_MISMATCH)
	call codes%push(RC_DOT_SIZE_MISMATCH)
	call codes%push(RC_REPEAT_NEGATIVE)
	call codes%push(RC_SOLVE_SHAPE)
	call codes%push(RC_SOLVE_SINGULAR)
	call codes%push(RC_LU_BAD_PIVOTS)
	call codes%push(RC_BINARY_TEXT_OP)
	call codes%push(RC_READ_FAIL)
	call codes%push(RC_BINARY_WRITE_TYPE)
	call codes%push(RC_PARSE_BOOL)
	call codes%push(RC_NULL_MEMBER)
	call codes%push(RC_BAD_ARRAY_SIZE)
	call codes%push(RC_CAST_STR_LEN)
	call codes%push(RC_REPEAT_TOO_LONG)
	call codes%push(WC_MISSING_RETURN)
end procedure get_all_error_codes


!===============================================================================

module procedure err_bad_i32

	err = err_pre(EC_BAD_I32)//'bad i32 integer `'//num &
		//'` does not fit in 32 bits' &
		//underline(context, span) &
		//' bad integer'//color_reset

end procedure err_bad_i32


!===============================================================================

module procedure err_bad_i64

	err = err_pre(EC_BAD_I64)//'bad i64 integer `'//num &
		//'` does not fit in 64 bits' &
		//underline(context, span) &
		//' bad integer'//color_reset

end procedure err_bad_i64


!===============================================================================

module procedure err_bad_hex32

	err = err_pre(EC_BAD_HEX32)//'bad hexadecimal integer `'//num &
		//'` does not fit in 32 bits' &
		//underline(context, span) &
		//' bad hex integer'//color_reset

end procedure err_bad_hex32


!===============================================================================

module procedure err_bad_hex64

	err = err_pre(EC_BAD_HEX64)//'bad hexadecimal integer `'//num &
		//'` does not fit in 64 bits' &
		//underline(context, span) &
		//' bad hex integer'//color_reset

end procedure err_bad_hex64


!===============================================================================

module procedure err_bad_oct32

	err = err_pre(EC_BAD_OCT32)//'bad octal integer `'//num &
		//'` does not fit in 32 bits' &
		//underline(context, span) &
		//' bad octal integer'//color_reset

end procedure err_bad_oct32


!===============================================================================

module procedure err_bad_oct64

	err = err_pre(EC_BAD_OCT64)//'bad octal integer `'//num &
		//'` does not fit in 64 bits' &
		//underline(context, span) &
		//' bad octal integer'//color_reset

end procedure err_bad_oct64


!===============================================================================

module procedure err_bad_bin32

	err = err_pre(EC_BAD_BIN32)//'bad binary integer `'//num &
		//'` does not fit in 32 bits' &
		//underline(context, span) &
		//' bad binary integer'//color_reset

end procedure err_bad_bin32


!===============================================================================

module procedure err_bad_bin64

	err = err_pre(EC_BAD_BIN64)//'bad binary integer `'//num &
		//'` does not fit in 64 bits' &
		//underline(context, span) &
		//' bad binary integer'//color_reset

end procedure err_bad_bin64


!===============================================================================

module procedure err_bad_expr

	err = err_pre(EC_BAD_EXPR)//'bad expression.  ' &
		//'Expression statements are only allowed in the REPL.  ' &
		//'Use `println()` to log its value' &
		//underline(context, span) &
		//' bad expression statement'//color_reset

end procedure err_bad_expr


!===============================================================================

module procedure err_unterminated_str

	err = err_pre(EC_UNTERMINATED_STR)//'unterminated str literal `'//str_ &
		//'`' &
		//underline(context, span) &
		//' unterminated str'//color_reset

end procedure err_unterminated_str


!===============================================================================

module procedure err_unterminated_raw_str

	err = err_pre(EC_UNTERMINATED_RAW_STR)//'unterminated raw str literal `'//str_ &
		//'`' &
		//underline(context, span) &
		//' unterminated raw str'//color_reset

end procedure err_unterminated_raw_str


!===============================================================================

module procedure err_array_struct_slice


	err = err_pre(EC_ARRAY_STRUCT_SLICE) &
		//'slices are not implemented for arrays of structs, on array `' &
		//array//'`' &
		//underline(context, span) &
		//" slice subscript not implemented"//color_reset

end procedure err_array_struct_slice


!===============================================================================

module procedure err_struct_array_slice

	err = err_pre(EC_STRUCT_ARRAY_SLICE)//'slices are not implemented for structs of arrays.  ' &
		//'Only scalar subscripts can be used here' &
		//underline(context, span) &
		//' slice subscript not implemented'//color_reset

end procedure err_struct_array_slice


!===============================================================================

module procedure err_non_int_subscript

	err = err_pre(EC_NON_INT_SUBSCRIPT)//'array subscript `'//subscript &
		//'` is not an integer' &
		//underline(context, span) &
		//' non-integer subscript'//color_reset

end procedure err_non_int_subscript


!===============================================================================

module procedure err_bad_f32

	err = err_pre(EC_BAD_F32)//'bad f32 number `'//num//'`' &
		//underline(context, span) &
		//' bad real number'//color_reset

end procedure err_bad_f32


!===============================================================================

module procedure err_bad_f64

	err = err_pre(EC_BAD_F64)//'bad f64 number `'//num//'`' &
		//underline(context, span) &
		//' bad real number'//color_reset

end procedure err_bad_f64


!===============================================================================

module procedure err_bad_type


	err = err_pre(EC_BAD_TYPE)//'bad type annotation `'//type//'`' &
		//underline(context, span) &
		//' bad type'//color_reset

	if (present(suggest)) then
		if (len(suggest) > 0) then
			err = err//line_feed &
				//fg_bright_green//"help"//color_reset &
				//": did you mean `" &
				//fg_bright_green//suggest//color_reset//"`?"
		end if
	end if

end procedure err_bad_type


!===============================================================================

module procedure err_bad_type_suffix


	err = err_pre(EC_BAD_TYPE_SUFFIX)//'bad literal type suffix `'//type//'` after ' &
		//literal_kind//' literal' &
		//underline(context, span) &
		//' bad type suffix'//color_reset

	if (present(allowed)) then
		err = err//line_feed &
			//fg_bright_green//"help"//color_reset &
			//": valid suffixes after a "//literal_kind//" literal are " &
			//allowed
	end if

end procedure err_bad_type_suffix


!===============================================================================

module procedure err_float_int_suffix

	err = err_pre(EC_FLOAT_INT_SUFFIX)//'integer type suffix `'//type &
		//'` on float literal `'//num//'`' &
		//underline(context, span) &
		//' float literal with int suffix'//color_reset

end procedure err_float_int_suffix


!===============================================================================

module procedure err_ref_type

	err = err_pre(EC_REF_TYPE)//'`&` reference not allowed in this type annotation' &
		//underline(context, span) &
		//' reference type'//color_reset &
		//line_feed &
		//fg_bright_green//"help"//color_reset &
		//": references are only allowed on fn parameters"

end procedure err_ref_type


!===============================================================================

module procedure err_missing_fn_kw

	err = err_pre(EC_MISSING_FN_KW)//'function declaration is missing the `fn` keyword' &
		//underline(context, span) &
		//' expected `fn` before this function name'//color_reset &
		//line_feed &
		//fg_bright_green//"help"//color_reset &
		//": declarations must start with `fn`, e.g. `fn "//name//"(...)`"

end procedure err_missing_fn_kw


!===============================================================================

module procedure err_bad_switch_type

	err = err_pre(EC_BAD_SWITCH_TYPE) &
		//'subject `'//trimw(subject)//'` of switch-statement has type ' &
		//type//', which cannot be matched by equality' &
		//underline(context, span) &
		//" bad switch subject type"//color_reset

end procedure err_bad_switch_type


!===============================================================================

module procedure err_bad_case_type

	err = err_pre(EC_BAD_CASE_TYPE) &
		//'case value `'//trimw(value)//'` has type '//case_type &
		//', which cannot be compared to the switch subject''s type ' &
		//switch_type &
		//underline(context, span) &
		//" bad case value type"//color_reset

end procedure err_bad_case_type


!===============================================================================

module procedure err_dup_default

	err = err_pre(EC_DUP_DEFAULT)//'switch-statement has more than one `default` arm' &
		//underline(context, span) &
		//" duplicate default arm"//color_reset

end procedure err_dup_default

!===============================================================================

module procedure err_bad_case_range_type

	err = err_pre(EC_BAD_CASE_RANGE_TYPE) &
		//'range bound `'//trimw(bound)//'` has type '//bound_type &
		//', which cannot be ordered against the switch subject''s type ' &
		//switch_type &
		//underline(context, span) &
		//" bad case range bound type"//color_reset

end procedure err_bad_case_range_type

!===============================================================================

module procedure err_compound_substr

	err = err_pre(EC_COMPOUND_SUBSTR) &
		//'compound operator `'//op//'` cannot be used on a character subscript ' &
		//'or substring, since it cannot change the string''s length' &
		//underline(context, span) &
		//" invalid compound substring assignment"//color_reset

end procedure err_compound_substr

!===============================================================================

module procedure err_unexpected_char

	err = err_pre(EC_UNEXPECTED_CHAR) &
		//"unexpected character `"//c//"`"//underline(context, span) &
		//" unexpected character"//color_reset

end procedure err_unexpected_char


!===============================================================================

module procedure err_unexpected_token

	! `got` and `expect` are already fully formatted by the caller (got_desc()/
	! expect_desc() in parse_misc.f90), e.g. "`4`"/"an identifier"/
	! "end of input", so they aren't quoted again here.  `label` is the text
	! next to the caret, which the caller picks because it also picks the span
	err = err_pre(EC_UNEXPECTED_TOKEN) &
		//'expected '//expect//', found '//got &
		//underline(context, span)//" "//label//color_reset

end procedure err_unexpected_token


!===============================================================================

module procedure err_void_assign

	err = err_pre(EC_VOID_ASSIGN) &
		//'variable `'//var//'` cannot be initialized to void type' &
		//underline(context, span)//" void RHS type"//color_reset

end procedure err_void_assign


!===============================================================================

module procedure err_redeclare_var

	err = err_pre(EC_REDECLARE_VAR) &
		//'variable `'//var//'` has already been declared in this scope' &
		//underline(context, span)//" variable already declared"//color_reset

end procedure err_redeclare_var


!===============================================================================

module procedure err_immutable_var

	err = err_pre(EC_IMMUTABLE_VAR) &
		//'`'//var//'` is constant' &
		//underline(context, span)//" cannot assign to std:: constant"//color_reset

end procedure err_immutable_var


!===============================================================================

module procedure err_const_assign

	err = err_pre(EC_CONST_ASSIGN) &
		//'`'//var//'` is declared const' &
		//underline(context, span)//" cannot assign to const variable"//color_reset

end procedure err_const_assign


!===============================================================================

module procedure err_mutable_method_on_temp

	err = err_pre(EC_MUTABLE_METHOD_ON_TEMP) &
		//'cannot call mutable method `'//method//'` on a temporary value' &
		//underline(context, span)//" add `const` to the method declaration"//color_reset

end procedure err_mutable_method_on_temp


!===============================================================================

module procedure err_member_method_clash

	err = err_pre(EC_MEMBER_METHOD_CLASH) &
		//'method `'//name//'` conflicts with a member of the same name in struct `' &
		//struct_name//'`' &
		//underline(context, span)//" name already used by a member"//color_reset

end procedure err_member_method_clash


!===============================================================================

module procedure err_redeclare_mem

	err = err_pre(EC_REDECLARE_MEM) &
		//'member `'//var//'` has already been declared in this struct' &
		//underline(context, span)//" member already declared"//color_reset

end procedure err_redeclare_mem


!===============================================================================

module procedure err_redeclare_fn

	err = err_pre(EC_REDECLARE_FN) &
		//'function `'//fn//'` has already been declared' &
		//underline(context, span)//" function already declared"//color_reset

end procedure err_redeclare_fn


module procedure err_redeclare_intr_fn

	err = err_pre(EC_REDECLARE_INTR_FN) &
		//'function `'//fn//'` is already a built-in function' &
		//underline(context, span)//" function already exists"//color_reset

end procedure err_redeclare_intr_fn


!===============================================================================

module procedure err_redeclare_struct

	err = err_pre(EC_REDECLARE_STRUCT) &
		//'struct `'//struct//'` has already been declared' &
		//underline(context, span)//" struct already declared"//color_reset

end procedure err_redeclare_struct


!===============================================================================

module procedure err_redeclare_enum

	err = err_pre(EC_REDECLARE_ENUM) &
		//'enum `'//enum//'` has already been declared' &
		//underline(context, span)//" enum already declared"//color_reset

end procedure err_redeclare_enum


!===============================================================================

module procedure err_redeclare_variant

	err = err_pre(EC_REDECLARE_VARIANT) &
		//'variant `'//variant//'` has already been declared in this enum' &
		//underline(context, span)//" variant already declared"//color_reset

end procedure err_redeclare_variant


!===============================================================================

module procedure err_duplicate_enum_value


	err = err_pre(EC_DUPLICATE_ENUM_VALUE) &
		//'variant `'//variant//'` reuses value '//str(value) &
		//', already assigned to `'//other//'`' &
		//underline(context, span)//" duplicate enum value" &
		//color_reset &
		//line_feed &
		//fg_bright_green//"help"//color_reset &
		//": only explicitly-valued variants may share a value; " &
		//"assign `"//variant//"` an explicit value to alias `"//other//"`"

end procedure err_duplicate_enum_value


!===============================================================================

module procedure err_unknown_variant


	err = err_pre(EC_UNKNOWN_VARIANT) &
		//'variant `'//variant//'` does not exist in enum `'//enum//'`' &
		//underline(context, span) &
		//" unknown variant"//color_reset

	if (present(suggest)) then
		if (len(suggest) > 0) then
			err = err//line_feed &
				//fg_bright_green//"help"//color_reset &
				//": did you mean `" &
				//fg_bright_green//suggest//color_reset//"`?"
		end if
	end if

end procedure err_unknown_variant


!===============================================================================

module procedure err_enum_cast_range


	err = err_pre(EC_ENUM_CAST_RANGE) &
		//'no variant with value '//str(value)//' in enum `'//enum//'`' &
		//underline(context, span) &
		//" out-of-range enum cast"//color_reset

end procedure err_enum_cast_range


!===============================================================================

module procedure err_enum_index


	err = err_pre(EC_ENUM_INDEX) &
		//'cannot index enum type `'//enum//'`' &
		//underline(context, span) &
		//" enum type is not subscriptable"//color_reset &
		//line_feed &
		//fg_bright_green//"help"//color_reset &
		//": use `"//enum//"(ordinal)` to cast an integer ordinal to a variant"

end procedure err_enum_index


!===============================================================================

module procedure err_enum_name_value


	err = err_pre(EC_ENUM_NAME_VALUE) &
		//'enum type `'//enum//'` cannot be used as a value' &
		//underline(context, span) &
		//" enum type is not a value"//color_reset &
		//line_feed &
		//fg_bright_green//"help"//color_reset &
		//": a bare enum name is only valid as a `for` iterable or an " &
		//"argument to size()/str()/println()"

end procedure err_enum_name_value


!===============================================================================

module procedure err_redeclare_primitive

	err = err_pre(EC_REDECLARE_PRIMITIVE) &
		//'struct name `'//struct//'` is reserved for a primitive type' &
		//underline(context, span)//" cannot redeclare primitives"//color_reset

end procedure err_redeclare_primitive


!===============================================================================

module procedure err_var_type_clash

	character(len = :), allocatable :: article

	article = "a"
	if (type_kind == "enum") article = "an"

	err = err_pre(EC_VAR_TYPE_CLASH) &
		//'variable `'//var//'` conflicts with the '//type_kind &
		//' of the same name' &
		//underline(context, span)//" name already used by "//article &
		//" "//type_kind &
		//color_reset

end procedure err_var_type_clash


!===============================================================================

module procedure err_undeclare_var


	err = err_pre(EC_UNDECLARE_VAR) &
		//'variable `'//var//'` has not been declared in this scope' &
		//underline(context, span)//" variable undeclared"//color_reset

	if (present(suggest)) then
		if (len(suggest) > 0) then
			err = err//line_feed &
				//fg_bright_green//"help"//color_reset &
				//": did you mean `" &
				//fg_bright_green//suggest//color_reset//"`?"
		end if
	end if

end procedure err_undeclare_var


!===============================================================================

module procedure err_undeclare_fn


	err = err_pre(EC_UNDECLARE_FN) &
		//'function `'//fn//'` has not been defined' &
		//underline(context, span)//" undefined function"//color_reset

	if (present(suggest)) then
		if (len(suggest) > 0) then
			err = err//line_feed &
				//fg_bright_green//"help"//color_reset &
				//": did you mean `" &
				//fg_bright_green//suggest//color_reset//"`?"
		end if
	end if

	if (present(module_prefix)) then
		err = err//line_feed &
			//fg_bright_green//"help"//color_reset &
			//": did you `use` module `"//fg_bright_green//module_prefix//color_reset//"`?"
	end if

end procedure err_undeclare_fn


!===============================================================================

module procedure err_std_only_fn

	err = err_pre(EC_STD_ONLY_FN) &
		//'function `'//fn//'` must be called with std:: prefix (use `std::'//fn//'()`)' &
		//underline(context, span)//" requires std:: prefix"//color_reset

end procedure err_std_only_fn


!===============================================================================

module procedure err_no_return

	err = err_pre(EC_NO_RETURN) &
		//'function `'//fn//'` does not have any return statements' &
		//underline(context, span)//" function without returns"//color_reset

end procedure err_no_return


module procedure err_module_return

	err = err_pre(EC_MODULE_RETURN) &
		//'`return` is not allowed at the top level of an imported module' &
		//underline(context, span)//" move it into a function"//color_reset

end procedure err_module_return


!===============================================================================

module procedure err_fn_ptr_unsupported

	! Usually this is really a call that is missing its parens, e.g. `len s`
	! or `println;`, so lead with that and demote the fn-pointer explanation
	! to a note
	err = err_pre(EC_FN_PTR_UNSUPPORTED) &
		//'missing parentheses after function `'//fn//'`' &
		//underline(context, span)//" add `(...)` to call it"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": to call it, write `"//fg_bright_green//fn//"(...)"//color_reset//"`" &
		//line_feed//fg_bright_green//"note"//color_reset &
		//": `"//fn//"` cannot be used as a function pointer: "//reason

end procedure err_fn_ptr_unsupported

!===============================================================================

module procedure err_fn_missing_parens

	err = err_pre(EC_FN_MISSING_PARENS) &
		//'missing parentheses after function `'//fn//'`' &
		//underline(context, span)//" add `(...)` to call it"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": to call it, write `"//fg_bright_green//fn//"(...)"//color_reset//"`"

end procedure err_fn_missing_parens


!===============================================================================

module procedure err_missing_let_equals

	! `is_blank`: nothing at all follows the name, e.g. `let x;`.
	! `has_type_annotation`: a `: type` follows the name, e.g. `let x: i32 = 4;`
	! -- types are inferred in syntran, so that annotation is never valid

	if (is_blank) then
		err = err_pre(EC_MISSING_LET_EQUALS) &
			//'variable `'//name//'` must be initialized' &
			//underline(context, span)//" missing initializer"//color_reset
	else
		err = err_pre(EC_MISSING_LET_EQUALS) &
			//'expected `=` in declaration of variable `'//name//'`' &
			//underline(context, span)//" expected `=` before this"//color_reset
	end if

	err = err &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": declare variables like `"//fg_bright_green//keyword//" "//name &
		//" = <value>;"//color_reset//"`"

	if (has_type_annotation) then
		err = err &
			//line_feed//fg_bright_green//"note"//color_reset &
			//": types are inferred in syntran -- remove the `: type` annotation"
	end if

end procedure err_missing_let_equals


!===============================================================================

module procedure err_missing_let_name

	err = err_pre(EC_MISSING_LET_NAME) &
		//'expected a variable name after `'//keyword//'`' &
		//underline(context, span)//" expected an identifier here"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": declare a variable like `"//fg_bright_green//keyword &
		//" x = <value>;"//color_reset//"`"

end procedure err_missing_let_name


!===============================================================================

module procedure err_transpile_unsupported

	err = err_pre(EC_TRANSPILE_UNSUPPORTED) &
		//what//' is not supported by the Fortran transpiler yet' &
		//underline(context, span)//" unsupported" &
		//color_reset//line_feed//fg_bright_green//"help"//color_reset &
		//": run the program with the interpreter instead, i.e. without `--transpile`"

end procedure err_transpile_unsupported


!===============================================================================

module procedure err_ref_alias

	err = err_pre(EC_REF_ALIAS) &
		//'variable `'//var//'` is passed to `'//fn//'` by `&` reference ' &
		//'and also by another reference' &
		//underline(context, span)//" aliased reference"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": a mutable `&` reference can't alias another reference to the same " &
		//"variable.  Copy it first, e.g. `let t = "//var//";`"

end procedure err_ref_alias


!===============================================================================

module procedure err_format_not_literal

	err = err_pre(EC_FORMAT_NOT_LITERAL) &
		//'the format string of `'//fn//'()` is not a string literal' &
		//underline(context, span)//" not a literal"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": the format string is checked against the arguments when the program " &
		//"is parsed, so it must be written out as a string literal like " &
		//'`std::format("{:5}", x)`'

end procedure err_format_not_literal

!===============================================================================

module procedure err_bad_format

	err = err_pre(EC_BAD_FORMAT) &
		//'invalid format string: '//what &
		//underline(context, span)//" bad format string"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": a placeholder is `{}` or `{:spec}`, where spec is " &
		//"`[[fill]align][+][#][0][width][.precision][type]`.  Write `{{` and `}}` " &
		//"for literal braces"

end procedure err_bad_format

!===============================================================================

module procedure err_format_type

	err = err_pre(EC_FORMAT_TYPE) &
		//'format spec `'//spec//'` can not be used for a value of type `'//type_//'`' &
		//underline(context, span)//" value of type `"//type_//"`"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": "//why

end procedure err_format_type

!===============================================================================

module procedure err_format_count

	err = err_pre(EC_FORMAT_COUNT) &
		//'the format string has '//str(nspecs)//' placeholder(s), but '//str(nargs) &
		//' argument(s) were given' &
		//underline(context, span)//" wrong number of arguments"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": there must be exactly one argument for each `{}` or `{:spec}`"

end procedure err_format_count

!===============================================================================

module procedure err_reshape_shape_lit

	err = err_pre(EC_RESHAPE_SHAPE_LIT) &
		//'the shape argument of `std::reshape()` must be an array literal' &
		//underline(context, span)//" not an array literal"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": the number of dimensions of the result must be known at compile time, e.g. `[nx, ny]`"

end procedure err_reshape_shape_lit

!===============================================================================

module procedure err_std_unknown_name

	err = err_pre(EC_STD_UNKNOWN_NAME) &
		//'`std::'//name//'` is not a function in the standard library' &
		//underline(context, span)//" unknown std function"//color_reset

	if (present(suggest)) then
		if (len(suggest) > 0) then
			err = err//line_feed &
				//fg_bright_green//"help"//color_reset &
				//": did you mean `" &
				//fg_bright_green//suggest//color_reset//"`?"
		end if
	end if

end procedure err_std_unknown_name

!===============================================================================

module procedure err_mod_import_name

	err = err_pre(EC_MOD_IMPORT_NAME) &
		//'importing a single name from a module is not supported' &
		//underline(context, span)//" cannot import `"//name//"` alone"//color_reset &
		//line_feed//fg_bright_green//"help"//color_reset &
		//": use `"//fg_bright_green//"use "//module//"::*;"//color_reset &
		//"` to import every name, or `" &
		//fg_bright_green//"use "//module//";"//color_reset &
		//"` and call `"//module//"::"//name//"`"

end procedure err_mod_import_name

!===============================================================================

module procedure err_not_callable

	err = err_pre(EC_NOT_CALLABLE) &
		//'variable `'//var//'` of type `'//type//'` is not callable' &
		//underline(context, span)//" not a fn pointer"//color_reset

end procedure err_not_callable


!===============================================================================

module procedure err_fn_ptr_array

	err = err_pre(EC_FN_PTR_ARRAY) &
		//'array element `'//elem//'` is a fn pointer.  ' &
		//'Arrays of fn pointers are not supported' &
		//underline(context, span)//" fn pointer in array literal"//color_reset

end procedure err_fn_ptr_array

!===============================================================================

module procedure err_file_array

	err = err_pre(EC_FILE_ARRAY) &
		//'array element `'//elem//'` is a file.  ' &
		//'Arrays of files are not supported' &
		//underline(context, span)//" file in array literal"//color_reset

end procedure err_file_array


!===============================================================================

module procedure err_typed_array_size

	err = err_pre(EC_TYPED_ARRAY_SIZE) &
		//'size `'//size_text//'` of a type-name array literal is not zero.  ' &
		//'A type name has no value to fill an array with, so only ' &
		//'empty arrays like `[Node; 0]` are allowed' &
		//underline(context, span)//" size must be literal 0"//color_reset

end procedure err_typed_array_size

!===============================================================================

module procedure err_infinite_struct

	err = err_pre(EC_INFINITE_STRUCT) &
		//'struct `'//struct_name//'` contains itself through member `'//member//'`, ' &
		//'so it would have infinite size.  Make `'//member//'` optional like ' &
		//'`?Type`, or an array like `[Type; :]`, which can be empty' &
		//underline(context, span)//" recursive member"//color_reset

end procedure err_infinite_struct

!===============================================================================

module procedure err_null_array

	err = err_pre(EC_NULL_ARRAY) &
		//'array element is `null`.  ' &
		//'Arrays of optionals are not supported' &
		//underline(context, span)//" null in array literal"//color_reset

end procedure err_null_array

!===============================================================================

module procedure err_untyped_null

	err = err_pre(EC_UNTYPED_NULL) &
		//'`null` has no struct type, so variable `'//var//'` could never hold ' &
		//'anything else.  Only a `?Struct` member, parameter, or fn return ' &
		//'value can be null' &
		//underline(context, span)//" untyped null"//color_reset

end procedure err_untyped_null

!===============================================================================

module procedure err_move_not_var

	err = err_pre(EC_MOVE_NOT_VAR) &
		//'`std::move()` takes a plain variable or struct member, like `x` or ' &
		//'`v.data`, not a subscript or other expression, because it moves the ' &
		//'value out of the variable and leaves it empty' &
		//underline(context, span)//" not a variable"//color_reset

end procedure err_move_not_var

!===============================================================================

module procedure err_break_outside_loop

	err = err_pre(EC_BREAK_OUTSIDE_LOOP) &
		//"`"//keyword//"` in a fn has to be inside a `for` or `while` loop in that fn, because " &
		//"a fn body is not a block that it can leave early.  Use `return` to leave a fn" &
		//underline(context, span)//" not in a loop"//color_reset

end procedure err_break_outside_loop

!===============================================================================

module procedure err_if_expr_no_else

	err = err_pre(EC_IF_EXPR_NO_ELSE) &
		//"an `if` which is used as a value has to have an `else`" &
		//underline(context, span)//" missing `else`"//color_reset

end procedure err_if_expr_no_else

!===============================================================================

module procedure err_if_expr_types

	err = err_pre(EC_IF_EXPR_TYPES) &
		//"the branches of an `if` expression have types `"//if_type &
		//"` and `"//else_type//"`, but they must be the same non-void type" &
		//underline(context, span)//" bad branch type"//color_reset

end procedure err_if_expr_types

!===============================================================================

module procedure err_name_of_not_name

	err = err_pre(EC_NAME_OF_NOT_NAME) &
		//"`std::name_of()` takes a name, like a variable `x`, a member `p.x`, " &
		//"or a fn, struct, or enum, not a subscript or another expression" &
		//underline(context, span)//" not a name"//color_reset

end procedure err_name_of_not_name

!===============================================================================

module procedure err_type_of_let

	err = err_pre(EC_TYPE_OF_LET) &
		//"the arg of `std::type_of()` is never evaluated, so it can't declare a " &
		//"variable with `let`" &
		//underline(context, span)//" `let` is never run"//color_reset

end procedure err_type_of_let

!===============================================================================

module procedure err_native_unsupported

	err = err_pre(EC_NATIVE_UNSUPPORTED) &
		//what//' is not supported by the native backend yet' &
		//underline(context, span)//" unsupported" &
		//color_reset//line_feed//fg_bright_green//"help"//color_reset &
		//": run the program with the interpreter instead, i.e. without `--aot` or `--jit`"

end procedure err_native_unsupported

!===============================================================================

module procedure err_bad_optional

	err = err_pre(EC_BAD_OPTIONAL) &
		//'`?'//type_text//'` is not a valid optional type.  ' &
		//'Only a struct can be optional, like `?Node`, not an array, fn pointer, ' &
		//'or primitive type' &
		//underline(context, span)//" bad optional type"//color_reset

end procedure err_bad_optional

!===============================================================================

module procedure err_missing_return

	err = err_pre(EC_MISSING_RETURN) &
		//'not all code paths in function `'//fn//'` return' &
		//underline(context, span)//" function may not return on all paths" &
		//color_reset

end procedure err_missing_return


!===============================================================================

module procedure warn_missing_return

	warn = warn_pre(WC_MISSING_RETURN) &
		//'not all code paths in function `'//fn//'` return' &
		//underline(context, span)//" function may not return on all paths" &
		//color_reset

end procedure warn_missing_return


!===============================================================================

module procedure err_bad_arg_count
	character(len = :), allocatable :: argument_s


	if (expect == 1) then
		argument_s = 'argument'
	else
		argument_s = 'arguments'
	end if

	err = err_pre(EC_BAD_ARG_COUNT) &
		//'function `'//fn//'` requires '//str(expect) &
		//' '//argument_s//' but was given '//str(actual) &
		//underline(context, span)//" wrong argument count"//color_reset

end procedure err_bad_arg_count


!===============================================================================

module procedure err_too_few_args
	character(len = :), allocatable :: argument_s


	if (expect == 1) then
		argument_s = 'argument'
	else
		argument_s = 'arguments'
	end if

	err = err_pre(EC_TOO_FEW_ARGS) &
		//'variadic function `'//fn//'` requires at least '//str(expect) &
		//' '//argument_s//' but was given '//str(actual) &
		//underline(context, span)//" not enough arguments"//color_reset

end procedure err_too_few_args


!===============================================================================

module procedure err_too_many_args
	character(len = :), allocatable :: argument_s


	if (expect == 1) then
		argument_s = 'argument'
	else
		argument_s = 'arguments'
	end if

	err = err_pre(EC_TOO_MANY_ARGS) &
		//'variadic function `'//fn//'` requires at most '//str(expect) &
		//' '//argument_s//' but was given '//str(actual) &
		//underline(context, span)//" too many arguments"//color_reset

end procedure err_too_many_args


!===============================================================================

module procedure err_bad_sub_count
	character(len = :), allocatable :: subscript_s


	if (expect == 1) then
		subscript_s = 'subscript'
	else
		subscript_s = 'subscripts'
	end if

	err = err_pre(EC_BAD_SUB_COUNT) &
		//'array `'//array//'` requires '//str(expect) &
		//' '//subscript_s//' but was given '//str(actual) &
		//underline(context, span)//" wrong subscript count"//color_reset

end procedure err_bad_sub_count


!===============================================================================

module procedure err_bad_sub_rank



	err = err_pre(EC_BAD_SUB_RANK) &
		//"subscript index array of rank-"//str(rank_)//" is not rank-1" &
		//underline(context, span)//" non-vector subscript"//color_reset

end procedure err_bad_sub_rank


!===============================================================================

module procedure err_empty_step

	err = err_pre(EC_EMPTY_STEP) &
		//'slice step cannot be omitted between two colons' &
		//underline(context, span)//" write the step explicitly"//color_reset

end procedure err_empty_step


!===============================================================================

module procedure err_scalar_subscript


	err = err_pre(EC_SCALAR_SUBSCRIPT) &
		//'scalar `'//scalar//'` cannot have subscripts' &
		//underline(context, span)//" unexpected subscripts"//color_reset

end procedure err_scalar_subscript


!===============================================================================

module procedure err_bad_cat_rank




	err = err_pre(EC_BAD_CAT_RANK) &
		//"concatenated array `"//arr//"` of rank-"//str(rank_)//" is not rank-1" &
		//underline(context, span)//" non-vector concatenation"//color_reset

end procedure err_bad_cat_rank


!===============================================================================

module procedure err_bad_ret_type



	err = err_pre(EC_BAD_RET_TYPE) &
		//'function `'//fn &
		//'` requires return value of '//expect//' but returns a value of ' &
		//actual &
		//underline(context, span)//" wrong return type"//color_reset

end procedure err_bad_ret_type


!===============================================================================

module procedure err_bad_arg_type



	err = err_pre(EC_BAD_ARG_TYPE) &
		//'function `'//fn//'` parameter '//str(iarg)//' `'//param &
		//'` requires type `'//expect//'` but was given `' &
		//actual//'`' &
		//underline(context, span)//" wrong argument type"//color_reset

end procedure err_bad_arg_type


!===============================================================================

module procedure err_void_arg



	err = err_pre(EC_VOID_ARG) &
		//'function `'//fn//'` parameter '//str(iarg)//' `'//param &
		//'` was given a void (no return value) argument' &
		//underline(context, span)//" void argument"//color_reset

end procedure err_void_arg


!===============================================================================

module procedure err_bad_arg_val



	err = err_pre(EC_BAD_ARG_VAL) &
		//'function `'//fn//'` parameter '//str(iarg)//' `'//param &
		//'` requires a `&` reference but was given a value argument' &
		//underline(context, span)//" missing `&` ref"//color_reset

end procedure err_bad_arg_val


!===============================================================================

module procedure err_bad_arg_ref



	err = err_pre(EC_BAD_ARG_REF) &
		//'function `'//fn//'` parameter '//str(iarg)//' `'//param &
		//'` requires a value but was given a `&` reference argument' &
		//underline(context, span)//" bad `&` ref"//color_reset

end procedure err_bad_arg_ref


!===============================================================================

module procedure err_non_name_ref


	err = err_pre(EC_NON_NAME_REF) &
		//'`&` reference to unexpected expression kind.  references can only ' &
		//'be made to variable name expressions' &
		//underline(context, span)//" non-name `&` ref"//color_reset

end procedure err_non_name_ref


!===============================================================================

module procedure err_sub_ref


	err = err_pre(EC_SUB_REF) &
		//'`&` reference to unexpected subscripted expression.  references can only ' &
		//'be made to name expressions without subscripts' &
		//underline(context, span)//" subscripted `&` ref"//color_reset

end procedure err_sub_ref


!===============================================================================

! EC_BAD_ARG_RANK (E47) is formally retired: its constructor was deleted
! because it was never wired up to any call site, but the code itself stays
! registered in get_all_error_codes() forever and must never be reused (see
! the permanence policy at the top of this file and in doc/errors.md)

! EC_FN_PTR_STRUCT_MEMBER (E90) is likewise formally retired: its ban on
! fn-pointer-typed struct members was lifted once var_dict_destroy()
! (types_copy.f90) started explicitly tearing down each dict slot's %val via
! value_destroy() before the struct member-dict's overwrite path (2nd parser
! pass redeclares every struct) could reach it -- the musl/gfortran segfault
! in that path was the sole reason E90 existed. Its constructor was deleted;
! the code stays registered forever per the permanence policy

! IC_FOR_STEP_ZERO/_F (I8/I9), IC_ARRAY_STEP_ZERO/_F (I14/I15), and
! IC_SUBSCRIPT_STEP_ZERO (I20) are likewise formally retired.  They were
! reachable from ordinary syntran code (a runtime-valued step of 0), so their
! err_int()/internal_error() call sites were replaced with rt_throw()/err_rt()
! using new runtime codes RC_FOR_STEP_ZERO/_F, RC_ARRAY_STEP_ZERO/_F, and
! RC_SUBSCRIPT_STEP_ZERO instead.  The five IC_* codes stay registered forever
! per the permanence policy and must never be reused

!===============================================================================

module procedure err_binary_types


	!print *, 'starting err_binary_types'

	err = err_pre(EC_BINARY_TYPES) &
		//'binary operator `'//op//'` is not defined for types ' &
		//left//' and '//right//underline(context, span) &
		//" wrong types for this binary operator"//color_reset

end procedure err_binary_types


!===============================================================================

module procedure err_binary_ranks


	!print *, 'starting err_binary_ranks'

	err = err_pre(EC_BINARY_RANKS) &
		//'rank mismatch for binary operator `'//op//'` with ranks ' &
		//str(left)//' and '//str(right)//underline(context, span) &
		//" array rank mismatch"//color_reset

end procedure err_binary_ranks


!===============================================================================

module procedure err_unary_types

	err = err_pre(EC_UNARY_TYPES) &
		//'unary operator `'//op//'` is not defined for type ' &
		//right//underline(context, span) &
		//" wrong type for this unary operator"//color_reset

end procedure err_unary_types


!===============================================================================

module procedure err_non_array_loop

	err = err_pre(EC_NON_ARRAY_LOOP) &
		//'range `'//trimw(range_)//'` of for loop is not an array' &
		//underline(context, span) &
		//" non-array range"//color_reset

end procedure err_non_array_loop


!===============================================================================

module procedure err_non_bool_condition

	err = err_pre(EC_NON_BOOL_CONDITION) &
		//'condition `'//trimw(condition)//'` of '//statement//' is not bool' &
		//underline(context, span) &
		//" non-bool condition"//color_reset

end procedure err_non_bool_condition


!===============================================================================

module procedure err_non_float_len_range

	err = err_pre(EC_NON_FLOAT_LEN_RANGE) &
		//'bound `'//range//'` of length-based array range is not a float' &
		//underline(context, span) &
		//" non-float bound"//color_reset

end procedure err_non_float_len_range


!===============================================================================

module procedure err_non_int_len

	err = err_pre(EC_NON_INT_LEN) &
		//'length `'//len//'` of array is not an integer' &
		//underline(context, span) &
		//" non-int length"//color_reset

end procedure err_non_int_len


!===============================================================================

module procedure err_non_int_size

	err = err_pre(EC_NON_INT_SIZE) &
		//'size `'//size//'` of array dimension is not an integer' &
		//underline(context, span) &
		//" non-int size"//color_reset

end procedure err_non_int_size


!===============================================================================

module procedure err_bound_type_mismatch

	err = err_pre(EC_BOUND_TYPE_MISMATCH) &
		//'types of array range bounds do not match' &
		//underline(context, span) &
		//" mismatched types"//color_reset

end procedure err_bound_type_mismatch


!===============================================================================

module procedure err_non_num_range


	! This language will be technically wrong if I add a complex number type
	! (complex numbers are numbers, but un-ordered and hence unsuitable for
	! ranges)
	err = err_pre(EC_NON_NUM_RANGE) &
		//'bound `'//range//'` of array range is not a numeric type' &
		//underline(context, span) &
		//" non-numeric range"//color_reset

end procedure err_non_num_range


!===============================================================================

module procedure err_non_sca_val


	err = err_pre(EC_NON_SCA_VAL) &
		//'value `'//val//'` of '//descriptor//' array is not a scalar' &
		//underline(context, span) &
		//" non-scalar array value"//color_reset

end procedure err_non_sca_val


!===============================================================================

module procedure err_non_int_range

	err = err_pre(EC_NON_INT_RANGE) &
		//'bound `'//range//'` of array range is not an integer' &
		//underline(context, span) &
		//" non-integer range"//color_reset

end procedure err_non_int_range


!===============================================================================

module procedure err_het_array

	err = err_pre(EC_HET_ARRAY) &
		//'array is heterogeneous.  Element `'//elem  &
		//'` has type `'//actual//'` but the first element has type `'//expect//'`' &
		//underline(context, span) &
		//" heterogeneous array element"//color_reset

end procedure err_het_array


!===============================================================================

module procedure err_unset_member

	err = err_pre(EC_UNSET_MEMBER) &
		//'not all members in struct `'//struct_name//'` are initialized.  ' &
		//'Member `'//mem_name//'` is uninitialized' &
		//underline(context, span) &
		//" uninitialized member(s)"//color_reset

end procedure err_unset_member


!===============================================================================

module procedure err_reset_member

	err = err_pre(EC_RESET_MEMBER) &
		//'member `'//mem_name//'` is already initialized in struct `'//struct_name//'`' &
		//underline(context, span) &
		//" duplicate member"//color_reset

end procedure err_reset_member


!===============================================================================

module procedure err_non_struct_dot

	err = err_pre(EC_NON_STRUCT_DOT) &
		//'dot member access cannot be performed on non-struct variable `' &
		//ident//'`' &
		//underline(context, span) &
		//" dot on a non-struct"//color_reset

end procedure err_non_struct_dot


!===============================================================================

module procedure err_bad_member_name

	! This msg yells about both the variable name `struct_var_name` and its
	! "class" `struct_name`.  Its useful for dot expressions `var.mem`


	err = err_pre(EC_BAD_MEMBER_NAME) &
		//'member `'//mem_name//'` does not exist in struct `'//struct_var_name//'`' &
		//' of type `'//struct_name//'`' &
		//underline(context, span) &
		//" bad member name"//color_reset

	if (present(suggest)) then
		if (len(suggest) > 0) then
			err = err//line_feed &
				//fg_bright_green//"help"//color_reset &
				//": did you mean `" &
				//fg_bright_green//suggest//color_reset//"`?"
		end if
	end if

end procedure err_bad_member_name


!===============================================================================

module procedure err_bad_member_name_short

	! This msg yells only about the "class" `struct_name`.  Its useful for
	! struct instantiations as in `return Class{mem = val};` where there may not
	! be a variable identifier like in the longer fn above


	err = err_pre(EC_BAD_MEMBER_NAME_SHORT) &
		//'member `'//mem_name//'` does not exist in struct `'//struct_name//'`' &
		//underline(context, span) &
		//" bad member name"//color_reset

	if (present(suggest)) then
		if (len(suggest) > 0) then
			err = err//line_feed &
				//fg_bright_green//"help"//color_reset &
				//": did you mean `" &
				//fg_bright_green//suggest//color_reset//"`?"
		end if
	end if

end procedure err_bad_member_name_short


!===============================================================================

module procedure err_bad_file_member

	err = err_pre(EC_BAD_FILE_MEMBER) &
		//'member `'//mem_name//'` does not exist on file handle `'//file_var_name//'`' &
		//underline(context, span) &
		//" bad file member"//color_reset &
		//line_feed &
		//fg_bright_green//"help"//color_reset &
		//": file handles have members `is_open`, `eof`, and `name`"

end procedure err_bad_file_member


!===============================================================================

module procedure err_readonly_file_member

	err = err_pre(EC_READONLY_FILE_MEMBER) &
		//'file handle member `'//file_var_name//'.'//mem_name//'` is read-only' &
		//underline(context, span) &
		//" cannot assign to a file member"//color_reset

end procedure err_readonly_file_member


!===============================================================================

module procedure err_expl_array_size
	! A rank-2+ array literal `[e0, e1, ... ; d0, d1, ...]` whose size list is
	! all literal constants doesn't have to wait for runtime (R21) to catch a
	! mismatched element count -- it's caught here at parse time instead


	err = err_pre(EC_EXPL_ARRAY_SIZE) &
		//'explicit array has '//str(nelems)//' elements but declared size is ' &
		//dims//' = '//str(total) &
		//underline(context, span)//" element count does not match size"//color_reset

end procedure err_expl_array_size


!===============================================================================

module procedure err_rt_expl_array_size
	! Runtime (R21) counterpart to err_expl_array_size()'s parse-time E102.
	! Shared by eval_array_expr() and the bytecode VM's OP_FOR_SETUP
	! (size_array case) so their messages can't drift apart

	err = err_rt(RC_ARRAY_SIZE_MISMATCH, &
		"explicit array has "//str(nelems)// &
		" elements but declared size is "//dims_str(sizes)//" = "// &
		str(product(sizes)))

end procedure err_rt_expl_array_size


!===============================================================================

function dims_str(sizes) result(dims)

	! Format array extents as `2 x 3 x 4`

	integer(kind = 8), intent(in) :: sizes(:)
	character(len = :), allocatable :: dims

	integer :: i

	dims = ''
	do i = 1, size(sizes)
		if (i > 1) dims = dims//' x '
		dims = dims//str(sizes(i))
	end do

end function dims_str


!===============================================================================

module procedure err_rt_binop_shape

	! Runtime (R37) error for an element-wise binary operator whose array
	! operands don't have the same extents.  Shared by the VM's OP_BINOP and
	! OP_ARR_BINOP handlers and by compound assignment (`a += b`)

	err = err_rt(RC_BINOP_SHAPE_MISMATCH, &
		"array shape mismatch for binary operator `"//op_text//"`: "// &
		dims_str(lsizes)//" and "//dims_str(rsizes))

end procedure err_rt_binop_shape


!===============================================================================

module procedure err_rt_dot_size

	! Runtime (R38) error for dot() called with vectors of different lengths

	err = err_rt(RC_DOT_SIZE_MISMATCH, &
		"vector length mismatch in dot(): "//str(lsize)//" and "//str(rsize))

end procedure err_rt_dot_size


!===============================================================================

module procedure err_rt_repeat_negative

	! Runtime (R39) error for repeat() called with a negative ncopies

	err = err_rt(RC_REPEAT_NEGATIVE, &
		"ncopies argument of repeat() is negative: "//str(ncopies))

end procedure err_rt_repeat_negative


!===============================================================================

module procedure err_rt_repeat_too_long

	! Runtime (R50) error for repeat() whose result can't be allocated, because its
	! length overflows an i64 or there isn't enough memory

	err = err_rt(RC_REPEAT_TOO_LONG, &
		"repeat() of a string of length "//str(len_)//" "//str(ncopies)//" times is too long: "// &
		"the result is too big to allocate")

end procedure err_rt_repeat_too_long


!===============================================================================

module procedure err_rt_bad_array_size

	! Runtime (R48) error for an array that is built with a negative extent, or
	! with so many elements that it can't be allocated (the count overflows, or
	! there isn't enough memory)

	err = err_rt(RC_BAD_ARRAY_SIZE, &
		"invalid array size "//dims_str(sizes)//": extents must not be negative, "// &
		"and the array must be small enough to allocate")

end procedure err_rt_bad_array_size


!===============================================================================

module procedure err_rt_cast_str_len

	! Runtime (R49) error for i32() or i64() of a string that isn't exactly 1
	! character long, which is the only kind that has an integer value (its
	! ASCII code)

	err = err_rt(RC_CAST_STR_LEN, &
		"cannot cast a string of length "//str(len_)//" with `"//fn//"()`: only "// &
		"single-character strings can be cast.  Use `parse_"//fn//"()` to parse a number")

end procedure err_rt_cast_str_len


!===============================================================================

module procedure err_rt_solve_shape

	! Runtime (R40) error for std::solve() or std::lu_solve() with a non-square
	! `A`, or a `b` whose leading extent isn't the order of `A`.  `fn` is the
	! name of the fn to report

	if (arows /= acols) then
		err = err_rt(RC_SOLVE_SHAPE, &
			"matrix `A` in "//fn//"() is not square: "//str(arows)//" x "//str(acols))
	else
		err = err_rt(RC_SOLVE_SHAPE, &
			"size mismatch in "//fn//"(): `A` is "//str(arows)//" x "//str(acols)// &
			" but `b` has "//str(brows)//" rows")
	end if

end procedure err_rt_solve_shape


!===============================================================================

module procedure err_rt_solve_singular

	! Runtime (R41) error for std::solve(), std::lu_factor(), or std::lu_solve()
	! of an exactly singular matrix.  `pivot` is the 1-based LAPACK `info`, but
	! it's reported as a zero-based index like the rest of syntran

	err = err_rt(RC_SOLVE_SINGULAR, &
		"matrix `A` in "//fn//"() is singular: pivot U["//str(pivot - 1)//", " &
		//str(pivot - 1)//"] is zero")

end procedure err_rt_solve_singular


!===============================================================================

module procedure err_rt_lu_bad_pivots

	! Runtime (R42) error for std::lu_solve() with an `ipiv` that isn't a valid
	! row permutation for the n x n factors in `A`.  If `i` is negative, then
	! the length of `ipiv` is wrong.  Otherwise, `ipiv[i]` is out of range

	if (i < 0) then
		err = err_rt(RC_LU_BAD_PIVOTS, &
			"size mismatch in lu_solve(): `A` is "//str(n)//" x "//str(n)// &
			" but `ipiv` has "//str(len_)//" elements")
	else
		err = err_rt(RC_LU_BAD_PIVOTS, &
			"invalid pivot in lu_solve(): ipiv["//str(i)//"] is "//str(p)// &
			", which is outside of [0, "//str(n)//")")
	end if

end procedure err_rt_lu_bad_pivots


!===============================================================================

module procedure err_rt_subscript_oob
	! idim/rank are both 1-based; rank == 1 omits the "of N" clause since it's
	! redundant for the common scalar/rank-1 case
	if (rank == 1) then
		err = err_rt(RC_SUBSCRIPT_OOB, &
			"subscript "//str(sub)//" is out of bounds for size "//str(sz))
	else
		err = err_rt(RC_SUBSCRIPT_OOB, &
			"subscript "//str(sub)//" is out of bounds for dimension "// &
			str(idim)//" of "//str(rank)//" (size "//str(sz)//")")
	end if
end procedure err_rt_subscript_oob


!===============================================================================

module procedure err_rt_str_index_oob
	err = err_rt(RC_SUBSCRIPT_OOB, &
		"string index "//str(sub)//" is out of bounds for length "//str(len_))
end procedure err_rt_str_index_oob


!===============================================================================

module procedure err_bad_member_type

	err = err_pre(EC_BAD_MEMBER_TYPE) &
		//'member `'//mem_name//'` in struct `'//struct_name//'` has the wrong type.  ' &
		//'Member requires type `'//exp_type//'` but was given `'//act_type//'`' &
		//underline(context, span) &
		//" bad member type"//color_reset

end procedure err_bad_member_type


!===============================================================================

module procedure err_inc_404

	err = err_pre(EC_INC_404) &
		//'#include file `'//filename//'` not found' &
		//underline(context, span) &
		//" file not found"//color_reset

end procedure err_inc_404


!===============================================================================

module procedure err_inc_read

	err = err_pre(EC_INC_READ) &
		//'#include file `'//filename//'` cannot be read' &
		//underline(context, span) &
		//" cannot read file"//color_reset

end procedure err_inc_read


!===============================================================================

module procedure err_mod_404

	err = err_pre(EC_MOD_404) &
		//'module file `'//filename//'` not found' &
		//underline(context, span) &
		//" file not found"//color_reset

end procedure err_mod_404


!===============================================================================

module procedure err_mod_read

	err = err_pre(EC_MOD_READ) &
		//'module file `'//filename//'` cannot be read' &
		//underline(context, span) &
		//" cannot read file"//color_reset

end procedure err_mod_read


!===============================================================================

module procedure err_circular_import
	err = err_pre(EC_CIRCULAR_IMPORT) &
		//'circular `use` dependency on `'//module_name//'`' &
		//underline(context, span) &
		//" circular `use`"//color_reset
end procedure err_circular_import


!===============================================================================

module procedure err_duplicate_import
	err = err_pre(EC_DUPLICATE_IMPORT) &
		//'duplicate `use` of module `'//module_name//'`' &
		//underline(context, span) &
		//" duplicate `use`"//color_reset
end procedure err_duplicate_import


!===============================================================================

module procedure err_mod_hyphen
	err = err_pre(EC_MOD_HYPHEN) &
		//'hyphens are not allowed in module names, use underscores instead' &
		//underline(context, span) &
		//" bad module name"//color_reset
end procedure err_mod_hyphen


!===============================================================================

module procedure err_mod_keyword
	err = err_pre(EC_MOD_KEYWORD) &
		//'module name `'//keyword//'` is a reserved keyword' &
		//underline(context, span) &
		//" keyword as module name"//color_reset
end procedure err_mod_keyword


!===============================================================================

module procedure err_mod_reserved_std
	err = err_pre(EC_MOD_RESERVED_STD) &
		//'module name `std` is reserved for the standard library' &
		//underline(context, span) &
		//" reserved name"//color_reset
end procedure err_mod_reserved_std


!===============================================================================

module procedure err_mod_space
	err = err_pre(EC_MOD_SPACE) &
		//'spaces are not allowed in module names' &
		//underline(context, span) &
		//" bad module name"//color_reset
end procedure err_mod_space


!===============================================================================

module procedure err_alias_keyword
	err = err_pre(EC_ALIAS_KEYWORD) &
		//'keyword `'//alias_name//'` cannot be used as module alias' &
		//underline(context, span) &
		//" bad alias name"//color_reset
end procedure err_alias_keyword


!===============================================================================

module procedure err_alias_reserved_std
	err = err_pre(EC_ALIAS_RESERVED_STD) &
		//'`std` is reserved and cannot be used as module alias' &
		//underline(context, span) &
		//" bad alias name"//color_reset
end procedure err_alias_reserved_std


!===============================================================================

module procedure err_alias_hyphen
	err = err_pre(EC_ALIAS_HYPHEN) &
		//'hyphens are not allowed in module aliases' &
		//underline(context, span) &
		//" bad alias name"//color_reset
end procedure err_alias_hyphen


!===============================================================================

module procedure err_alias_space
	err = err_pre(EC_ALIAS_SPACE) &
		//'spaces are not allowed in module aliases' &
		//underline(context, span) &
		//" bad alias name"//color_reset
end procedure err_alias_space


!===============================================================================

module procedure err_alias_with_doublecolon
	err = err_pre(EC_ALIAS_WITH_DOUBLECOLON) &
		//'cannot combine alias with `::` syntax' &
		//underline(context, span) &
		//" use `use module as alias;` without `::`"//color_reset
end procedure err_alias_with_doublecolon


!===============================================================================

module procedure err_404
	err = err_pre(EC_404)//'file `'//filename//'` not found'//color_reset
end procedure err_404


!===============================================================================

module procedure err_eval_unary_type

	err = err_int_pre(IC_EVAL_UNARY_TYPE) &
		//'unary operator `'//op//'` cannot be evaluated for operand type ' &
		//color_reset

end procedure err_eval_unary_type


!===============================================================================

module procedure err_eval_binary_types

	err = err_int_pre(IC_EVAL_BINARY_TYPES) &
		//'binary operator `'//op//'` cannot be evaluated for operand types ' &
		//color_reset

end procedure err_eval_binary_types


!===============================================================================

module procedure err_matmul_dim

	err = err_rt_pre(RC_MATMUL_DIM) &
		//'matmul `@` dimension mismatch: inner dimensions ' &
		//str(int(lsize))//' and ' &
		//str(int(rsize))//' do not agree'//color_reset

end procedure err_matmul_dim


!===============================================================================

module procedure err_eval_len_array

	err = err_int_pre(IC_EVAL_LEN_ARRAY) &
		//'len array cannot be evaluated for type `' &
		//type_name//'`'//color_reset

end procedure err_eval_len_array


!===============================================================================

module procedure err_eval_unary_op

	err = err_int_pre(IC_EVAL_UNARY_OP) &
		//'unexpected unary operator `'//op//'`'//color_reset

end procedure err_eval_unary_op


!===============================================================================

module procedure err_eval_binary_op

	err = err_int_pre(IC_EVAL_BINARY_OP) &
		//'unexpected binary operator `'//op//'`'//color_reset

end procedure err_eval_binary_op


!===============================================================================

module procedure new_span
	! Maybe this should take end pos instead of length?  Seems like I end up
	! back-calculating len from pos most of the time



	span%start    = start
	span%length   = max(length, 1)

end procedure new_span


!===============================================================================

module procedure new_context


	context%text = text
	context%src_file = src_file

	! gfortran warns if i just let this auto-allocate in the next line?
	allocate(context%lines( 1: size(lines) ))  

	context%lines = lines

end procedure new_context


!===============================================================================

module procedure new_context_vector


	vector%len_ = 0
	vector%cap = 2  ! I think a small default makes sense here

	allocate(vector%v( vector%cap ))

end procedure new_context_vector


!===============================================================================

module procedure push_context


	!********

	type(text_context_t), allocatable :: tmp(:)

	integer :: tmp_cap

	vector%len_ = vector%len_ + 1

	if (vector%len_ > vector%cap) then
		!print *, 'growing vector'

		tmp_cap = 2 * vector%len_
		allocate(tmp( tmp_cap ))
		tmp(1: vector%cap) = vector%v

		call move_alloc(tmp, vector%v)
		vector%cap = tmp_cap

	end if

	vector%v( vector%len_ ) = val

end procedure push_context


!===============================================================================

module procedure underline


	character(len = :), allocatable :: str_i, spaces, fg1, rst, col, text
	integer :: i1(1), i, j, str_i_len, start, last, length

	! Get line number.  Ideally use a binary search, but it's so nice to do
	! something with a Fortran intrinsic for a change
	i1 = maxloc(context%lines, context%lines <= span%start)
	i = min(size(context%lines)-1, max(1, i1(1)))

	str_i = str(i)
	str_i_len = len(str_i)

	!print *, 'line # = ', i

	! Pad spaces the same length as the line number string
	spaces = repeat(' ', str_i_len + 2)

	! First and last character indices of line
	start = context%lines(i)
	last  = context%lines(i+1) - 1

	! Trim whitespace from end of line.  Make sure interpreter looks ok with
	! errors at final character of line
	do while (last >= start)
		if (.not. is_whitespace(context%text(last:last))) exit
		last = last - 1
	end do

	! Without substitution, this doesn't work if the line is indented with tabs,
	! because it depends on how wide the console displays a tab!
	text = tabs2spaces(context%text(start: last))

	! Length of error token(s) within the line
	length = span%length

	! Same idea as 'last' adjustment: trim whitespace from error tokens.  It
	! would make more sense to clamp length directly instead of clamping
	! j :shrug:
	j = max(min(len(context%text), span%start + length - 1), 1)
	!print *, 'char = "', context%text(j:j), '"'
	do while (length > 0 .and. is_whitespace(context%text(j:j)))
		length = length - 1
		j = max(min(len(context%text), span%start + length - 1), 1)
	end do
	length = max(length, 1)

	! Here's an example of a rust error message, from which I'm stealing UX:
	!
	! """
	!
	!    Compiling skillet v0.4.0 (C:\git\skillet)
	! error[E0433]: failed to resolve: use of undeclared crate or module `st`
	!  --> src\main.rs:6:5
	!   |
	! 6 | use st::path::PathBuf;
	!   |     ^^ use of undeclared crate or module `st`
	!   |
	! help: there is a crate or module with a similar name
	!   |
	! 6 | use std::path::PathBuf;
	!   |     ~~~
	!
	! """

	col = str(span%start - context%lines(i) + 1)

	fg1 = fg_bright_cyan
	!fg1 = fg_bright_blue

	rst = color_reset

	underline = line_feed//fg1//spaces(2:)//"--> "//rst//context%src_file &
		//":"//str_i//":"//col//line_feed &
		//fg1//     spaces//"| "//line_feed &
		//fg1//" "//str_i//" | "//rst//text//line_feed &
		//fg1//     spaces//"| " &
		//repeat(' ', max(span%start - context%lines(i), 0)) &
		//fg_bright_red//repeat('^', length)

end procedure underline


!===============================================================================

module procedure internal_error

	! The goal is for this to be unreachable

	write(*,*) fg_bold_bright_red//'Fatal error'//color_reset
	call exit(exit_failure)

end procedure internal_error


!===============================================================================

end submodule syntran__errors_impl_m

!===============================================================================
