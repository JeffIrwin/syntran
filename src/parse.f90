
!===============================================================================

module syntran__parse_m

	! This module is almost entirely interfaces to routines implemented in
	! src/parse_*.f90.  The remaining fns implemented directly in this file are
	! so short that defining interfaces for them would add significantly more
	! lines of code

	use syntran__lex_m

	implicit none

	type parser_t

		! The parser takes a string of tokens (technically an array) and
		! constructs higher-level structures such as terms and expressions, like
		! constructing a phrase or sentence from words

		type(syntax_token_t), allocatable :: tokens(:)
		integer :: pos  ! token index position

		logical :: expecting = .false., first_expecting = .false.
		character(len = :), allocatable :: first_expected

		! Position of the last match() (or match_pre()) failure, used to
		! de-dupe a second E20 at the exact same token (e.g. a missing `)`
		! immediately followed by a missing `;` on that same bad token).
		! Reset at the start of each parse_unit() pass
		integer :: last_e20_pos = 0

		type(string_vector_t) :: diagnostics

		! Context for all src files (including include files).  Could convert to
		! standard array instead after size is known but I don't expect a
		! performance diff
		type(text_context_vector_t) :: contexts

		logical :: is_loc = .false.

		type(vars_t) :: vars, locs
		integer :: num_vars = 0
		integer :: num_locs = 0

		type(fns_t) :: fns
		integer :: num_fns = 0
		type(string_vector_t) :: fn_names
		type(string_vector_t) :: var_names    ! track module-level variable names
		type(string_vector_t) :: struct_names ! track module-level struct names
		type(string_vector_t) :: enum_names   ! track module-level enum names

		type(structs_t) :: structs
		integer :: num_structs = 0

		type(enums_t) :: enums
		integer :: num_enums = 0

		! Set this to (the current) fn's return type.  Check that each return
		! statement matches while parsing.  This is redundant since the fn
		! syntax node also has the type, but it's easier to store it here than
		! to walk back up the syntax tree to do return type checking
		!
		! This won't work with nested fns but we don't allow that anyway
		type(value_t) :: fn_type
		character(len = :), allocatable :: fn_name
		logical :: returned

		! True while parsing a function/method body.  Used together with
		! is_module to ban top-level `return` statements in imported modules
		! (E86) without disturbing `return` at true global (main program)
		! scope.
		logical :: in_fn_body = .false.

		! How many `for`/`while` bodies enclose the statement being parsed, within the
		! current fn.  A `break` or `continue` in a fn body with none is E132
		integer :: loop_depth = 0

		! True while parsing an imported module's translation unit (as
		! opposed to the main program).  See in_fn_body above.
		logical :: is_module = .false.

		! Method parsing context: set while parsing a method body
		logical :: in_method = .false.
		logical :: in_const_method = .false.
		integer :: self_loc_id = 0     ! loc slot index of "0self"
		type(struct_t) :: method_struct  ! struct whose method is being parsed
		character(len = :), allocatable :: method_struct_name  ! name of method_struct

		! Pass index.  0 on first pass while getting fn signatures, then 1 on
		! final (second) pass
		integer :: ipass

		logical :: repl = .false.

		! Set by `use std::*;`.  Lets a bare call `reshape(...)` fall back to
		! the std-only fn `std::reshape(...)` when no user fn or legacy
		! intrinsic of that name exists
		logical :: std_glob = .false.

		! Names imported one at a time by `use std::name;`, each surrounded by
		! spaces, e.g. " reshape transpose ".  Same fallback as std_glob, but
		! only for these names.  Unallocated until the first such `use`
		character(len = :), allocatable :: std_names

		type(map_i32_t) :: import_stack
		type(map_i32_t) :: imported_modules

		contains
			procedure :: &
				context => current_context, &
				current => current_token, &
				current_kind, &
				current_pos, &
				current_unit, &
				std_imported, &
				match, &
				match_pre, &
				next => next_token, &
				peek_index, &
				check_type_clash, &
				push_var, &
				search, &
				check_enum_name_value, &
				check_var_clash, &
				parse_array_expr, &
				parse_block_statement, &
				parse_expr, &
				parse_expr_statement, &
				parse_let_expr, &
				parse_fn_declaration, &
				parse_method_declaration, &
				parse_fn_call, &
				parse_qualified_expr, &
				parse_struct_declaration, &
				parse_struct_instance, &
				parse_enum_declaration, &
				parse_enum_access, &
				parse_enum_cast, &
				parse_enum_name_expr, &
				parse_for_statement, &
				parse_if_expr, &
				parse_if_statement, &
				parse_return_statement, &
				parse_break_statement, &
				parse_continue_statement, &
				parse_use_statement, &
				parse_name_expr, &
				parse_primary_expr, &
				parse_size, &
				parse_statement, &
				parse_switch_statement, &
				parse_subscripts, &
				parse_dot, &
				skip_juxtaposed_arg, &
				parse_type, &
				parse_unit, &
				parse_while_statement, &
				peek => peek_token, &
				peek_kind, &
				peek_text, &
				current_text, &
				peek_pos, &
				peek_unit, &
				preprocess, &
				text => parser_text, &
				tokens_str

	end type parser_t

	!********

	interface
		! Implemented in parse_fn.f90

		recursive module subroutine parse_fn_declaration(parser, decl, no_fn_kw)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: decl
			logical, intent(in), optional :: no_fn_kw
		end subroutine parse_fn_declaration

		! If `receiver` is present, this is a method-sugar call `recv.name(args)`,
		! i.e. `name(recv, args)`.  The caller has already consumed `recv.name`,
		! and `recv_pos`/`recv_len` are the receiver's source span, for diagnostics.
		! The receiver is moved out
		recursive module subroutine parse_fn_call(parser, module_prefix, identifier, &
				fn_call, receiver, recv_pos, recv_len)
			class(parser_t), target :: parser
			character(len = *), intent(in), optional :: module_prefix
			type(syntax_token_t), intent(in), optional :: identifier
			type(syntax_node_t), intent(out) :: fn_call
			type(syntax_node_t), intent(inout), optional :: receiver
			integer, intent(in), optional :: recv_pos, recv_len
		end subroutine parse_fn_call

		! Which fn does the method-sugar call `recv.name(...)` resolve to?  0 for
		! none, 1 for a fn that is visible by its bare name (user fn, glob import,
		! legacy intrinsic), 2 for a std-only fn, which is called as `std::name`
		!
		! I initially described this feature as "method sugar" without having a
		! concrete example from other languages, but claude identified it with
		! the standard terminology "uniform function call syntax" (UFCS)
		module function ufcs_fn_kind(parser, name) result(kind_)
			class(parser_t) :: parser
			character(len = *), intent(in) :: name
			integer :: kind_
		end function ufcs_fn_kind

		recursive module subroutine parse_qualified_expr(parser, expr)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: expr
		end subroutine parse_qualified_expr

		recursive module subroutine parse_type(parser, type_text, type)
			class(parser_t) :: parser
			character(len = :), intent(out), allocatable :: type_text
			type(value_t), intent(out) :: type
		end subroutine parse_type

		! Used by parse_fn_declaration() above and parse_method_declaration()
		! below
		recursive module function all_paths_return(node) result(returns)
			type(syntax_node_t), intent(in) :: node
			logical :: returns
		end function all_paths_return

		! Implemented in parse_struct.f90

		recursive module subroutine parse_struct_declaration(parser, decl)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: decl
		end subroutine parse_struct_declaration

		recursive module subroutine parse_method_declaration(parser, decl, struct, is_const, struct_name, no_fn_kw)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: decl
			type(struct_t), intent(in) :: struct
			logical, intent(in) :: is_const
			character(len = *), intent(in) :: struct_name
			logical, intent(in), optional :: no_fn_kw
		end subroutine parse_method_declaration

		recursive module subroutine parse_struct_instance(parser, inst, struct_name)
			class(parser_t), target :: parser
			type(syntax_node_t), intent(out) :: inst
			character(len = *), intent(in), optional :: struct_name
		end subroutine parse_struct_instance

		module subroutine parse_enum_declaration(parser, decl)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: decl
		end subroutine parse_enum_declaration

		module subroutine parse_enum_access(parser, expr, enum_name)
			class(parser_t), target :: parser
			type(syntax_node_t), intent(out) :: expr
			character(len = *), intent(in), optional :: enum_name
		end subroutine parse_enum_access

		recursive module subroutine parse_enum_cast(parser, expr, enum_name)
			class(parser_t), target :: parser
			type(syntax_node_t), intent(out) :: expr
			character(len = *), intent(in), optional :: enum_name
		end subroutine parse_enum_cast

		module subroutine parse_enum_name_expr(parser, expr, enum_name)
			class(parser_t), target :: parser
			type(syntax_node_t), intent(out) :: expr
			character(len = *), intent(in), optional :: enum_name
		end subroutine parse_enum_name_expr

		! Implemented in parse_fn.f90

		module subroutine check_call_arg(parser, arg, call_is_ref_i, arg_span, &
				fn_name, i_0based, param_val, param_name, param_is_ref, param_is_const_ref, &
				eff_is_ref)
			class(parser_t), intent(inout) :: parser
			type(syntax_node_t), intent(in) :: arg
			logical(kind = 1), intent(in) :: call_is_ref_i
			type(text_span_t), intent(in) :: arg_span
			character(len = *), intent(in) :: fn_name, param_name
			integer, intent(in) :: i_0based
			type(value_t), intent(in) :: param_val
			logical, intent(in) :: param_is_ref, param_is_const_ref
			logical(kind = 1), intent(out) :: eff_is_ref
		end subroutine check_call_arg

		module subroutine check_ref_aliases(parser, args, is_ref, is_mut, spans, fn_name)
			class(parser_t), intent(inout) :: parser
			type(syntax_node_t), intent(in) :: args(:)
			logical, intent(inout) :: is_ref(:)
			logical, intent(in) :: is_mut(:)
			type(text_span_t), intent(in) :: spans(:)
			character(len = *), intent(in) :: fn_name
		end subroutine check_ref_aliases

		module subroutine check_format_call(parser, fn_name, args, spans, call_span)
			class(parser_t), intent(inout) :: parser
			character(len = *), intent(in) :: fn_name
			type(syntax_node_t), intent(inout) :: args(:)
			type(text_span_t), intent(in) :: spans(:), call_span
		end subroutine check_format_call

		! Shared by parse_dot (explicit `recv.method()`) and parse_fn_call's
		! self-method fallback (bare `method()` inside another method of the
		! same struct): validates explicit args against method_fn's signature
		! and builds the method_call_expr node w/ `receiver` as the implicit
		! by-ref self arg.  Sets node%val%type = unknown_type on a validation
		! error (arg count/type mismatch); callers must check for that and
		! return without further processing (e.g. skip a trailing parse_dot)
		module subroutine build_method_call_node(parser, node, receiver, &
				method_fn, method_fn_id, identifier, call_args, call_is_ref, &
				pos_args, lparen_pos, rparen_pos)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: node
			type(syntax_node_t), intent(in) :: receiver
			type(fn_t), pointer, intent(in) :: method_fn
			integer, intent(in) :: method_fn_id
			type(syntax_token_t), intent(in) :: identifier
			type(syntax_node_vector_t), intent(in) :: call_args
			type(logical_vector_t), intent(in) :: call_is_ref
			type(integer_vector_t), intent(in) :: pos_args
			integer, intent(in) :: lparen_pos, rparen_pos
		end subroutine build_method_call_node

		! Shared by parse_fn_call's fn-pointer-variable branch (bare `f(x)`)
		! and parse_dot's fn-typed-struct-member branch (`s.f(x)`): validates
		! explicit args against callee_val's fn-pointer signature and builds
		! the fn_call_ptr_expr node.  The caller identifies the callee
		! itself afterwards (node%id_index/is_loc for a plain variable,
		! node%left for a member-access chain).  Sets node%val%type =
		! unknown_type on a validation error, same contract as
		! build_method_call_node above
		module subroutine build_fn_ptr_call_node(parser, node, callee_val, callee_name, &
				call_args, call_is_ref, pos_args, lparen_pos, rparen_pos)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: node
			type(value_t), intent(in) :: callee_val
			character(len = *), intent(in) :: callee_name
			type(syntax_node_vector_t), intent(in) :: call_args
			type(logical_vector_t), intent(in) :: call_is_ref
			type(integer_vector_t), intent(in) :: pos_args
			integer, intent(in) :: lparen_pos, rparen_pos
		end subroutine build_fn_ptr_call_node

	end interface

	!********

	interface
		! Implemented in parse_array.f90

		recursive module subroutine parse_array_expr(parser, expr)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: expr
		end subroutine parse_array_expr

		recursive module subroutine parse_size(parser, size)
			class(parser_t) :: parser
			type(syntax_node_vector_t), intent(out) :: size
		end subroutine parse_size

		recursive module subroutine parse_subscripts(parser, expr)
			class(parser_t) :: parser
			type(syntax_node_t), intent(inout) :: expr
		end subroutine parse_subscripts

	end interface

	!********

	interface
		! Implemented in parse_control.f90

		recursive module subroutine parse_if_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_if_statement

		recursive module subroutine parse_if_expr(parser, expr)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: expr
		end subroutine parse_if_expr

		recursive module subroutine parse_return_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_return_statement

		module subroutine parse_break_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_break_statement

		module subroutine parse_continue_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_continue_statement

		! Recursive for the same reason as parse_unit() below: this is the
		! routine that spins up the module's parser and calls parse_unit() on
		! it, so it sits on the same cycle
		recursive module subroutine parse_use_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_use_statement

		recursive module subroutine parse_for_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_for_statement

		recursive module subroutine parse_while_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_while_statement

		recursive module subroutine parse_switch_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_switch_statement

		recursive module subroutine parse_block_statement(parser, block)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: block
		end subroutine parse_block_statement

		recursive module subroutine parse_statement(parser, statement)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: statement
		end subroutine parse_statement

	end interface

	!********

	interface
		! Implemented in parse_expr.f90

		recursive module subroutine parse_let_expr(parser, is_const, expr)
			class(parser_t) :: parser
			logical, intent(in) :: is_const
			type(syntax_node_t), intent(out) :: expr
		end subroutine parse_let_expr

		recursive module subroutine parse_expr_statement(parser, expr)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: expr
		end subroutine parse_expr_statement

		recursive module subroutine parse_expr(parser, parent_prec, expr)
			class(parser_t) :: parser
			integer, optional, intent(in) :: parent_prec
			type(syntax_node_t), intent(out) :: expr
		end subroutine parse_expr

		recursive module subroutine parse_primary_expr(parser, expr)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: expr
		end subroutine parse_primary_expr

		recursive module subroutine parse_name_expr(parser, expr)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: expr
		end subroutine parse_name_expr

		! `recv_pos` is the source position where `expr` starts, if it isn't
		! `expr%identifier%pos`, e.g. for a parenthesized or literal receiver
		recursive module subroutine parse_dot(parser, expr, recv_pos)
			class(parser_t), target :: parser
			type(syntax_node_t), intent(inout) :: expr
			integer, intent(in), optional :: recv_pos
		end subroutine parse_dot

		! Parses any method-sugar calls `.name(...)` that follow the complete
		! receiver `expr`, and the member chains after them
		recursive module subroutine parse_ufcs_tail(parser, expr, recv_pos)
			class(parser_t), target :: parser
			type(syntax_node_t), intent(inout) :: expr
			integer, intent(in), optional :: recv_pos
		end subroutine parse_ufcs_tail

		recursive module subroutine skip_juxtaposed_arg(parser, skipped)
			class(parser_t) :: parser
			logical, intent(out), optional :: skipped
		end subroutine skip_juxtaposed_arg

	end interface

	!********

	interface
		! Implemented in parse_misc.f90

		module function tokens_str(parser) result(str_)
			class(parser_t) :: parser
			character(len = :), allocatable :: str_
		end function tokens_str

		! Allocate the next local/global variable slot and save its index in
		! `node`
		module subroutine push_var(parser, node)
			class(parser_t) :: parser
			type(syntax_node_t), intent(inout) :: node
		end subroutine push_var

		! Search locals (if in a fn body) then globals for a variable name
		module subroutine search(parser, key, id_index, iostat, val, is_loc, is_const)
			class(parser_t) :: parser
			character(len = *), intent(in) :: key
			integer, intent(out) :: id_index, iostat
			type(value_t), intent(out) :: val
			logical, intent(out) :: is_loc
			logical, intent(out), optional :: is_const
		end subroutine search

		! At a variable-binding site (let/const/for-iterator/fn-param), check
		! whether `name` clashes with an already-declared enum or struct type
		! name and push EC_VAR_TYPE_CLASH if so
		module subroutine check_type_clash(parser, name, pos)
			class(parser_t) :: parser
			character(len = *), intent(in) :: name
			integer, intent(in) :: pos
		end subroutine check_type_clash

		! At a site where a value is consumed (let/const init, assignment
		! RHS, return, fn/method call args, struct member init, array literal
		! elements), check whether `expr` is the special bare-enum-name form
		! (expr%is_enum_name) and push EC_ENUM_NAME_VALUE if so
		module subroutine check_enum_name_value(parser, expr)
			class(parser_t) :: parser
			type(syntax_node_t), intent(in) :: expr
		end subroutine check_enum_name_value

		! At a struct/enum declaration site, check whether `name` clashes with
		! an already-declared variable and push EC_VAR_TYPE_CLASH if so
		module subroutine check_var_clash(parser, name, pos, type_kind)
			class(parser_t) :: parser
			character(len = *), intent(in) :: name
			integer, intent(in) :: pos
			character(len = *), intent(in) :: type_kind
		end subroutine check_var_clash

		module subroutine match(parser, kind, token, what)
			class(parser_t) :: parser
			integer :: kind
			type(syntax_token_t), intent(out) :: token
			character(len = *), intent(in), optional :: what
		end subroutine match

		recursive module subroutine preprocess(parser, tokens_in, src_file, contexts)
			class(parser_t) :: parser
			type(syntax_token_t), intent(in) :: tokens_in(:)
			character(len = *), intent(in) :: src_file
			type(text_context_vector_t), intent(inout) :: contexts
		end subroutine preprocess

		module subroutine match_pre(parser, kind, tokens, token_index, context, token)
			class(parser_t) :: parser
			integer :: kind
			type(syntax_token_t), intent(in) :: tokens(:)
			integer, intent(inout) :: token_index
			type(text_context_t) :: context
			type(syntax_token_t), intent(out) :: token
		end subroutine match_pre

		! Recursive: a `use` statement parses the imported module with its own
		! parser, via parse_statement -> parse_use_statement -> parse_unit
		! (parse_control.f90), and modules may import modules.  Without the
		! attribute this is undefined behaviour -- gfortran is free to give
		! locals static storage, so a nested parse would clobber the outer
		! one's locals, including allocatable descriptors.  Caught by
		! `-fcheck=all`: "Recursive call to nonrecursive procedure 'parse_unit'"
		recursive module subroutine parse_unit(parser, unit)
			class(parser_t) :: parser
			type(syntax_node_t), intent(out) :: unit
		end subroutine parse_unit

		recursive module subroutine new_parser(parser, str_, src_file, contexts)
			type(parser_t), intent(out) :: parser
			character(len = *), intent(in) :: str_, src_file
			type(text_context_vector_t) :: contexts
		end subroutine new_parser

	end interface

!===============================================================================

contains

!===============================================================================

! You can't chain together member fn calls and their children like
! parser%current()%kind in Fortran, so use this helper fn instead

integer function current_kind(parser)
	class(parser_t) :: parser
	current_kind = parser%peek_kind(0)
end function current_kind

!********

logical function std_imported(parser, name)

	! Has `name` been brought in as a bare name by `use std::*;` or by
	! `use std::name;`?  See parser_t%std_glob and parser_t%std_names

	class(parser_t), intent(in) :: parser
	character(len = *), intent(in) :: name

	std_imported = parser%std_glob
	if (std_imported) return
	if (.not. allocated(parser%std_names)) return

	std_imported = index(parser%std_names, " "//name//" ") > 0

end function std_imported

!********

integer function peek_index(parser, offset)

	! Clamped token array index for parser%pos + offset.  Factored out of the
	! peek_* accessors below so they can read a single field directly out of
	! parser%tokens(:) without deep-copying a whole syntax_token_t (which
	! contains a value_t with a defined deep-copy assignment)

	class(parser_t) :: parser
	integer, intent(in) :: offset

	peek_index = parser%pos + offset

	if (debug > 2) print *, 'token pos ', peek_index

	if (peek_index > size(parser%tokens)) peek_index = size(parser%tokens)

end function peek_index

!********

integer function peek_kind(parser, offset)
	class(parser_t) :: parser
	integer, intent(in) :: offset
	peek_kind = parser%tokens( parser%peek_index(offset) )%kind
end function peek_kind

!===============================================================================

function current_text(parser)
	character(len = :), allocatable :: current_text
	class(parser_t) :: parser
	current_text = parser%peek_text(0)
end function current_text

!********

function peek_text(parser, offset)
	character(len = :), allocatable :: peek_text
	class(parser_t) :: parser
	integer, intent(in) :: offset
	peek_text = parser%tokens( parser%peek_index(offset) )%text
end function peek_text

!===============================================================================

subroutine current_token(parser, token)
	class(parser_t) :: parser
	type(syntax_token_t), intent(out) :: token
	call parser%peek(0, token)
end subroutine current_token

!********

subroutine peek_token(parser, offset, token)

	class(parser_t) :: parser

	type(syntax_token_t), intent(out) :: token

	integer, intent(in) :: offset

	token = parser%tokens( parser%peek_index(offset) )

end subroutine peek_token

!===============================================================================

subroutine next_token(parser, next)
	class(parser_t) :: parser
	type(syntax_token_t), intent(out) :: next
	call parser%current(next)
	parser%pos = parser%pos + 1
end subroutine next_token

!===============================================================================

integer function current_pos(parser)

	! Get the current character index.  If you want the token index, use
	! parser%pos instead
	!
	! new_span() takes a character index, not a token index -- always build
	! spans from current_pos()/peek_pos() or a token's %pos, never from
	! parser%pos directly

	class(parser_t) :: parser

	current_pos = parser%peek_pos(0)

end function current_pos

!********

integer function peek_pos(parser, offset)
	class(parser_t) :: parser
	integer, intent(in) :: offset
	peek_pos = parser%tokens( parser%peek_index(offset) )%pos
end function peek_pos

!********

integer function current_unit(parser)
	class(parser_t) :: parser
	current_unit = parser%peek_unit(0)
end function current_unit

!********

integer function peek_unit(parser, offset)
	class(parser_t) :: parser
	integer, intent(in) :: offset
	peek_unit = parser%tokens( parser%peek_index(offset) )%unit_
end function peek_unit

!********

function current_context(parser) result(context)
	class(parser_t) :: parser
	type(text_context_t) :: context

	!parser%contexts%v(parser%current_unit()), span, type_text))
	context = parser%contexts%v( parser%current_unit() )

end function current_context

!********

function parser_text(parser, beg_, end_) result(text)
	class(parser_t) :: parser
	integer, intent(in) :: beg_, end_
	type(text_context_t) :: context
	character(len = :), allocatable :: text

	!parser%context(), span, parser%context%text(cond_beg: cond_end), &
	context = parser%context()
	text = context%text(beg_: end_)

end function parser_text

!===============================================================================

subroutine parser_destroy(parser)

	! Explicitly tear down whatever parser%vars/%locs/%structs/%enums/%fns
	! still hold before parser (a per-syntax_parse()-call local, c.f.
	! syntax_parse() in core.f90) goes out of scope.  Much of this is
	! already empty by the time this runs -- syntax_parse() move_alloc's the
	! surviving state back out to state_t before returning -- but nested
	! scopes deeper than 1 (parser%vars%dicts(2:), populated while parsing a
	! multi-statement block on a single REPL line) and parser%locs (fn/
	! method param and local bindings, pushed/popped during parsing) are
	! parser-local and are never moved anywhere.  Trusting the compiler's
	! implicit deep deallocation of these nested-allocatable-value_t
	! containers is exactly what this codebase avoids everywhere else --
	! see value_array_destroy() (value.f90) and the *_destroy family in
	! types_copy.f90

	class(parser_t), intent(inout) :: parser

	call vars_destroy(parser%vars)
	call vars_destroy(parser%locs)
	call structs_destroy(parser%structs)
	call enums_destroy(parser%enums)
	call fns_destroy(parser%fns)

end subroutine parser_destroy

!===============================================================================

end module syntran__parse_m

!===============================================================================

