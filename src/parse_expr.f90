
!===============================================================================

submodule (syntran__parse_m) syntran__parse_expr

	implicit none

!===============================================================================

contains

!===============================================================================

recursive module subroutine parse_let_expr(parser, is_const, expr)

	! Parse `let x = ...` or, if is_const, `const x = ...`.  The caller has
	! only peeked the keyword -- unlike most match()-based recovery, a
	! malformed declaration here (missing name, missing `=`, ...) is common
	! enough (e.g. coming from a language where `let x = 4;` is written
	! `let x 4;` or `let x: i32 = 4;`) that it gets its own targeted
	! diagnostic (E113/E114) instead of letting match() cascade into a wall
	! of "unexpected token" errors

	class(parser_t) :: parser
	logical, intent(in) :: is_const
	type(syntax_node_t), intent(out) :: expr

	!********

	logical :: overwrite, is_blank, has_type_annotation

	integer :: io

	character(len = :), allocatable :: keyword

	type(syntax_node_t) :: right
	type(syntax_token_t) :: let, identifier, op, dummy

	type(text_span_t) :: span

	call parser%next(let)
	keyword = let%text

	if (parser%current_kind() == eof_token) then
		! Incomplete interactive line.  Fall back to the ordinary match()
		! path so the REPL still sets `expecting` and waits for the rest of
		! the statement instead of reporting E114 on a line that just hasn't
		! finished yet
		call parser%match(identifier_token, identifier)
		call parser%check_type_clash(identifier%text, identifier%pos)
		call parser%match(equals_token, op)
		call parser%parse_expr_statement(right)
	else if (parser%current_kind() /= identifier_token) then

		! No name at all, e.g. `let 5 = 3;` or `let = 3;`
		span = new_span(parser%current_pos(), &
			max(len(parser%current_text()), 1))
		call parser%diagnostics%push( &
			err_missing_let_name(parser%context(), span, keyword))

		if (.not. any(parser%current_kind() == [rbrace_token, eof_token])) then
			call parser%next(dummy)  ! discard the bad "name" token

			if (parser%current_kind() == equals_token) then
				call parser%next(dummy)
				call parser%parse_expr_statement(right)
			else
				! No `=` either; just resync to the next statement boundary
				! without consuming it
				do while (.not. any(parser%current_kind() == &
						[semicolon_token, rbrace_token, eof_token]))
					call parser%next(dummy)
				end do
			end if
		end if

		! No name was ever parsed, so there is nothing to declare.  expr's
		! unknown_type (the value_t default) keeps parse_statement() from
		! cascading an E9 on this statement
		expr%kind = literal_expr
		return

	else

		call parser%next(identifier)
		call parser%check_type_clash(identifier%text, identifier%pos)

		if (parser%current_kind() == eof_token) then
			! Incomplete interactive line; see the eof branch above
			call parser%match(equals_token, op)
			call parser%parse_expr_statement(right)
		else if (parser%current_kind() == equals_token) then
			call parser%next(op)
			call parser%parse_expr_statement(right)
		else

			! A name was parsed, but it isn't followed by `=`, e.g.
			! `let foobar 4;`, `let x;`, `let x: i32 = 4;`, or `let x == 4;`
			is_blank = parser%current_kind() == semicolon_token
			has_type_annotation = parser%current_kind() == colon_token

			span = new_span(parser%current_pos(), &
				max(len(parser%current_text()), 1))
			call parser%diagnostics%push( &
				err_missing_let_equals(parser%context(), span, keyword, &
				identifier%text, is_blank, has_type_annotation))

			if (has_type_annotation) then
				! Skip the `: type` annotation up to the `=` it should have
				! (types are inferred in syntran, so there's no real
				! annotation syntax to parse here)
				do while (.not. any(parser%current_kind() == &
						[equals_token, semicolon_token, rbrace_token, eof_token]))
					call parser%next(dummy)
				end do
			else if (is_assignment_op(parser%current_kind()) .or. &
			         parser%current_kind() == double_equals_token) then
				! Typo'd operator, e.g. `let x == 4;` or `let x += 4;`
				call parser%next(dummy)
			end if

			if (parser%current_kind() == equals_token) then
				call parser%next(dummy)
			end if

			if (any(parser%current_kind() == &
					[semicolon_token, rbrace_token, eof_token])) then
				! No initializer left to parse, e.g. `let x;` or
				! `let x: i32;`.  right's unknown_type (the value_t default)
				! records `identifier` in the symbol table as unknown_type
				! below, so a later use of it doesn't cascade an E28
				right%kind = literal_expr
			else
				call parser%parse_expr_statement(right)
			end if

			! Synthesize the `=` that was never there, for new_declaration_expr
			call new_token(op, equals_token, identifier%pos, "=")

		end if

		call parser%check_enum_name_value(right)

		if (right%val%type == void_type) then
			span = new_span(let%pos, parser%current_pos() - let%pos)
			call parser%diagnostics%push( &
				err_void_assign(parser%context(), &
				span, identifier%text))
		end if

		! `let x = null;` can never hold a struct later, as x's type is null_type
		if (right%val%type == null_type) then
			span = new_span(let%pos, parser%current_pos() - let%pos)
			call parser%diagnostics%push( &
				err_untyped_null(parser%context(), span, identifier%text))
		end if

		call new_declaration_expr(identifier, op, right, expr)

		! Increment the variable array index and save it in the expr node
		call parser%push_var(expr)

		overwrite = .true.
		if (parser%ipass == 0) overwrite = .false.

		! Insert the identifier's type into the dict and check that it hasn't
		! already been declared
		if (parser%is_loc) then
			call parser%locs%insert(identifier%text, expr%val, &
				expr%id_index, io, overwrite = overwrite, is_const = is_const)
		else
			call parser%vars%insert(identifier%text, expr%val, &
				expr%id_index, io, overwrite = overwrite, is_const = is_const)

			! Track module-level variable names (like fn_names for functions)
			if (parser%ipass == 0) call parser%var_names%push(identifier%text)
		end if

		if (io /= exit_success) then
			span = new_span(identifier%pos, len(identifier%text))
			call parser%diagnostics%push( &
				err_redeclare_var(parser%context(), &
				span, identifier%text))
		end if

	end if

end subroutine parse_let_expr

!===============================================================================

recursive module subroutine parse_expr_statement(parser, expr)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: expr

	!********

	logical :: is_op_allowed, is_const_var

	integer :: ltype, rtype, pos0, lrank, rrank, search_io, ndiag0, &
		field_id, field_io, root_val_type, lhs_root_type, lhs_root_arr_type, &
		lhs_root_rank

	type(value_t) :: field_val, self_val

	type(syntax_node_t) :: right
	type(syntax_token_t) :: identifier, op

	type(text_span_t) :: span

	!print *, 'starting parse_expr_statement()'

	! parse_let_expr() handles malformed declarations itself (missing `=`,
	! missing name, etc. -- E113/E114) and still returns a single targeted
	! diagnostic, so dispatch here just on the keyword instead of requiring
	! the full `let|const IDENT =` lookahead
	if (parser%peek_kind(0) == const_keyword) then
		call parser%parse_let_expr(.true., expr)
		return
	end if

	if (parser%peek_kind(0) == let_keyword) then
		call parser%parse_let_expr(.false., expr)
		return
	end if

	! Handle qualified assignment: mod::var = value, mod::arr[i] = value,
	! or mod::struct.field = value
	if (parser%peek_kind(0) == identifier_token .and. &
	    parser%peek_kind(1) == double_colon_token) then

		pos0 = parser%pos
		ndiag0 = parser%diagnostics%len_

		! Parse the qualified name (mod::var or mod1::mod2::var)
		call parser%match(identifier_token, identifier)
		expr%module_prefix = identifier%text

		call parser%match(double_colon_token, op)

		call parser%match(identifier_token, identifier)

		! Handle nested namespaces: mod1::mod2::var
		do while (parser%current_kind() == double_colon_token)
			expr%module_prefix = expr%module_prefix // "::" // identifier%text
			call parser%match(double_colon_token, op)
			call parser%match(identifier_token, identifier)
		end do

		! `mod::EnumName.Variant` can never be an assignment target (enum
		! variants aren't assignable), same rationale as the unqualified
		! EnumName.Variant check below.  Rewind and let parse_expr dispatch to
		! parse_qualified_expr -> parse_enum_access instead of misreading this
		! as an undeclared qualified variable
		if (parser%current_kind() == dot_token .and. &
			parser%enums%exists(expr%module_prefix // "::" // identifier%text)) then
			parser%pos = pos0
			call parser%parse_expr(expr=expr)
			return
		end if

		! Look up the qualified variable
		expr%identifier = identifier
		is_const_var = .false.
		call parser%vars%search(expr%module_prefix // "::" // identifier%text, &
			expr%id_index, search_io, expr%val, is_const = is_const_var)
		root_val_type = expr%val%type

		! Capture the pre-subscript LHS type so the compound-substring-
		! assignment ban below (E111) can check it before parse_subscripts
		! narrows expr%val
		lhs_root_type = expr%val%type
		lhs_root_arr_type = unknown_type
		lhs_root_rank = 0
		if (lhs_root_type == array_type .and. allocated(expr%val%array)) then
			lhs_root_arr_type = expr%val%array%type
			lhs_root_rank = expr%val%array%rank
		end if

		! Parse subscripts and dot access for qualified names
		call parser%parse_subscripts(expr)

		if (parser%peek_kind(0) == dot_token) then
			if (search_io /= exit_success) then
				span = new_span(identifier%pos, len(identifier%text))
				call parser%diagnostics%push( &
					err_undeclare_var(parser%contexts%v(identifier%unit_), span, identifier%text, &
					parser%vars%closest(identifier%text)))
			end if

			call parser%parse_dot(expr)
			! Return early only on actual error (no member, not a method
			! call or fn-typed-member call -- c.f. the same exception in
			! the unqualified branch below)
			if (.not. allocated(expr%member) .and. &
			    expr%kind /= method_call_expr .and. &
			    expr%kind /= fn_call_expr .and. &
			    expr%kind /= fn_call_intr_expr .and. &
			    expr%kind /= fn_call_ptr_expr) then
				return
			end if
		end if

		if (.not. is_assignment_op(parser%current_kind()) .or. &
		    chain_has_call(expr)) then
			! Not an assignment, rewind and let parse_expr handle it.  A call's
			! result can't be assigned to, so parse_expr leaves the `=` for an
			! E20, like `f(x) = 1`.  Also
			! discard any diagnostics pushed during this speculative parse
			! (e.g. from parse_subscripts/parse_dot) since parse_expr will
			! re-parse the same tokens and re-push them, causing duplicates
			parser%pos = pos0
			parser%diagnostics%len_ = ndiag0

			! The discarded diagnostics included an E20 whose position is
			! remembered for de-duping in match().  Forget it, or the re-parse
			! is a "second" failure at that position and its E20 is dropped
			parser%last_e20_pos = 0
		else
			! It's a qualified assignment

			if (expr%module_prefix == "std") then
				span = new_span(identifier%pos, len(identifier%text))
				call parser%diagnostics%push( &
					err_immutable_var(parser%context(), span, &
					expr%module_prefix // "::" // identifier%text))
			else if (root_val_type == file_type .and. allocated(expr%member)) then
				span = new_span(expr%member%identifier%pos, len(expr%member%identifier%text))
				call parser%diagnostics%push( &
					err_readonly_file_member(parser%context(), span, &
					expr%member%identifier%text, &
					expr%module_prefix // "::" // identifier%text))
			else if (is_const_var .and. search_io == exit_success) then
				span = new_span(identifier%pos, len(identifier%text))
				call parser%diagnostics%push( &
					err_const_assign(parser%context(), span, &
					expr%module_prefix // "::" // identifier%text))
			end if

			if (search_io /= exit_success .and. .not. allocated(expr%member)) then
				span = new_span(identifier%pos, len(identifier%text))
				call parser%diagnostics%push( &
					err_undeclare_var(parser%contexts%v(identifier%unit_), span, identifier%text, &
					parser%vars%closest(identifier%text)))
			end if

			expr%is_loc = .false.

			call parser%next(op)
			call parser%parse_expr_statement(right)

			expr%kind = assignment_expr
			expr%op   = op
			call syntax_node_move(right, expr%right)

			ltype = expr%val%type
			rtype = expr%right%val%type

			is_op_allowed = is_binary_op_allowed_val(expr%val, op%kind, expr%right%val)

			if (.not. is_op_allowed) then
				span = new_span(op%pos, len(op%text))
				call parser%diagnostics%push( &
					err_binary_types(parser%context(), &
					span, op%text, &
					type_name(expr%val), &
					type_name(expr%right%val)))
			end if

			if (ltype == array_type .and. rtype == array_type) then
				lrank = expr%val%array%rank
				rrank = expr%right%val%array%rank

				if (lrank /= rrank) then
					span = new_span(op%pos, len(op%text))
					call parser%diagnostics%push( &
						err_binary_ranks(parser%context(), &
						span, op%text, lrank, rrank))
				end if
			end if

			! `s[1:3] += "x"` etc.: a fixed-width character subscript/slice
			! can't grow or shrink, so `+=` (the only compound op that
			! survives is_binary_op_allowed_val for str operands) can't be
			! given it a sound meaning here.  Whole-string ops (`s += "x"`,
			! `v[0] += "x"`, `v[0:2] += "x"`) stay legal
			!
			! Fortran doesn't short-circuit `.and.`, so size() can only be reached
			! once lsubscripts is known to be allocated (c.f. the unqualified
			! branch below)
			if (op%kind == plus_equals_token .and. allocated(expr%lsubscripts)) then
				if (lhs_root_type == str_type .or. &
				    (lhs_root_arr_type == str_type .and. &
				     size(expr%lsubscripts) == lhs_root_rank + 1)) then
					span = new_span(op%pos, len(op%text))
					call parser%diagnostics%push( &
						err_compound_substr(parser%context(), span, op%text))
				end if
			end if

			return
		end if
	end if

	if (parser%peek_kind(0) == identifier_token .and. &
	    parser%peek_kind(1) == dot_token .and. &
	    parser%enums%exists(parser%current_text())) then

		! `EnumName.Variant` can never be an assignment target (enum variants
		! aren't assignable), so route straight to the general expression
		! parser (parse_primary_expr -> parse_enum_access handles it from
		! here).  This skips the speculative assignment-parse logic below,
		! which would otherwise treat the leading identifier as an undeclared
		! struct-instance variable and error out before ever checking whether
		! this is actually an assignment
		call parser%parse_expr(expr=expr)
		return

	end if

	if (parser%peek_kind(0) == identifier_token) then

		! There may or may not be a subscript expression after an identifier, so
		! we can't know how many spaces ahead an equals_token might be without
		! looking ahead

		! %pos is the lexer token index, %current_pos() is the character index!
		pos0 = parser%pos
		ndiag0 = parser%diagnostics%len_

		!print *, "assign expr"

		call parser%match(identifier_token, identifier)

		! this makes `identifier` a redundant copy, although a convenient
		! shorthand. we need expr%identifier for error handling inside
		! parse_subscripts()
		expr%identifier = identifier;

		!print *, "ident = ", identifier%text

		! Parse array subscript indices if present

		! Subscript can appear in assignment expr but not let expr, because let
		! must initialize the whole array.  Similarly for dot member access

		! Delay the error-handling on search_io because we might end up rewinding

		is_const_var = .false.
		call parser%search(identifier%text, expr%id_index, search_io, expr%val, &
			expr%is_loc, is_const = is_const_var)
		root_val_type = expr%val%type

		! Check if this is an implicit field access inside a method body
		if (parser%in_method .and. search_io /= exit_success) then
			call parser%method_struct%vars%search(identifier%text, field_id, field_io, field_val)
			if (field_io == exit_success) then
				! Transform to dot_expr("0self", field) for assignment LHS
				call parser%locs%search("0self", expr%id_index, search_io, self_val)
				expr%is_loc = .true.

				! Reject writes in const fn
				if (parser%in_const_method) then
					span = new_span(identifier%pos, len(identifier%text))
					call parser%diagnostics%push( &
						err_const_assign(parser%context(), span, identifier%text))
				end if

				allocate(expr%member)
				expr%member%id_index   = field_id
				expr%member%val        = field_val
				expr%member%identifier = identifier
				call parser%parse_subscripts(expr%member)
				! Call value_copy() directly instead of `=`: with expr%member nested inside expr,
				! gfortran's defined-assignment temp shallow-copies the source and then
				! deep-frees the shared nested allocatables (fn_ret%array of a fn-typed
				! member), leaving expr%member%val dangling.  c.f. syntax_token_copy()
				call value_copy(expr%val, expr%member%val)
				if (parser%current_kind() == dot_token) then
					expr%member%identifier = identifier
					call parse_dot_core(parser, expr%member)
					call value_copy(expr%val, expr%member%val)
				end if
				is_const_var = .false.
			end if
		end if

		! Capture the pre-subscript LHS type (a plain var, or field_val for
		! an implicit self-field access above) so the compound-substring-
		! assignment ban below (E111) can check it before parse_subscripts
		! narrows expr%val
		lhs_root_type = expr%val%type
		lhs_root_arr_type = unknown_type
		lhs_root_rank = 0
		if (lhs_root_type == array_type .and. allocated(expr%val%array)) then
			lhs_root_arr_type = expr%val%array%type
			lhs_root_rank = expr%val%array%rank
		end if

		call parser%parse_subscripts(expr)

		if (parser%peek_kind(0) == dot_token) then
			!print *, "dot token"

			if (search_io /= exit_success .and. .not. allocated(expr%member)) then
				span = new_span(identifier%pos, len(identifier%text))
				call parser%diagnostics%push( &
					err_undeclare_var(parser%contexts%v(identifier%unit_), &
					span, identifier%text, &
					parser%vars%closest(identifier%text)))
			end if

			if (.not. allocated(expr%member)) then
				call parser%parse_dot(expr)
				! Return early only on actual error (no member, not a method
				! call or fn-typed-member call, e.g. `s.f(x);`)
				if (.not. allocated(expr%member) .and. &
				    expr%kind /= method_call_expr .and. &
				    expr%kind /= fn_call_expr .and. &
				    expr%kind /= fn_call_intr_expr .and. &
				    expr%kind /= fn_call_ptr_expr) then
					!print *, "RETURNING ******"
					return
				end if
			end if

		end if

		if (.not. is_assignment_op(parser%current_kind()) .or. &
		    chain_has_call(expr)) then
			! Rewind and do the default case (same as outside the assignment if
			! block).  Could use goto or probably refactor somehow.  A call's
			! result can't be assigned to, c.f. the qualified branch above
			parser%pos = pos0
			!print *, "rewinding ********"
			!print *, 'pos0 = ', pos0
			! Discard diagnostics pushed during this speculative parse (e.g.
			! from parse_subscripts/parse_dot above): parse_expr below
			! re-parses the same tokens and would otherwise re-push them,
			! causing duplicates
			parser%diagnostics%len_ = ndiag0
			parser%last_e20_pos = 0  ! see the rewind above
			call parser%parse_expr(expr=expr)
			return
		end if
		!print *, 'parsing assignment'

		! Block assignment to a const variable (covers plain, compound,
		! subscript, and member cases — all share this code path)
		if (root_val_type == file_type .and. allocated(expr%member)) then
			span = new_span(expr%member%identifier%pos, len(expr%member%identifier%text))
			call parser%diagnostics%push( &
				err_readonly_file_member(parser%context(), span, &
				expr%member%identifier%text, identifier%text))
		else if (is_const_var .and. search_io == exit_success) then
			span = new_span(identifier%pos, len(identifier%text))
			call parser%diagnostics%push( &
				err_const_assign(parser%context(), span, identifier%text))
		end if

		call parser%next(op)
		call parser%parse_expr_statement(right)
		call parser%check_enum_name_value(right)
		!print *, "1a right index = ", right%right%id_index

		! regular vs compound assignment exprs are denoted by the op.  all of
		! them are the same kind
		expr%kind = assignment_expr

		expr%identifier = identifier
		expr%op         = op
		call syntax_node_move(right, expr%right)

		!print *, 'expr ident text = ', expr%identifier%text
		!print *, 'op = ', op%text

		! Get the identifier's type and index from the dict and check that it
		! has been declared, unless it is a struct which has already been looked
		! up above
		if (.not. allocated(expr%member)) then
			if (search_io /= exit_success) then
				span = new_span(identifier%pos, len(identifier%text))
				call parser%diagnostics%push( &
					err_undeclare_var(parser%contexts%v(identifier%unit_), &
					span, identifier%text, &
					parser%vars%closest(identifier%text)))
				!print *, "undeclared var 2"
				!print *, "identifier = ", identifier%text
			end if
		end if

		!print *, 'type = ', kind_name(expr%val%type)
		!print *, 'allocated(expr%val%array) = ', allocated(expr%val%array)

		ltype = expr%val%type
		rtype = expr%right%val%type

		is_op_allowed = is_binary_op_allowed_val(expr%val, op%kind, expr%right%val)

		! is_binary_op_allowed_val() can't push diagnostics itself, since it
		! doesn't have the parser
		if (.not. is_op_allowed) then
			!print *, 'bin not allowed in parse_expr_statement'
			span = new_span(op%pos, len(op%text))
			call parser%diagnostics%push( &
				err_binary_types(parser%context(), &
				span, op%text, &
				type_name(expr%val), &
				type_name(expr%right%val)))
		end if

		if (ltype == array_type .and. rtype == array_type) then

			lrank = expr%val%array%rank
			rrank = expr%right%val%array%rank

			if (lrank /= rrank) then
				span = new_span(op%pos, len(op%text))
				call parser%diagnostics%push( &
					err_binary_ranks(parser%context(), &
					span, op%text, &
					lrank, &
					rrank))
			end if
		end if

		! `s[1:3] += "x"` etc.: a fixed-width character subscript/slice can't
		! grow or shrink, so `+=` (the only compound op that survives
		! is_binary_op_allowed_val for str operands) can't be given a sound
		! meaning here.  Whole-string ops (`s += "x"`, `v[0] += "x"`,
		! `v[0:2] += "x"`) stay legal
		!
		! Fortran doesn't short-circuit `.and.`, so size() can only be reached
		! once lsubscripts is known to be allocated (e.g. `sum_ += ` with a
		! missing rhs has none)
		if (op%kind == plus_equals_token .and. allocated(expr%lsubscripts)) then
			if (lhs_root_type == str_type .or. &
			    (lhs_root_arr_type == str_type .and. &
			     size(expr%lsubscripts) == lhs_root_rank + 1)) then
				span = new_span(op%pos, len(op%text))
				call parser%diagnostics%push( &
					err_compound_substr(parser%context(), span, op%text))
			end if
		end if

		return

	end if

	call parser%parse_expr(expr=expr)
	!call parser%match(semicolon_token, semi)

end subroutine parse_expr_statement

!===============================================================================

recursive module subroutine parse_expr(parser, parent_prec, expr)

	! In episode 3, Immo renamed this fn to "ParseBinaryExpression()", but
	! I consider that confusing because the result could be either unary or
	! binary

	class(parser_t) :: parser

	integer, optional, intent(in) :: parent_prec
	type(syntax_node_t), intent(out) :: expr

	!********

	integer :: parent_precl, prec, ltype, rtype, rarrtype, lrank, rrank

	logical :: is_op_allowed

	type(syntax_node_t) :: right, bin_tmp
	type(syntax_token_t) :: op
	type(text_span_t) :: span

	if (debug > 1) print *, 'parse_expr'
	if (debug > 1) print *, 'pos = ', parser%pos

	parent_precl = 0
	if (present(parent_prec)) parent_precl = parent_prec

	prec = get_unary_op_prec(parser%current_kind())
	if (prec /= 0 .and. prec >= parent_precl) then

		call parser%next(op)
		call parser%parse_expr(prec, right)
		call new_unary_expr(op, right, expr)

		rtype = right%val%type
		if (rtype == array_type) rarrtype = expr%right%val%array%type

		if (.not. is_unary_op_allowed(op%kind, rtype, rarrtype)) then

			span = new_span(op%pos, len(op%text))
			call parser%diagnostics%push( &
				err_unary_types(parser%context(), span, op%text, &
				type_name(expr%right%val)))

		end if

	else
		call parser%parse_primary_expr(expr)
	end if

	do
		prec = get_binary_op_prec(parser%current_kind())
		if (prec == 0 .or. prec <= parent_precl) exit

		call parser%next(op)
		if (op%kind == double_star_token) then
			! `**` is right-associative, like Fortran:  `a ** b ** c` is
			! `a ** (b ** c)`.  Parsing the right operand with a parent
			! precedence one lower lets another `**` nest into it.  That is
			! also the precedence of the unary ops, so `a ** -b` still works
			call parser%parse_expr(prec - 1, right)
		else
			call parser%parse_expr(prec, right)
		end if
		call new_binary_expr(expr, op, right, bin_tmp)
		call syntax_node_move_into(bin_tmp, expr)

		ltype = expr%left %val%type
		rtype = expr%right%val%type

		is_op_allowed = is_binary_op_allowed_val(expr%left%val, op%kind, expr%right%val)

		if (.not. is_op_allowed) then

			!print *, 'bin not allowed in parse_expr'

			span = new_span(op%pos, len(op%text))
			call parser%diagnostics%push( &
				err_binary_types(parser%context(), &
				span, op%text, &
				type_name(expr%left%val), &
				type_name(expr%right%val)))

		end if

		if (ltype == array_type .and. rtype == array_type &
				.and. op%kind /= matmul_token) then
			!print *, 'double array operation'

			lrank = expr%left %val%array%rank
			rrank = expr%right%val%array%rank

			!print *, 'left  rank = ', lrank
			!print *, 'right rank = ', rrank

			if (lrank /= rrank) then
				span = new_span(op%pos, len(op%text))
				call parser%diagnostics%push( &
					err_binary_ranks(parser%context(), &
					span, op%text, &
					lrank, &
					rrank))
			end if
		end if

	end do

end subroutine parse_expr

!===============================================================================

recursive module subroutine parse_primary_expr(parser, expr)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: expr

	!********

	logical :: bool, exists, is_var, dummy_is_loc, is_ufcs_recv

	integer :: dummy_id, dummy_io, recv_pos

	type(value_t) :: dummy_val

	type(syntax_token_t) :: left, right, keyword, token

	if (debug > 1) print *, 'parse_primary_expr'

	! Where a parenthesized, array, or str receiver of a method-sugar call starts
	recv_pos = parser%current_pos()
	is_ufcs_recv = .false.

	select case (parser%current_kind())

		case (lparen_token)

			! Left and right parens are not explicitly included as nodes in the
			! parse tree, they just change the connectivity of the tree

			call parser%next(left)

			! These two lines are the difference between allowing statement
			! "a = (b = 1)" or not.  Note that "a = b = 1" is allowed either way

			!expr  = parser%parse_expr()
			call parser%parse_expr_statement(expr)

			call parser%match(rparen_token, right)
			is_ufcs_recv = .true.

		case (if_keyword)

			! An `if` which is used as a value.  A statement that starts with `if`
			! is parsed by parse_statement() instead
			call parser%parse_if_expr(expr)

		case (lbracket_token)

			! Brackets are matched within parse_array_expr
			call parser%parse_array_expr(expr)
			is_ufcs_recv = .true.

			!print *, '2 expr%val%type = ', expr%val%type
			!print *, '2 expr%val%array%type = ', expr%val%array%type

		case (true_keyword, false_keyword)

			call parser%next(keyword)
			bool = keyword%kind == true_keyword
			call new_bool(bool, expr)

			!print *, 'expr%val%sca%bool = ', expr%val%sca%bool

		case (null_keyword)

			! The value of an optional (`?Struct`) that holds nothing
			call parser%next(keyword)
			expr%kind = literal_expr
			expr%val%type = null_type

		case (identifier_token)

			!print *, "parser%peek_kind(1) = ", kind_name(parser%peek_kind(1))

			if (parser%peek_kind(1) == double_colon_token) then
				! Qualified name like `std::println()` or `mod::fn()`
				call parser%parse_qualified_expr(expr)

			else if (parser%enums%exists(parser%current_text())) then
				! The current identifier is a registered enum type name.
				! Checked first and unconditionally (rather than folded into
				! the peek_kind(1)-driven branches below) so that a bare enum
				! name is recognized no matter what token follows it -- e.g.
				! `for s in Suit { ... }` has `{` right after `Suit`, which
				! would otherwise be caught by the struct-instance-vs-block
				! ambiguity branch below and misread as an undeclared
				! variable.  Enum type names and fn/struct names live in
				! separate namespaces, so this never shadows a fn call or
				! struct instantiator of the same name
				if (parser%peek_kind(1) == lparen_token) then
					! Reverse cast, e.g. `Suit(2)`
					call parser%parse_enum_cast(expr)
				else if (parser%peek_kind(1) == dot_token) then
					! Enum variant access, e.g. `Dir.North`
					call parser%parse_enum_access(expr)
				else
					! Bare enum type name, e.g. `Suit` used as an array-of-
					! all-variants value (for `size(Suit)`, `for s in Suit`,
					! etc).  Unlike `.`/`(` above, a bare name *can* collide
					! with a variable of the same name -- check_type_clash()
					! (called at every variable-binding site) now makes that
					! collision a hard error (EC_VAR_TYPE_CLASH), so in valid
					! programs `is_var` is always false here.  The live-variable
					! tiebreak below still runs anyway, purely as error recovery
					! so parsing doesn't cascade after that diagnostic fires
					call parser%search(parser%current_text(), dummy_id, &
						dummy_io, dummy_val, dummy_is_loc)
					is_var = dummy_io == exit_success

					if (is_var) then
						call parser%parse_name_expr(expr)
					else
						call parser%parse_enum_name_expr(expr)
						if (parser%current_kind() == lbracket_token) then
							call parser%diagnostics%push(err_enum_index( &
								parser%context(), &
								new_span(expr%identifier%pos, len(expr%identifier%text)), &
								expr%val%enum_name))
							! Error recovery: consume the subscripts so
							! parsing doesn't cascade, but don't attach them
							! to expr -- an enum-array literal has no
							! subscript support
							block
								type(syntax_node_t) :: dummy_expr
								dummy_expr%val%type = unknown_type
								call parser%parse_subscripts(dummy_expr)
							end block
						end if
					end if
				end if

			else if (parser%peek_kind(1) == lparen_token) then
				call parser%parse_fn_call(fn_call=expr)
				if (parser%current_kind() == lbracket_token) then
					call parser%parse_subscripts(expr)
				end if
				! A fn that is called before it is declared has an unknown type in
				! pass 0.  parse_dot() swallows the member chain of an unknown
				! receiver, instead of leaving a stray `.name` for an E28
				if (parser%current_kind() == dot_token .and. &
						(expr%val%type == struct_type .or. &
						expr%val%type == unknown_type)) then
					call parser%parse_dot(expr)
				else if (parser%current_kind() == dot_token) then
					call parse_ufcs_tail(parser, expr)
				end if
			else if (parser%peek_kind(1) == lbrace_token) then

				! There is an ambiguity here because struct instantiators and
				! block statements both look similar, using braces{}.  Compare
				! an if statement:
				!
				!     if my_bool
				!     { ...
				!     }
				!
				!
				! To a struct instantiator:
				!
				!     let my_struct = Struct
				!     { ...
				!     };
				!
				! We resolve this by looking up the identifier ("my_bool" vs
				! "Struct") in the structs dict.  Alternatively, I could change
				! syntran to use a different token for struct instantiators,
				! e.g. `.{`, but I prefer this solution.

				! The exists() method is not strictly needed.  Search could work
				! and simplify the code.  I was experimenting while debugging
				! memory issue, but exists is not necessary.  On the other hand,
				! it might be more optimal to check existence w/o copying an
				! output val (which could containt big nested dict types)

				!print *, "text = ", parser%current_text()
				!dummy = parser%structs%search(parser%current_text(), dummy_id, io)
				exists = parser%structs%exists(parser%current_text())
				!deallocate(dummy%members)
				!deallocate(dummy%vars)
				!print *, "io = ", io

				!if (io == 0) then
				if (exists) then
					call parser%parse_struct_instance(expr)
					!print *, "back in parse_expr.f90"
				else
					! Same as default case below
					call parser%parse_name_expr(expr)
				end if

			else
				call parser%parse_name_expr(expr)
			end if

		case (f32_token)

			call parser%match(f32_token, token)
			call new_f32(token%val%sca%f32, expr)

			! Keep the source text, which the Fortran backend writes out as is
			! instead of the rounded value
			expr%identifier = token

		case (f64_token)

			call parser%match(f64_token, token)
			call new_f64(token%val%sca%f64, expr)

			! Keep the source text, which the Fortran backend writes out as is
			! instead of the rounded value
			expr%identifier = token

		case (str_token)

			call parser%match(str_token, token)
			call new_str(token%val%str%s, expr)
			is_ufcs_recv = .true.

		case (i64_token)

			call parser%match(i64_token, token)
			call new_i64(token%val%sca%i64, expr)

		case (i32_token)

			call parser%match(i32_token, token)
			call new_i32(token%val%sca%i32, expr)

			if (debug > 1) print *, 'token = ', expr%val%to_str()

		case default

			! Every other token kind can't start an expression at all (vs.
			! the cases above, which match a specific literal kind), so
			! naming i32_token as what's "expected" here would be misleading
			call parser%match(i32_token, token, what = "an expression")
			call new_i32(token%val%sca%i32, expr)

	end select

	if (is_ufcs_recv) call parse_ufcs_tail(parser, expr, recv_pos)

end subroutine parse_primary_expr

!===============================================================================

recursive module subroutine parse_name_expr(parser, expr)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: expr

	!********

	integer :: io, id_index, field_id, field_io, slot, i

	logical :: is_loc, skipped

	type(syntax_token_t) :: identifier
	type(text_span_t) :: span

	type(value_t) :: var, field_val
	character(len = :), allocatable :: suggest

	type(fn_t), pointer :: fn

	type(syntax_node_t) :: recv

	! Variable name expression

	call parser%match(identifier_token, identifier)

	!print *, "RHS identifier = ", identifier%text
	!print *, "parser%is_loc = ", parser%is_loc
	!print *, '%current_kind() = ', kind_name(parser%current_kind())

	!print *, 'searching'

	call parser%search(identifier%text, id_index, io, var, is_loc)

	if (is_loc) then
		call new_name_expr(identifier, var, expr)
		expr%id_index = id_index
		expr%is_loc = .true.
	else
		call new_name_expr(identifier, var, expr)
		expr%id_index = id_index
		expr%is_loc = .false.

		if (io /= 0) then

			! Check if this is a struct field name in scope via implicit self
			if (parser%in_method) then
				call parser%method_struct%vars%search(identifier%text, field_id, field_io, field_val)
				if (field_io == exit_success) then
					! Build dot_expr("0self", field) inline
					expr%kind       = dot_expr
					expr%id_index   = parser%self_loc_id
					expr%is_loc     = .true.
					expr%identifier = identifier
					allocate(expr%member)
					expr%member%id_index   = field_id
					expr%member%val        = field_val
					expr%member%identifier = identifier
					call parser%parse_subscripts(expr%member)
					call value_copy(expr%val, expr%member%val)
					if (parser%current_kind() == dot_token) then
						recv = expr   ! dot_expr("0self", field), before parse_dot() rewrites expr%member
						call parse_dot_core(parser, expr%member)
						if (is_call_node(expr%member)) then
							call splice_implicit_self_call(parser, recv, expr)
						else
							call value_copy(expr%val, expr%member%val)
						end if
						call parse_ufcs_tail(parser, expr, identifier%pos)
					end if
					return
				end if
			end if

			! A bare fn name (not followed by "(") is a fn-pointer reference:
			! it evaluates to a fn_type value carrying the target's id_index,
			! param types, and return type.  Only user-defined fns with
			! by-value-only params are pointer-able in v1 -- intrinsics,
			! methods, and fns with any &ref param get E87 (a fn-pointer
			! signature has no way to express ref-ness, so silently allowing
			! this would drop reference semantics on an indirect call)
			slot = parser%fns%find(identifier%text)
			if (slot /= 0) then
				fn => parser%fns%get(slot)
				span = new_span(identifier%pos, len(identifier%text))

				if (fn%is_intr) then
					call parser%diagnostics%push( &
						err_fn_ptr_unsupported(parser%context(), &
						span, identifier%text, &
						"intrinsic functions are not fn-pointer-able"))
					expr%val%type = unknown_type
					call parser%skip_juxtaposed_arg()
				else if (fn%is_method) then
					! Believed unreachable: parser%fns%find(identifier%text)
					! above looks up the *unmangled* name, but every method
					! is registered under a mangled "0Struct::name" key (c.f.
					! parse_method_declaration), so a bare method name never
					! matches here. Kept as defence-in-depth in case that
					! registration convention ever changes. The two paths
					! that actually reach E87 for methods today are the dot
					! form `c.get` (this subroutine's caller, parse_dot) and
					! the bare-sibling-method-name fallback further below in
					! this subroutine
					call parser%diagnostics%push( &
						err_fn_ptr_unsupported(parser%context(), &
						span, identifier%text, &
						"struct methods are not fn-pointer-able"))
					expr%val%type = unknown_type
					call parser%skip_juxtaposed_arg()
				else if (allocated(fn%node%is_ref) .and. any(fn%node%is_ref)) then
					call parser%diagnostics%push( &
						err_fn_ptr_unsupported(parser%context(), &
						span, identifier%text, &
						"functions with &ref parameters are not fn-pointer-able"))
					expr%val%type = unknown_type
					call parser%skip_juxtaposed_arg()
				else
					! A pointer-able fn followed directly by an operand, e.g.
					! `dbl 3`, is a call that is missing its parens.  A bare
					! fn ref that ends the expression is legal, so this is
					! only an error when something follows
					call parser%skip_juxtaposed_arg(skipped)
					if (skipped) then
						call parser%diagnostics%push( &
							err_fn_missing_parens(parser%context(), &
							span, identifier%text))
						expr%val%type = unknown_type
						return
					end if

					expr%kind = fn_ref_expr
					expr%identifier = identifier
					expr%id_index = parser%fns%id_at(slot)
					expr%is_loc = .false.
					expr%val%type = fn_type
					expr%val%sca%fn_index = expr%id_index
					if (allocated(fn%params)) then
						allocate(expr%val%fn_params( size(fn%params) ))
						do i = 1, size(fn%params)
							expr%val%fn_params(i) = fn%params(i)
						end do
					else
						allocate(expr%val%fn_params(0))
					end if
					allocate(expr%val%fn_ret)
					expr%val%fn_ret = fn%type
				end if
				return
			end if

			! A bare sibling-method name inside a method body (e.g. `get` in
			! `let f = get;` from inside another method of the same struct)
			! is also an attempt to take a fn pointer to a method -- E87,
			! same as the dot form `c.get` above.  `parser%fns%find()`
			! above never matches here since methods are only registered
			! under the mangled "0Struct::name" key; without this check the
			! name falls through to a bogus "undeclared variable" below
			! (with an unrelated closest-match suggestion), just like the
			! bare-name self-method *call* fallback in parse_fn_call
			! (parse_fn.f90) that this mirrors
			if (parser%in_method) then
				slot = parser%fns%find( &
					"0" // unqualified_name(parser%method_struct_name) // "::" // identifier%text)
				if (slot /= 0) then
					span = new_span(identifier%pos, len(identifier%text))
					call parser%diagnostics%push( &
						err_fn_ptr_unsupported(parser%context(), &
						span, identifier%text, &
						"struct methods are not fn-pointer-able"))
					expr%val%type = unknown_type
					call parser%skip_juxtaposed_arg()
					return
				end if
			end if

			!print *, "undeclared var 3"
			! A close variable name wins (e.g. a misspelled boolean in
			! `if my_bewl { ... }`); only fall back to a struct-name
			! suggestion (e.g. a misspelled instantiator `Poimt{...}`) when no
			! variable is close enough
			suggest = parser%vars%closest(identifier%text)
			if (len(suggest) == 0) suggest = parser%structs%closest(identifier%text)

			span = new_span(identifier%pos, len(identifier%text))
			call parser%diagnostics%push( &
				err_undeclare_var(parser%contexts%v(identifier%unit_), &
				span, identifier%text, suggest))
		end if
	end if

	!print *, 'type = ', kind_name(expr%val%type)
	!print *, 'allocated(expr%val%array) = ', &
	!	allocated(expr%val%array)

	!print *, '%current_kind() = ', kind_name(parser%current_kind())
	call parser%parse_subscripts(expr)

	!print *, "expr%val%type = ", kind_name(expr%val%type)

	!print *, "tail parse_dot"
	call parser%parse_dot(expr)

end subroutine parse_name_expr

!===============================================================================

recursive module subroutine skip_juxtaposed_arg(parser, skipped)

	! Error recovery after a fn name that is missing its parens, e.g. `len s`
	! or `dbl 3`.  If the next token can start an operand, parse and discard it
	! so that the caller doesn't cascade into an "expected `;`" error.  Any
	! diagnostics from the discarded operand are still reported.
	!
	! Parens and unary `-`/`!` are deliberately not treated as operands: `(` is
	! a real call, and `-`/`!` are ambiguous with binary operators

	class(parser_t) :: parser
	logical, intent(out), optional :: skipped

	!********

	logical :: is_operand

	type(syntax_node_t) :: dummy

	select case (parser%current_kind())
	case (identifier_token, i32_token, i64_token, f32_token, f64_token, &
			str_token, true_keyword, false_keyword, null_keyword, lbracket_token)
		is_operand = .true.
	case default
		is_operand = .false.
	end select

	if (present(skipped)) skipped = is_operand
	if (.not. is_operand) return

	call parser%parse_primary_expr(dummy)

end subroutine skip_juxtaposed_arg

!===============================================================================

module subroutine build_method_call_node(parser, node, receiver, &
		method_fn, method_fn_id, identifier, call_args, call_is_ref, &
		pos_args, lparen_pos, rparen_pos)

	! Validate explicit args against method_fn's signature and build the
	! method_call_expr `node`, with `receiver` inserted as the implicit
	! by-ref self arg.  Shared by parse_dot (`recv.method()`) and
	! parse_fn_call's self-method fallback (bare `method()` inside another
	! method of the same struct)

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

	!********

	integer :: i, method_i

	logical, allocatable :: alias_mut(:)

	type(text_span_t), allocatable :: alias_spans(:)

	character(len = :), allocatable :: param_name

	logical :: param_is_ref, param_is_const_ref

	logical(kind = 1), allocatable :: eff_is_ref(:)
	logical(kind = 1) :: eff_is_ref_i

	type(text_span_t) :: span

	type(value_t) :: param_val

	! Default: caller's literal `&` marker.  Overwritten below per-arg when the
	! method's signature is known, to allow `&const` params to auto-borrow a
	! bare-name arg without requiring an explicit `&` at the call site.
	if (call_args%len_ > 0) eff_is_ref = call_is_ref%v(1: call_args%len_)

	! Validate explicit arg count.
	! method_fn%params holds only explicit params (self is NOT included there).
	! method_fn%node%params / is_ref / is_const_ref include self at index 1.
	if (allocated(method_fn%node)) then
		if (allocated(method_fn%params)) then
			if (size(method_fn%params) /= call_args%len_) then
				span = new_span(lparen_pos, rparen_pos - lparen_pos + 1)
				call parser%diagnostics%push( &
					err_bad_arg_count(parser%context(), &
					span, identifier%text, size(method_fn%params), call_args%len_))
				node%val%type = unknown_type
				return
			end if
		else if (call_args%len_ /= 0) then
			span = new_span(lparen_pos, rparen_pos - lparen_pos + 1)
			call parser%diagnostics%push( &
				err_bad_arg_count(parser%context(), &
				span, identifier%text, 0, call_args%len_))
			node%val%type = unknown_type
			return
		end if

		! Validate each explicit arg.
		! node%is_ref/is_const_ref index i+1 because self is at index 1.
		! fn%params and fn%param_names index i (only explicit params).
		do i = 1, call_args%len_
			param_val  = method_fn%params(i)
			param_name = method_fn%param_names%v(i)%s

			param_is_ref       = .false.
			param_is_const_ref = .false.
			param_is_ref = method_fn%node%is_ref(i + 1)
			if (allocated(method_fn%node%is_const_ref)) &
				param_is_const_ref = method_fn%node%is_const_ref(i + 1)

			span = new_span(pos_args%v(i), pos_args%v(i+1) - pos_args%v(i) - 1)
			call check_call_arg(parser, call_args%v(i), call_is_ref%v(i), span, &
				identifier%text, i - 1, param_val, param_name, &
				param_is_ref, param_is_const_ref, eff_is_ref_i)
			eff_is_ref(i) = eff_is_ref_i

			! Methods are never intrinsics, so a bare enum name argument is
			! never allowed here (c.f. the size/str/println/writeln allowlist
			! in parse_fn_call)
			call parser%check_enum_name_value(call_args%v(i))
		end do
	end if

	! Build method_call_expr node
	node%kind       = method_call_expr
	node%identifier = identifier
	node%id_index   = method_fn_id
	node%val        = method_fn%type

	! args: receiver first, then explicit args
	allocate(node%args(1 + call_args%len_))
	node%args(1) = receiver
	do method_i = 1, call_args%len_
		node%args(1 + method_i) = call_args%v(method_i)
	end do

	! is_ref: self always by-ref, explicit args by effective ref-ness (auto-
	! borrowed for &const params, see eff_is_ref above)
	allocate(node%is_ref(1 + call_args%len_))
	node%is_ref(1) = .true.
	do method_i = 1, call_args%len_
		node%is_ref(1 + method_i) = eff_is_ref(method_i)
	end do

	! The receiver is by-ref too, so it can't alias another ref arg (see
	! check_ref_aliases).  It is mutable unless the method is `const`
	if (allocated(method_fn%node)) then
		allocate(alias_mut(1 + call_args%len_), alias_spans(1 + call_args%len_))

		alias_mut  (1) = .true.
		alias_spans(1) = new_span(identifier%pos, len(identifier%text))
		if (allocated(method_fn%node%is_const_ref)) &
			alias_mut(1) = .not. method_fn%node%is_const_ref(1)

		do method_i = 1, call_args%len_
			alias_mut(1 + method_i) = method_fn%node%is_ref(1 + method_i)
			if (allocated(method_fn%node%is_const_ref)) then
				if (method_fn%node%is_const_ref(1 + method_i)) &
					alias_mut(1 + method_i) = .false.
			end if
			alias_spans(1 + method_i) = new_span(pos_args%v(method_i), &
				pos_args%v(method_i+1) - pos_args%v(method_i) - 1)
		end do

		call check_ref_aliases(parser, node%args, node%is_ref, alias_mut, &
			alias_spans, identifier%text)
	end if

	! node%body is *not* set here -- same reasoning as parse_fn_call() in
	! parse_fn.f90: the body is looked up via id_index at eval/compile time,
	! not copied per call site.  Params and num_locs are still needed
	! directly on the node
	if (allocated(method_fn%node)) then
		node%params   = method_fn%node%params
		node%num_locs = method_fn%node%num_locs
	end if

end subroutine build_method_call_node

!===============================================================================

module subroutine build_fn_ptr_call_node(parser, node, callee_val, callee_name, &
		call_args, call_is_ref, pos_args, lparen_pos, rparen_pos)

	! Validate explicit args against callee_val's fn-pointer signature and
	! build the fn_call_ptr_expr `node`.  Shared by parse_fn_call's
	! fn-pointer-variable branch (bare `f(x)`, callee identified by
	! node%id_index/is_loc, set by the caller after this returns) and
	! parse_dot's fn-typed-struct-member branch (`s.f(x)`, callee identified
	! by node%left, likewise set by the caller).  Sets node%val%type =
	! unknown_type on a validation error (arg count/type mismatch); callers
	! must check for that and return without further processing (e.g. skip
	! a trailing parse_dot), mirroring build_method_call_node above

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: node
	type(value_t), intent(in) :: callee_val
	character(len = *), intent(in) :: callee_name
	type(syntax_node_vector_t), intent(in) :: call_args
	type(logical_vector_t), intent(in) :: call_is_ref
	type(integer_vector_t), intent(in) :: pos_args
	integer, intent(in) :: lparen_pos, rparen_pos

	!********

	integer :: i

	logical(kind = 1) :: eff_is_ref

	type(text_span_t) :: span

	! An unallocated fn_params means the callee's signature is unknown (e.g.
	! pulled out of an array of fn pointers, which isn't really supported --
	! E89 -- rather than something with a real signature to check against).
	! Treat as already diagnosed and don't cascade a bogus arg-count error
	if (.not. allocated(callee_val%fn_params)) then
		node%val%type = unknown_type
		return
	end if

	if (size(callee_val%fn_params) /= call_args%len_) then
		span = new_span(lparen_pos, rparen_pos - lparen_pos + 1)
		call parser%diagnostics%push(err_bad_arg_count( &
			parser%context(), span, callee_name, &
			size(callee_val%fn_params), call_args%len_))
		node%val%type = unknown_type
		return
	end if

	do i = 1, call_args%len_
		span = new_span(pos_args%v(i), pos_args%v(i+1) - pos_args%v(i) - 1)
		call check_call_arg(parser, call_args%v(i), call_is_ref%v(i), span, &
			callee_name, i - 1, callee_val%fn_params(i), "", &
			.false., .false., eff_is_ref)

		! Indirect calls through a fn pointer are never intrinsics, so a
		! bare enum name argument is never allowed here
		call parser%check_enum_name_value(call_args%v(i))
	end do

	! Indirect call: dispatch target is resolved at runtime from the callee
	! value (fn_index), not from a parse-time id_index into a specific fn.
	! All args are by-value in v1
	node%kind = fn_call_ptr_expr
	node%val  = callee_val%fn_ret

	! Not the name of the fn this call will actually run at runtime (that's
	! resolved from the callee value's fn_index, not known until OP_CALL_PTR
	! executes) -- callee_name is the call-site expression's own name, e.g.
	! the pointer variable `f` in `let f = boom; f(1);`, or the fn-typed
	! member name in `s.f(x)`.  Stack traces prefer prog%fn_names(fn_id)
	! (rt_frame_fname(), vm_exec.f90) and only fall back to this when that's
	! unavailable; set here mainly so that fallback is never an unallocated
	! string
	node%identifier%text = callee_name

	allocate(node%is_ref(call_args%len_))
	node%is_ref = .false.

	allocate(node%args(call_args%len_))
	do i = 1, call_args%len_
		node%args(i) = call_args%v(i)
	end do

end subroutine build_fn_ptr_call_node

!===============================================================================

recursive module subroutine parse_dot(parser, expr, recv_pos)

	! Parse the member chain and method calls after `expr`, and then any
	! method-sugar calls, c.f. parse_ufcs_tail().  This is for a complete
	! receiver `expr`.  The recursion within a chain is parse_dot_core(), which
	! leaves a method-sugar call alone, since its receiver is the whole chain and
	! not just the member fragment that the recursion is looking at

	class(parser_t), target :: parser
	type(syntax_node_t), intent(inout) :: expr
	integer, intent(in), optional :: recv_pos

	call parse_dot_core(parser, expr)
	call parse_ufcs_tail(parser, expr, recv_pos)

end subroutine parse_dot

!===============================================================================

logical function is_ufcs_candidate(parser, expr)

	! Is the parser at `.name(` after the complete receiver `expr`, where the
	! call is method sugar for a fn `name(expr, ...)`, rather than a call of a
	! method or fn-typed member of a struct?

	class(parser_t), target :: parser
	type(syntax_node_t), intent(in) :: expr

	!********

	character(len = :), allocatable :: name

	integer :: struct_id, member_id, io

	type(struct_t), pointer :: struct

	type(value_t) :: member

	is_ufcs_candidate = .false.

	if (parser%current_kind() /= dot_token) return
	if (parser%peek_kind(1) /= identifier_token) return
	if (parser%peek_kind(2) /= lparen_token) return

	name = parser%peek_text(1)

	select case (expr%val%type)
	case (unknown_type)
		! Already diagnosed (or a fn that isn't declared yet in pass 0), so swallow
		! the rest of the chain instead of cascading
		return

	case (struct_type)
		if (.not. allocated(expr%val%struct_name)) return
		struct_id = parser%structs%find(expr%val%struct_name)
		if (struct_id == 0) return
		struct => parser%structs%get(struct_id)

		! A method or a member (e.g. a fn pointer) of the same name wins
		if (parser%fns%find("0" // unqualified_name(expr%val%struct_name) // &
			"::" // name) /= 0) return
		call struct%vars%search(name, member_id, io, member)
		if (io == 0) return

		! In pass 0, the fn might be declared later.  Otherwise, a name that is
		! nothing is a bad member (E28), not an undeclared fn
		is_ufcs_candidate = parser%ipass == 0 .or. ufcs_fn_kind(parser, name) /= 0

	case default
		! Not a struct, so there is no member for it to be mistaken for.  An
		! undeclared fn is reported by parse_fn_call()
		is_ufcs_candidate = .true.

	end select

end function is_ufcs_candidate

!===============================================================================

recursive module subroutine parse_ufcs_tail(parser, expr, recv_pos)

	! Method sugar: `recv.name(args)` is the same as `name(recv, args)`, for a
	! user-defined fn, an intrinsic, or a std fn, in that order of lookup.  expr is
	! the complete receiver, and the result of the call replaces it.  A chain can
	! go on after a call, e.g. `v.f().g().size()` or `v.f().member`

	class(parser_t), target :: parser
	type(syntax_node_t), intent(inout) :: expr
	integer, intent(in), optional :: recv_pos

	!********

	integer :: start, recv_len

	type(syntax_node_t) :: receiver

	type(syntax_token_t) :: dot, identifier

	start = expr%identifier%pos
	if (present(recv_pos)) start = recv_pos

	do while (is_ufcs_candidate(parser, expr))

		recv_len = max(parser%current_pos() - start, 1)

		call parser%match(dot_token, dot)
		call parser%match(identifier_token, identifier)

		receiver = expr
		if (ufcs_fn_kind(parser, identifier%text) == 2) then
			call parser%parse_fn_call(module_prefix = "std", identifier = identifier, &
				fn_call = expr, receiver = receiver, recv_pos = start, recv_len = recv_len)
		else
			call parser%parse_fn_call(identifier = identifier, fn_call = expr, &
				receiver = receiver, recv_pos = start, recv_len = recv_len)
		end if

		if (parser%current_kind() == lbracket_token) then
			call parser%parse_subscripts(expr)
		end if
		call parse_dot_core(parser, expr)

	end do

end subroutine parse_ufcs_tail

!===============================================================================

recursive subroutine parse_dot_core(parser, expr)

	class(parser_t), target :: parser

	type(syntax_node_t), intent(inout) :: expr

	!********

	integer :: io, struct_id, member_id, pos0, pos1, method_fn_id, method_io, method_slot

	logical :: is_ok, is_const_var, is_const_receiver, has_meth, is_root_name

	character(len = :), allocatable :: exp_type, act_type, meth_struct

	type(fn_t), pointer :: method_fn

	type(struct_t), pointer :: struct

	type(syntax_node_t) :: receiver_save, receiver_cand, method_cand, call_cand

	type(syntax_node_vector_t) :: call_args

	type(logical_vector_t) :: call_is_ref

	type(integer_vector_t) :: pos_args

	type(syntax_token_t) :: dot, identifier, lparen_, rparen_, meth

	type(text_span_t) :: span

	type(value_t) :: member

	if (parser%current_kind() /= dot_token) return

	! A method-sugar call is left to parse_ufcs_tail(), once the whole chain is
	! parsed
	if (is_ufcs_candidate(parser, expr)) return

	! Whether expr is the root variable of the chain, as opposed to a member
	! fragment from a recursive call, whose identifier is a member name and not
	! a variable.  Must be captured before expr%kind is overwritten below
	is_root_name = expr%kind == name_expr

	!print *, "parsing dot"
	!print *, "expr type = ", type_name(expr%val)

	call parser%match(dot_token, dot)

	call parser%match(identifier_token, identifier)

	!print *, "dot identifier = ", identifier%text
	!print *, "type = ", kind_name(expr%val%type)

	if (expr%val%type == file_type) then
		call parse_file_member(parser, expr, identifier)
		return
	end if

	if (expr%val%type /= struct_type) then
		! Don't cascade errors for undeclared vars
		if (expr%val%type /= unknown_type) then
			! Does expr%identifier always exist to create a span?  May need to just
			! underline dot itself.  I've tested this with arrays of structs
			! `struct_array[0].member` and nested dot exprs `a.b.c.z`
			span = new_span(expr%identifier%pos, dot%pos - expr%identifier%pos + 1)
			call parser%diagnostics%push(err_non_struct_dot( &
				parser%context(), &
				span, &
				expr%identifier%text))
		end if

		! Error recovery: if this was a method-call form `recv.name(...)`,
		! swallow the argument list so the parser stays in sync and doesn't
		! emit a cascade of `unexpected token` errors (which would also
		! suppress pass-2 diagnostics like the real undeclared-fn error)
		if (parser%current_kind() == lparen_token) then
			call parse_swallow_arg_list(parser)
		end if

		! An unknown receiver type is silent above and has no diagnostic of
		! its own to explain it, e.g. a member of a struct that is not
		! registered yet during parse pass 0 (`t.kids[0].kids[0].val` for a
		! recursive struct).  Swallow the rest of the chain too, or the stray
		! `[0].val` would cascade into a bogus E28 that survives the pass 0
		! merge in parse_unit()
		if (expr%val%type == unknown_type) call parse_swallow_member_tail(parser)
		return
	end if

	!print *, "struct_name = """, expr%val%struct_name, """"

	! A struct-typed value can have no name after a malformed struct
	! declaration (it already has a diagnostic).  Recover like an unknown type
	! above, instead of reading an unallocated name
	if (.not. allocated(expr%val%struct_name)) then
		call parse_swallow_member_tail(parser)
		return
	end if

	! Is there a better way than looking up every struct by name again?
	struct_id = parser%structs%find(expr%val%struct_name)
	if (struct_id == 0) then
		! Type is already confirmed as struct_type above, so I'm fairly sure
		! this is unreachable
		write(*,*) err_int(IC_UNREACHABLE_STRUCT_LOOKUP, "unreachable struct lookup failure")
		call internal_error()
	end if
	struct => parser%structs%get(struct_id)

	! Check if the identifier is a method name on this struct.
	! Strip the module prefix from struct_name (e.g. "mod::Type" → "Type") so
	! that methods resolve the same way under both glob and qualified imports.
	method_slot = parser%fns%find( &
		"0" // unqualified_name(expr%val%struct_name) // "::" // identifier%text)
	if (method_slot == 0) then
		method_io = exit_failure
	else
		method_io = exit_success
		method_fn => parser%fns%get(method_slot)
		method_fn_id = parser%fns%id_at(method_slot)
	end if

	if (method_io == exit_success) then

		! A method name used without a trailing "(...)" (e.g. `c.get`) is an
		! attempt to take a fn pointer to a method -- not supported (E87: a
		! method's mangled fn_t has no receiver-capture mechanism, and would
		! need one to be called back later). Without this check, falling
		! through to the unconditional `parser%match(lparen_token, ...)`
		! below produces a confusing E20 token-cascade instead
		if (parser%current_kind() /= lparen_token) then
			span = new_span(identifier%pos, len(identifier%text))
			call parser%diagnostics%push( &
				err_fn_ptr_unsupported(parser%context(), &
				span, identifier%text, &
				"struct methods are not fn-pointer-able"))
			expr%val%type = unknown_type
			call parser%skip_juxtaposed_arg()
			return
		end if

		! Const receiver enforcement: mutable methods may not be called on const instances
		if (.not. method_fn%is_const_method) then
			if (expr%kind == fn_call_expr .or. expr%kind == method_call_expr .or. &
					expr%kind == fn_call_intr_expr .or. expr%kind == fn_call_ptr_expr) then
				! Mutable method on a temporary fn-return value: mutation would be silently lost
				span = new_span(identifier%pos, len(identifier%text))
				call parser%diagnostics%push(err_mutable_method_on_temp( &
					parser%context(), span, identifier%text))
				! Consume argument list for error recovery
				call parse_swallow_arg_list(parser)
				expr%val%type = unknown_type
				return
			end if
			if (expr%kind == name_expr) then
				if (expr%is_loc) then
					is_const_receiver = parser%locs%is_const(expr%identifier%text)
				else
					is_const_receiver = parser%vars%is_const(expr%identifier%text)
				end if
				if (is_const_receiver) then
					span = new_span(identifier%pos, len(identifier%text))
					call parser%diagnostics%push(err_const_assign( &
						parser%context(), span, expr%identifier%text))
				end if
			end if
		end if

		! Save receiver before overwriting expr
		receiver_save = expr

		! Parse explicit argument list
		call parse_call_arg_list(parser, call_args, call_is_ref, pos_args, &
			lparen_, rparen_)

		! Validate args and build the method_call_expr node in expr.  expr is
		! passed as the intent(out) `node` arg here, so its old (receiver)
		! contents -- including any subscripts on the receiver, now saved in
		! receiver_save -- are cleared automatically rather than needing
		! explicit deallocation.
		call build_method_call_node(parser, expr, receiver_save, method_fn, &
			method_fn_id, identifier, call_args, call_is_ref, pos_args, &
			lparen_%pos, rparen_%pos)
		if (expr%val%type == unknown_type) return

		if (parser%current_kind() == lbracket_token) then
			call parser%parse_subscripts(expr)
		end if
		call parse_dot_core(parser, expr)
		return
	end if

	! For RHS dots, this will stick.  For LHS dots, this will be shortly
	! overwritten as assignment_expr in the caller
	if (expr%kind == fn_call_expr .or. expr%kind == method_call_expr .or. &
	        expr%kind == fn_call_intr_expr .or. expr%kind == fn_call_ptr_expr) &
		expr%root_kind = expr%kind
	expr%kind = dot_expr

	! Save dot info in member syntax node
	allocate(expr%member)

	call struct%vars%search(identifier%text, member_id, io, member)
	if (io /= 0) then
		span = new_span(identifier%pos, len(identifier%text))
		call parser%diagnostics%push(err_bad_member_name( &
			parser%context(), &
			span, &
			identifier%text, &
			expr%identifier%text, &
			expr%val%struct_name, &
			struct%vars%closest(identifier%text)))
		expr%val%type = unknown_type  ! this prevents cascades later
		return
	end if
	!print *, "member id = ", member_id
	!print *, "mem type  = ", kind_name(member%type)

	expr%member%id_index = member_id
	expr%val = member

	! I think this is the right place to parse subscripts. Or should it be after
	! the recursive parse_dot()?
	expr%member%val = member
	! parse_subscripts() reads this for its E36/E13 diagnostics
	expr%member%identifier = identifier
	pos0 = parser%current_pos()
	call parser%parse_subscripts(expr%member)
	pos1 = parser%current_pos()
	if (allocated(expr%member%lsubscripts)) then
		call value_copy(expr%val, expr%member%val)
	end if

	if (parser%current_kind() == lparen_token) then

		if (expr%val%type /= fn_type) then
			! `s.n(...)` where `n` isn't a fn -- same diagnostic as calling a
			! non-fn variable (parse_fn_call's E88), rather than falling
			! through to the unconditional dot-chain/return path below,
			! which would leave this "(" unconsumed and produce an E20
			! token cascade at the statement level
			span = new_span(identifier%pos, len(identifier%text))
			call parser%diagnostics%push( &
				err_not_callable(parser%context(), &
				span, identifier%text, type_name(expr%val)))
			call parse_swallow_arg_list(parser)
			expr%val%type = unknown_type
			return
		end if

		! Calling a fn-typed struct member directly, e.g. `args.f(x)`.  expr
		! currently holds the read of the member itself -- either the whole
		! chain (root variable included, for a single-level `s.f(x)`) or,
		! when this is one level of a longer chain like `o.i.f(x)`, just the
		! partial fragment from this recursion frame down (missing the root
		! variable, restored by the expr%member%kind == fn_call_ptr_expr
		! splice below once the recursion that got us here unwinds).  Either
		! way, save it as the indirect call's callee
		receiver_save = expr

		! Parse explicit argument list
		call parse_call_arg_list(parser, call_args, call_is_ref, pos_args, &
			lparen_, rparen_)

		! Validate args and build the fn_call_ptr_expr node in expr.  expr is
		! passed as the intent(out) `node` arg here, so its old (receiver)
		! contents are cleared automatically rather than needing explicit
		! deallocation -- receiver_save above already has its own copy
		call build_fn_ptr_call_node(parser, expr, receiver_save%val, &
			identifier%text, call_args, call_is_ref, pos_args, &
			lparen_%pos, rparen_%pos)
		if (expr%val%type == unknown_type) return
		call syntax_node_move(receiver_save, expr%left)

		if (parser%current_kind() == lbracket_token) then
			call parser%parse_subscripts(expr)
		end if
		call parse_dot_core(parser, expr)
		return

	end if

	! I think this needs a recursive call to `parse_dot()` right here to handle
	! things like `a.b.c`
	if (parser%peek_kind(0) == dot_token) then
		call value_copy(expr%member%val, expr%val)
		expr%member%identifier = identifier  ! set for diags in recursed parse_dot()

		! Save the current expr (e.g. y.b) before the recursive call can turn
		! expr%member into a method_call_expr.  Used to build the proper receiver
		! if a method is found deeper in the chain.
		receiver_cand = expr

		call parse_dot_core(parser, expr%member)
		call value_copy(expr%val, expr%member%val)

		! If the recursive call resolved a method call or a fn-typed member
		! call, possibly with more members or calls chained after it (e.g.
		! `a.b.mk().y` or `a.b.mk().mk().y`), restructure so the full chain
		! (receiver_cand) is rooted at the innermost call's receiver rather
		! than just the partial fragment that the recursive call saw
		if (is_call_node(expr%member)) then
			call_cand = expr%member   ! deep-copy the outer node
			call splice_chain_root(receiver_cand, call_cand, has_meth, meth, meth_struct)
			expr = call_cand          ! promote to top-level node

			! Const-receiver check for the innermost method call (e.g. `const s =
			! O{...}; s.field.method()`).  receiver_cand%identifier / is_loc
			! are the root variable (s).  Only the frame whose expr is the root
			! variable checks: a deeper frame only holds a member fragment, and
			! looking its member name up as a variable would give a false E83
			! when a const has the same name, e.g. `a.b.c.inc()` with `const b`
			if (has_meth .and. is_root_name) then
				method_slot = parser%fns%find( &
					"0" // unqualified_name(meth_struct) // "::" // meth%text)
				if (method_slot /= 0) then
					method_fn => parser%fns%get(method_slot)
					if (.not. method_fn%is_const_method) then
						if (receiver_cand%is_loc) then
							is_const_receiver = parser%locs%is_const(receiver_cand%identifier%text)
						else
							is_const_receiver = parser%vars%is_const(receiver_cand%identifier%text)
						end if
						if (is_const_receiver) then
							span = new_span(meth%pos, len(meth%text))
							call parser%diagnostics%push(err_const_assign( &
								parser%context(), span, receiver_cand%identifier%text))
						end if
					end if
				end if
			end if
		end if
	end if

end subroutine parse_dot_core

!===============================================================================

subroutine splice_implicit_self_call(parser, recv, expr)

	! A method or fn-typed member is called on a member of the implicit self
	! inside a method, e.g. `next.push(v)`.  parse_name_expr() builds
	! expr = dot_expr("0self", field) and calls parse_dot() on expr%member, which
	! turns expr%member into the call node (or into a dot_expr that is rooted at
	! one, for `b.mk().y`).  The innermost receiver (or callee) only holds the
	! fragment from the field down, so make the call node the top-level expr
	! and give it the full chain rooted at "0self", like the splice in parse_dot()
	! does for `a.b.m()`
	!
	! recv is expr as it was before the parse_dot() call

	class(parser_t), target :: parser
	type(syntax_node_t), intent(inout) :: recv, expr

	!********

	integer :: fn_slot

	logical :: has_meth

	character(len = :), allocatable :: meth_struct

	type(fn_t), pointer :: fn_check

	type(syntax_node_t) :: call_node

	type(syntax_token_t) :: meth

	type(text_span_t) :: span

	call_node = expr%member
	call splice_chain_root(recv, call_node, has_meth, meth, meth_struct)

	! A const method can't mutate self, so it can't call a mutating method
	! on one of self's members either
	if (has_meth .and. parser%in_const_method) then
		fn_slot = parser%fns%find( &
			"0" // unqualified_name(meth_struct) // "::" // meth%text)
		if (fn_slot /= 0) then
			fn_check => parser%fns%get(fn_slot)
			if (.not. fn_check%is_const_method) then
				span = new_span(meth%pos, len(meth%text))
				call parser%diagnostics%push(err_const_assign( &
					parser%context(), span, "self"))
			end if
		end if
	end if

	expr = call_node

end subroutine splice_implicit_self_call

!===============================================================================

pure function is_call_node(node) result(ok)

	! Whether node is a method call or a fn-typed member call, or a dot_expr
	! rooted at one (root_kind), as parse_dot() builds them from a member
	! fragment

	type(syntax_node_t), intent(in) :: node
	logical :: ok

	ok = any([node%kind, node%root_kind] == method_call_expr) .or. &
	     any([node%kind, node%root_kind] == fn_call_ptr_expr)

end function is_call_node

!===============================================================================

pure recursive function chain_has_call(node) result(ok)

	! Is there a call anywhere in the dot chain `node`?  Its result is a
	! temporary, so the chain can't be an assignment target

	type(syntax_node_t), intent(in) :: node
	logical :: ok

	ok = is_call_node(node) .or. &
	     any([node%kind, node%root_kind] == fn_call_expr) .or. &
	     any([node%kind, node%root_kind] == fn_call_intr_expr)

	if (.not. ok .and. allocated(node%member)) ok = chain_has_call(node%member)

end function chain_has_call

!===============================================================================

recursive subroutine splice_chain_root(recv, node, has_meth, meth, meth_struct)

	! node was built by a recursive parse_dot() call on a member fragment, so
	! the receiver (or callee) of its innermost call only holds the fragment
	! from that member down, e.g. `b` for `a.b.mk().y`.  Walk down the chain of
	! calls to that fragment and replace it with recv, the full chain of members
	! so far (e.g. `a.b`), whose own member is set to the fragment
	!
	! If the innermost call is a method, has_meth is set and meth and
	! meth_struct are its name and its receiver's struct, for const checks

	type(syntax_node_t), intent(inout) :: recv, node
	logical, intent(out) :: has_meth
	type(syntax_token_t), intent(inout) :: meth
	character(len = :), allocatable, intent(inout) :: meth_struct

	!********

	logical :: is_meth, is_innermost

	has_meth = .false.

	if (.not. is_call_node(node)) then
		recv%member = node
		node = recv
		return
	end if

	! Error recovery can leave a call node without its receiver (`args`) or
	! callee (`left`), e.g. after a malformed struct declaration, so treat it as
	! a plain member fragment rather than walking into unallocated components
	is_meth = any([node%kind, node%root_kind] == method_call_expr)
	if (is_meth) then
		if (.not. allocated(node%args)) then
			recv%member = node
			node = recv
			return
		end if
	else
		if (.not. allocated(node%left)) then
			recv%member = node
			node = recv
			return
		end if
	end if

	if (is_meth) then
		is_innermost = .not. is_call_node(node%args(1))
		if (is_innermost) meth_struct = node%args(1)%val%struct_name
		call splice_chain_root(recv, node%args(1), has_meth, meth, meth_struct)
		if (is_innermost) then
			has_meth = .true.
			meth     = node%identifier
		end if
	else
		call splice_chain_root(recv, node%left, has_meth, meth, meth_struct)
	end if

end subroutine splice_chain_root

!===============================================================================

recursive subroutine parse_call_arg_list(parser, call_args, call_is_ref, pos_args, &
		lparen_, rparen_)

	! Parse a parenthesized, comma-separated argument list into `call_args`
	! (with by-ref markers in `call_is_ref` and each arg's source-position
	! boundaries in `pos_args`, used to build per-arg diagnostic spans).
	! Shared by parse_dot's method-call and fn-typed-struct-member-call
	! branches; mirrors the near-identical inline loop in parse_fn_call
	! (parse_fn.f90), which builds its fn_call_expr/fn_call_ptr_expr node
	! directly rather than routing through here

	class(parser_t) :: parser
	type(syntax_node_vector_t), intent(out) :: call_args
	type(logical_vector_t), intent(out) :: call_is_ref
	type(integer_vector_t), intent(out) :: pos_args
	type(syntax_token_t), intent(out) :: lparen_, rparen_

	!********

	integer :: pos0

	logical :: call_arg_is_ref

	type(syntax_node_t) :: arg_

	type(syntax_token_t) :: comma_, amp_

	call_args   = new_syntax_node_vector()
	call_is_ref = new_logical_vector()
	pos_args    = new_integer_vector()

	call parser%match(lparen_token, lparen_)

	do while (parser%current_kind() /= rparen_token .and. &
	          parser%current_kind() /= eof_token)
		pos0 = parser%pos

		call pos_args%push(parser%current_pos())

		call_arg_is_ref = .false.
		if (parser%current_kind() == amp_token) then
			call parser%match(amp_token, amp_)
			call_arg_is_ref = .true.
		end if
		call call_is_ref%push(call_arg_is_ref)

		call parser%parse_expr(expr = arg_)
		call call_args%push(arg_)

		if (parser%current_kind() /= rparen_token) then
			call parser%match(comma_token, comma_)
		end if

		if (parser%pos == pos0) call parser%next(amp_)
	end do
	call pos_args%push(parser%current_pos() + 1)

	call parser%match(rparen_token, rparen_)

end subroutine parse_call_arg_list

!===============================================================================

recursive subroutine parse_swallow_member_tail(parser)

	! Error recovery: consume the rest of a member chain whose receiver type is
	! unknown -- any `[...]` subscripts and `.name` / `.name(...)` accesses that
	! follow -- without building an AST for them

	class(parser_t) :: parser

	!********

	integer :: depth

	type(syntax_token_t) :: dummy

	do
		select case (parser%current_kind())

		case (lbracket_token)
			depth = 0
			do
				select case (parser%current_kind())
				case (lbracket_token)
					depth = depth + 1
				case (rbracket_token)
					depth = depth - 1
				case (eof_token)
					return
				end select
				call parser%next(dummy)
				if (depth <= 0) exit
			end do

		case (dot_token)
			if (parser%peek_kind(1) /= identifier_token) return
			call parser%next(dummy)
			call parser%next(dummy)
			if (parser%current_kind() == lparen_token) call parse_swallow_arg_list(parser)

		case default
			return

		end select
	end do

end subroutine parse_swallow_member_tail

!===============================================================================

recursive subroutine parse_swallow_arg_list(parser)

	! Error recovery: consume a parenthesized, comma-separated argument list
	! without building an AST for it, so the parser stays in sync with a
	! method call whose receiver or const-ness has already been diagnosed as
	! invalid (avoids a cascade of "unexpected token" errors).
	!
	! Mirrors the real argument-list loop in parse_fn_call_expr (below), which
	! guards against a stuck parse_expr call (e.g. on an unparseable token
	! like `}`) by forcing the parser to advance at least one token per
	! iteration.  Without that guard this loop can spin forever.

	class(parser_t) :: parser

	!********

	integer :: pos0

	type(syntax_node_t) :: arg_

	type(syntax_token_t) :: lparen_, rparen_, comma_, amp_

	call parser%match(lparen_token, lparen_)
	do while (parser%current_kind() /= rparen_token .and. &
	          parser%current_kind() /= eof_token)
		pos0 = parser%pos
		call parser%parse_expr(expr = arg_)
		if (parser%current_kind() /= rparen_token) call parser%match(comma_token, comma_)
		if (parser%pos == pos0) call parser%next(amp_)
	end do
	call parser%match(rparen_token, rparen_)

end subroutine parse_swallow_arg_list

!===============================================================================

recursive subroutine parse_file_member(parser, expr, identifier)

	! Read-only dot member access on a file handle: f.is_open, f.eof, f.name.
	! Unlike struct members these are baked from a fixed table rather than
	! looked up in a struct_t, but the resulting node has the same shape
	! (dot_expr + %member%id_index + %member%val) so that get_val() handles
	! it with one branch

	class(parser_t) :: parser
	type(syntax_node_t), intent(inout) :: expr
	type(syntax_token_t), intent(in) :: identifier

	!********

	integer :: member_id

	type(text_span_t) :: span

	type(value_t) :: member

	member_id = 0
	member%type = unknown_type
	select case (identifier%text)
	case ("is_open"); member_id = FILE_MEM_IS_OPEN; member%type = bool_type
	case ("eof");     member_id = FILE_MEM_EOF;     member%type = bool_type
	case ("name");    member_id = FILE_MEM_NAME;    member%type = str_type
	end select

	if (member_id == 0) then
		span = new_span(identifier%pos, len(identifier%text))
		call parser%diagnostics%push(err_bad_file_member( &
			parser%context(), span, identifier%text, expr%identifier%text))
		expr%val%type = unknown_type   ! prevent cascades later
		return
	end if

	! For RHS dots, this will stick.  For LHS dots, this will be shortly
	! overwritten as assignment_expr in the caller
	if (expr%kind == fn_call_expr .or. expr%kind == method_call_expr .or. &
	        expr%kind == fn_call_intr_expr .or. expr%kind == fn_call_ptr_expr) &
		expr%root_kind = expr%kind
	expr%kind = dot_expr

	allocate(expr%member)
	expr%member%id_index   = member_id
	expr%member%val        = member
	expr%member%identifier = identifier  ! caret anchor for the read-only check
	expr%val               = member

	! f.name[0] / f.name[0:2]: let the generic subscript machinery type-check
	! it (a bool member gets the standard E39 "scalar cannot have subscripts")
	call parser%parse_subscripts(expr%member)
	if (allocated(expr%member%lsubscripts)) then
		call value_copy(expr%val, expr%member%val)
	end if

	! f.name.foo -- keep the parser in sync; the recursive parse_dot() call
	! will report E62 (dot on a non-struct str/bool value)
	if (parser%peek_kind(0) == dot_token) then
		call value_copy(expr%member%val, expr%val)
		call parse_dot_core(parser, expr%member)
		call value_copy(expr%val, expr%member%val)
	end if

end subroutine parse_file_member

!===============================================================================

end submodule syntran__parse_expr

!===============================================================================

