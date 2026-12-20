
!===============================================================================

submodule (syntran__parse_m) syntran__parse_control

	use syntran__intr_fns_m
	use syntran__intr_vars_m

	implicit none

!===============================================================================

contains

!===============================================================================

recursive module subroutine parse_return_statement(parser, statement)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement

	!********

	integer :: right_beg, right_end
	logical :: right_unknown

	type(syntax_node_t)  :: right_tmp
	type(syntax_token_t) :: return_token, semi
	type(text_span_t) :: span

	!print *, "starting parse_return_statement()"

	right_beg = parser%peek_pos(0)
	call parser%match(return_keyword, return_token)
	parser%returned = .true.

	! The diagnostics below are pushed after the trailing `;` is matched, when
	! the current token can belong to a `#include` spliced in right after, so
	! parser%context() would report them against the wrong file.  c.f.
	! parse_use_statement().  return_token%unit_ indexes parser%contexts
	statement%kind = return_statement

	if (parser%current_kind() == semicolon_token) then
		! Void return statement
		right_end = parser%peek_pos(0)
		allocate(statement%right)
		statement%right%val%type = void_type
	else
		right_beg = parser%peek_pos(0)
		call parser%parse_expr(expr=right_tmp)
		call parser%check_enum_name_value(right_tmp)
		call syntax_node_move(right_tmp, statement%right)
		right_end = parser%peek_pos(0) - 1
	end if
	call parser%match(semicolon_token, semi)

	! Ban `return` at the top level of an imported module (E86).  A top-level
	! `return` in a *main program* still sets the program's result value and
	! remains legal; this only fires for modules pulled in via `use`
	if (parser%is_module .and. .not. parser%in_fn_body) then
		span = new_span(return_token%pos, len(return_token%text))
		call parser%diagnostics%push( &
			err_module_return(parser%contexts%v(return_token%unit_), span))
	end if

	! Check return type (unless we're at global level ifn == 1, in which case
	! %fn_type is any_type).  That's half the point of return statements
	!
	! There should also be a check that every branch of a fn has a return
	! statement, but that seems more difficult

	! A recursive call to the enclosing fn is unresolved during parser pass 0
	! (the fn isn't inserted into parser%fns until after its body is parsed),
	! so its result type defaults to unknown_type.  For an array-typed return
	! value, that unknown-ness shows up in the *element* type (%array%type)
	! rather than the top-level %type (which is array_type).  Treat that case
	! like a bare unknown too, so pass 0 doesn't cascade a bogus E41 and abort
	! before pass 1 can resolve the recursion correctly
	right_unknown = statement%right%val%type == unknown_type
	if (statement%right%val%type == array_type) then
		if (allocated(statement%right%val%array)) &
			right_unknown = right_unknown .or. &
			statement%right%val%array%type == unknown_type
	end if

	if (types_match(parser%fn_type, statement%right%val) /= TYPE_MATCH) then
	if (.not. right_unknown) then  ! don't cascade
		span = new_span(right_beg, right_end - right_beg + 1)
		call parser%diagnostics%push( &
			err_bad_ret_type(parser%contexts%v(return_token%unit_), &
			span, parser%fn_name, &
			type_name(parser%fn_type), &
			type_name(statement%right%val)))
	end if
	end if

end subroutine parse_return_statement

!===============================================================================

module subroutine parse_break_statement(parser, statement)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement
	!********
	type(syntax_token_t) :: break_token, semi

	call parser%match(break_keyword, break_token)
	call check_in_loop(parser, break_token%pos, "break")
	statement%kind = break_statement
	call parser%match(semicolon_token, semi)

end subroutine parse_break_statement

!===============================================================================

module subroutine parse_continue_statement(parser, statement)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement
	!********
	type(syntax_token_t) :: continue_token, semi

	call parser%match(continue_keyword, continue_token)
	call check_in_loop(parser, continue_token%pos, "continue")
	statement%kind = continue_statement
	call parser%match(semicolon_token, semi)

end subroutine parse_continue_statement

!===============================================================================

subroutine check_in_loop(parser, pos, keyword)

	! A `break` or `continue` in a fn body has to be in a loop in that fn body.  At the
	! top level, a `break` can leave a block, and `continue` is a no-op, but there is
	! no block to leave from a fn

	class(parser_t) :: parser
	integer, intent(in) :: pos
	character(len = *), intent(in) :: keyword

	!********

	type(text_span_t) :: span

	if (.not. parser%in_fn_body .or. parser%loop_depth > 0) return

	span = new_span(pos, len(keyword))
	call parser%diagnostics%push(err_break_outside_loop(parser%context(), span, keyword))

end subroutine check_in_loop

!===============================================================================

recursive module subroutine parse_use_statement(parser, statement)

	use syntran__errors_m

	! Parse `use module;` or `use module::*;` or `use module::name;`
	!
	! - `use module;`         imports functions as module::fn (qualified access)
	! - `use module::*;`      imports all functions (unqualified access)
	! - `use module::name;`   imports specific function name (unqualified)
	! - `use path/to/module;  imports path/to/module.syntran, can be combined with qualified or unqualified forms above

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement
	!********
	character(len = :), allocatable :: module_name, import_name, module_path
	character(len = :), allocatable :: mod_filename, mod_text, src_dir, fn_name
	character(len = :), allocatable :: insert_name, var_name, struct_name
	character(len = :), allocatable :: enum_name
	character(len = :), allocatable :: alias_name, fn_alias
	type(syntax_token_t) :: use_token, mod_identifier, double_colon, &
		name_identifier, semi, star, dummy, as_identifier, alias_identifier
	type(text_span_t) :: span
	type(text_context_t) :: use_ctx
	type(parser_t), target :: mod_parser
	type(syntax_node_t) :: mod_unit
	type(text_context_vector_t) :: mod_contexts
	type(fn_t), pointer :: fn
	type(value_t) :: var_val
	type(struct_t), pointer :: struct_val
	type(enum_t), pointer :: enum_val
	integer :: i, io, iostat, id_index, struct_slot, fn_slot, enum_slot
	logical :: qualified_import, is_const_var, is_legacy
	character(len = :), allocatable :: qualified_prefix, suggest

	call parser%match(use_keyword, use_token)

	! Capture the context of the `use` itself.  After the trailing `;` is
	! matched, the current token can belong to a different unit if a `#include`
	! is spliced in right after, so parser%context() would resolve the module
	! path (and report diagnostics) against the wrong file
	use_ctx = parser%contexts%v(use_token%unit_)

	! Handle parent directory references (e.g., `use ../module;` or `use ../../module;`)
	! module_path includes "../" for file resolution, module_name is for namespacing
	module_path = ""
	do while (parser%current_kind() == dot_token .and. &
	          parser%peek_kind(1) == dot_token .and. &
	          parser%peek_kind(2) == slash_token)
		! Match ".." and "/"
		call parser%match(dot_token, dummy)
		call parser%match(dot_token, dummy)
		call parser%match(slash_token, dummy)
		module_path = module_path // "../"
	end do

	! Handle current directory reference (e.g., `use ./module;`)
	if (parser%current_kind() == dot_token .and. &
	    parser%peek_kind(1) == slash_token) then
		call parser%match(dot_token, dummy)
		call parser%match(slash_token, dummy)
		module_path = module_path // "./"
	end if

	! Match identifier or keyword as module name. Keywords like `struct` can
	! appear as module names (e.g., `use struct;`)
	if (is_identifier_or_keyword(parser%current_kind())) then
		call parser%next(mod_identifier)
	else
		call parser%match(identifier_token, mod_identifier)
	end if
	module_name = mod_identifier%text
	module_path = module_path // module_name

	! Ban keywords as module names
	if (is_keyword(module_name)) then
		span = new_span(mod_identifier%pos, len(mod_identifier%text))
		call parser%diagnostics%push( &
			err_mod_keyword(parser%context(), span, module_name))
		return
	end if

	! Ban "std" as a user-defined module name (reserved for standard library).
	! The only forms allowed are the glob `use std::*;` and a single name
	! `use std::name;`, which let std-only fns be called without the `std::`
	! prefix
	if (module_name == "std" .and. .not. ( &
		parser%current_kind() == double_colon_token .and. &
		(parser%peek_kind(1) == star_token .or. &
		parser%peek_kind(1) == identifier_token))) then
		span = new_span(mod_identifier%pos, len(mod_identifier%text))
		call parser%diagnostics%push( &
			err_mod_reserved_std(parser%context(), span))
		return
	end if

	! Hyphens are not allowed in module names
	if (parser%current_kind() == minus_token) then
		span = new_span(mod_identifier%pos, len(mod_identifier%text))
		call parser%diagnostics%push( &
			err_mod_hyphen(parser%context(), span))
		return
	end if

	! Spaces are not allowed in module names (detected by unexpected identifier)
	! Exception: "as" is allowed for aliasing (checked later)
	if (parser%current_kind() == identifier_token) then
		call parser%peek(0, as_identifier)
		if (as_identifier%text /= "as") then
			span = new_span(mod_identifier%pos, len(mod_identifier%text))
			call parser%diagnostics%push( &
				err_mod_space(parser%context(), span))
			return
		end if
	end if

	! Handle module paths with slashes (e.g., `use math/vectors::*;`)
	do while (parser%current_kind() == slash_token)
		call parser%match(slash_token, dummy)
		if (is_identifier_or_keyword(parser%current_kind())) then
			call parser%next(name_identifier)
		else
			call parser%match(identifier_token, name_identifier)
		end if

		! Ban keywords in path segments
		if (is_keyword(name_identifier%text)) then
			span = new_span(name_identifier%pos, len(name_identifier%text))
			call parser%diagnostics%push( &
				err_mod_keyword(parser%context(), span, name_identifier%text))
			return
		end if

		module_name = module_name // "/" // name_identifier%text
		module_path = module_path // "/" // name_identifier%text
	end do

	! Initialize
	alias_name = ""

	! Check for "as alias" syntax (contextual keyword)
	if (parser%current_kind() == identifier_token) then
		! Peek at the token to check if it's "as"
		call parser%peek(0, as_identifier)
		if (as_identifier%text == "as") then
			! Consume "as" token
			call parser%match(identifier_token, as_identifier)

			! Parse alias identifier
			if (is_identifier_or_keyword(parser%current_kind())) then
				call parser%next(alias_identifier)
			else
				call parser%match(identifier_token, alias_identifier)
			end if

			alias_name = alias_identifier%text

			! Validate: ban keywords
			if (is_keyword(alias_name)) then
				span = new_span(alias_identifier%pos, len(alias_identifier%text))
				call parser%diagnostics%push( &
					err_alias_keyword(parser%context(), span, alias_name))
				return
			end if

			! Ban "std"
			if (alias_name == "std") then
				span = new_span(alias_identifier%pos, len(alias_identifier%text))
				call parser%diagnostics%push( &
					err_alias_reserved_std(parser%context(), span))
				return
			end if

			! Ban hyphens
			if (parser%current_kind() == minus_token) then
				span = new_span(alias_identifier%pos, len(alias_identifier%text))
				call parser%diagnostics%push( &
					err_alias_hyphen(parser%context(), span))
				return
			end if

			! Ban spaces
			if (parser%current_kind() == identifier_token) then
				span = new_span(alias_identifier%pos, len(alias_identifier%text))
				call parser%diagnostics%push( &
					err_alias_space(parser%context(), span))
				return
			end if
		end if
	end if

	! Check for `use module;` (qualified import) vs `use module::*;` (glob import)
	if (parser%current_kind() == double_colon_token) then

		! If we have an alias, reject ::* or ::name syntax
		if (alias_name /= "") then
			span = new_span(mod_identifier%pos, len(mod_identifier%text))
			call parser%diagnostics%push( &
				err_alias_with_doublecolon(parser%context(), span))
			return
		end if

		call parser%match(double_colon_token, double_colon)

		! Check for glob import (use module::*)
		if (parser%current_kind() == star_token) then
			call parser%match(star_token, star)
			import_name = "*"
		else
			call parser%match(identifier_token, name_identifier)
			import_name = name_identifier%text
		end if
		qualified_import = .false.
	else
		! `use module;` - qualified import
		import_name = ""
		qualified_import = .true.
	end if

	call parser%match(semicolon_token, semi)

	! `use mod::name;` is only supported for `std`, which has no file to load.
	! For a user module it used to silently import everything, like the glob
	if (import_name /= "" .and. import_name /= "*" .and. module_name /= "std") then
		span = new_span(name_identifier%pos, len(name_identifier%text))
		call parser%diagnostics%push( &
			err_mod_import_name(use_ctx, span, module_name, import_name))
		return
	end if

	! Compute qualified_prefix once for qualified imports
	! Use alias if provided, otherwise convert module_name (with "/" -> "::")
	if (qualified_import) then
		if (alias_name /= "") then
			qualified_prefix = alias_name
		else
			qualified_prefix = replace_all(module_name, "/", "::")
		end if
	end if

	! Return an empty statement (no-op)
	statement%kind = expr_statement
	statement%is_empty = .true.

	! For `use std::*;` and `use std::name;`, there's no file to load.  Just let
	! the parser resolve bare names to std-only fns from here on
	if (module_name == "std") then
		if (import_name == "*") then
			parser%std_glob = .true.
		else
			if (parser%fns%find("std::" // import_name) /= 0) then
				if (.not. allocated(parser%std_names)) parser%std_names = " "
				if (index(parser%std_names, " " // import_name // " ") == 0) then
					parser%std_names = parser%std_names // import_name // " "
				end if
			else
				! A legacy intrinsic like `println` is already callable without the
				! prefix, so importing it is a no-op.  Anything else isn't in std
				fn_slot = parser%fns%find(import_name)
				is_legacy = .false.
				if (fn_slot /= 0) then
					fn => parser%fns%get(fn_slot)
					is_legacy = fn%is_intr
				end if

				if (.not. is_legacy) then
					suggest = parser%fns%closest("std::" // import_name, std_only = .true.)
					if (index(suggest, "std::") == 1) suggest = suggest(6:)
					if (suggest == import_name) suggest = ""
					span = new_span(name_identifier%pos, len(name_identifier%text))
					call parser%diagnostics%push( &
						err_std_unknown_name(use_ctx, span, import_name, suggest))
					return
				end if
			end if
		end if

		! A use_statement with no member compiles to just a unit value, c.f.
		! compile_node().  The generic empty expr_statement above isn't handled
		! by the compiler
		statement%kind = use_statement
		statement%is_empty = .false.
		return
	end if

	! Get the directory of the current source file
	src_dir = get_dir(use_ctx%src_file)
	mod_filename = src_dir // module_path // ".syntran"

	! Check if module file exists
	if (.not. exists(mod_filename)) then
		span = new_span(mod_identifier%pos, len(mod_identifier%text))
		call parser%diagnostics%push( &
			err_mod_404(use_ctx, span, mod_filename))
		return
	end if

	! Check for circular module dependency
	if (parser%import_stack%contains(mod_filename)) then
		span = new_span(mod_identifier%pos, len(mod_identifier%text))
		call parser%diagnostics%push( &
			err_circular_import(use_ctx, span, module_name))
		return
	end if

	! Check for duplicate import.  parser%imported_modules is reset at the
	! start of each pass (parse_unit() in parse_misc.f90), so this check and
	! the marking below behave identically in pass 0 and pass 1
	!
	! Ban importing the same module file multiple times regardless of alias or
	! import style. This prevents confusing code and redundant parsing.
	!
	! Examples (all banned):
	!   - `use mymath; use mymath;`
	!   - `use mymath as mm; use mymath as m;`
	!   - `use mymath; use mymath::*;`
	if (parser%imported_modules%contains(mod_filename)) then
		span = new_span(mod_identifier%pos, len(mod_identifier%text))
		call parser%diagnostics%push( &
			err_duplicate_import(use_ctx, span, module_name))
		return
	end if

	! Mark module file as imported
	call parser%imported_modules%set(mod_filename, 1)

	! Read the module file
	mod_text = read_file(mod_filename, iostat)
	if (iostat /= exit_success) then
		span = new_span(mod_identifier%pos, len(mod_identifier%text))
		call parser%diagnostics%push( &
			err_mod_read(use_ctx, span, mod_filename))
		return
	end if

	! Create a new parser for the module
	mod_contexts = new_context_vector()
	call new_parser(mod_parser, mod_text, mod_filename, mod_contexts)

	! The module's global scope can return any type, same as the main
	! program's global scope (see syntax_parse() in core.f90).  Otherwise
	! fn_type defaults to unknown_type and a top-level `return <value>;`
	! would spuriously cascade an E41 bad-return-type diagnostic on top of
	! the E86 ban below
	mod_parser%fn_type%type = any_type
	allocate(mod_parser%fn_type%array)

	! Propagate import chain into child parser for cycle detection
	mod_parser%import_stack = parser%import_stack
	call mod_parser%import_stack%set(mod_filename, 0)

	! Initialize intrinsic functions for the module parser.
	! We use declare_intr_fns instead of copying from the main parser's dict
	! to avoid copying previously imported module functions which would cause
	! redeclaration errors in pass 1.
	call declare_intr_fns(mod_parser%fns)

	! Pre-seed std:: constants into the module sub-parser's fresh vars dict.
	! id_index 1 is consistent with the main parser's reserved slot for std::PI.
	! Do not touch mod_parser%num_vars here; it is inherited from parser below.
	call declare_intr_vars(mod_parser%vars)

	! Share variable, function, struct, AND enum numbering with parent parser.
	! Module variables, functions, structs, and enums will get indices
	! continuing from parent's count, avoiding the need for remapping. This is
	! similar to how #include works.
	mod_parser%num_vars = parser%num_vars
	mod_parser%num_fns = parser%num_fns
	mod_parser%num_structs = parser%num_structs
	mod_parser%num_enums = parser%num_enums

	! Parse the module
	mod_parser%is_module = .true.
	call mod_parser%parse_unit(mod_unit)

	! Update parent's variable, function, struct, and enum counts to include
	! module definitions
	parser%num_vars = mod_parser%num_vars
	parser%num_fns = mod_parser%num_fns
	parser%num_structs = mod_parser%num_structs
	parser%num_enums = mod_parser%num_enums

	! Check for parsing errors in the module.  mod_parser runs its own
	! independent pass-0/pass-1 pair (with its own pass-1 fallback), so
	! mod_parser%diagnostics%len_ > 0 means the same thing on both of the
	! parent's passes
	if (mod_parser%diagnostics%len_ > 0) then
		call parser%diagnostics%push( &
			err_prefix // "failed to parse module `" // module_name // "`:" // color_reset)
		do i = 1, mod_parser%diagnostics%len_
			call parser%diagnostics%push(mod_parser%diagnostics%v(i)%s)
		end do
		return
	end if

	! Copy parsed functions from module parser to current parser
	do i = 1, mod_parser%fn_names%len_
		fn_name = mod_parser%fn_names%v(i)%s

		! Look up the function in the module parser
		fn_slot = mod_parser%fns%find(fn_name)
		if (fn_slot == 0) cycle
		fn => mod_parser%fns%get(fn_slot)
		id_index = mod_parser%fns%id_at(fn_slot)

		! Determine the name to insert: qualified (module::fn) or unqualified (fn)
		! For qualified imports, convert path separators to namespace separators
		! e.g., "math/vectors" -> "math::vectors::fn"
		if (qualified_import) then
			! Methods are already namespaced by struct — adding a module prefix
			! would break lookup.
			if (fn%is_method .or. index(fn_name, "#") > 0) then
				insert_name = fn_name
			else
				insert_name = qualified_prefix // "::" // fn_name
			end if

			! Update struct_name references in return type and parameters
			! to use qualified names
			call qualify_fn_struct_names(fn, qualified_prefix)
		else
			insert_name = fn_name
		end if

		! Insert into current parser with the SAME id_index from module parser.
		! This is critical: function calls inside module code have id_indices
		! that were assigned during module parsing, so we must preserve them.
		call parser%fns%insert(insert_name, fn, id_index)

		! Only push to fn_names in the first pass (like parse_fn_declaration)
		if (parser%ipass == 0) call parser%fn_names%push(insert_name)

		! A module imported twice (directly and through another module) is
		! parsed twice, so its fns have two ids under one key, like `fn` or
		! "0Struct::method" or `module::fn`, and the second insert above
		! overwrites the first.  The flat fn array is filled by name
		! (syntax_parse() in core.f90), so also insert each fn under a key that
		! is unique to its id, to keep both copies alive.  The VM doesn't care,
		! since it compiles fn bodies from the declaration nodes, but the native
		! and Fortran backends read each signature from the flat array.  The
		! leading "0" (which a method's key already has) keeps it out of spelling
		! suggestions, and nothing looks it up by name.  A "#" means that this
		! is already an alias, re-exported from a nested import, which is
		! inserted as is above
		if (index(fn_name, "#") == 0) then
			fn_alias = insert_name // "#" // str(id_index)
			if (fn_alias(1:1) /= "0") fn_alias = "0" // fn_alias
			call parser%fns%insert(fn_alias, fn, id_index)
			if (parser%ipass == 0) call parser%fn_names%push(fn_alias)
		end if
	end do

	! Copy parsed module variables to current parser.
	! Since we shared num_vars before parsing, indices already match - no remapping needed.
	do i = 1, mod_parser%var_names%len_
		var_name = mod_parser%var_names%v(i)%s

		! Look up the variable in the module parser
		is_const_var = .false.
		call mod_parser%vars%search(var_name, id_index, iostat, var_val, is_const = is_const_var)
		if (iostat /= exit_success) cycle

		! Determine insert name (qualified or unqualified)
		if (qualified_import) then
			insert_name = qualified_prefix // "::" // var_name

			! Update struct_name references in the variable value to use
			! qualified names (e.g., Point -> pointmod::Point)
			call qualify_value_struct_name(var_val, qualified_prefix)
		else
			insert_name = var_name
		end if

		! Insert with same id_index (no remapping needed)
		call parser%vars%insert(insert_name, var_val, id_index, io, is_const = is_const_var)
		if (parser%ipass == 0) call parser%var_names%push(insert_name)
	end do

	! Copy parsed module structs to current parser.
	do i = 1, mod_parser%struct_names%len_
		struct_name = mod_parser%struct_names%v(i)%s

		! Look up the struct in the module parser
		struct_slot = mod_parser%structs%find(struct_name)
		if (struct_slot == 0) cycle
		struct_val => mod_parser%structs%get(struct_slot)
		id_index    = mod_parser%structs%id_at(struct_slot)

		! Determine insert name (qualified or unqualified)
		if (qualified_import) then
			insert_name = qualified_prefix // "::" // struct_name
		else
			insert_name = struct_name
		end if

		! Insert into current parser with the SAME id_index from module parser.
		! This is critical: since we shared num_structs before parsing, indices
		! already match - no remapping needed (same pattern as functions/variables).
		call parser%structs%insert(insert_name, struct_val, id_index, io)
		if (parser%ipass == 0) call parser%struct_names%push(insert_name)
	end do

	! Copy parsed module enums to current parser.
	do i = 1, mod_parser%enum_names%len_
		enum_name = mod_parser%enum_names%v(i)%s

		! Look up the enum in the module parser
		enum_slot = mod_parser%enums%find(enum_name)
		if (enum_slot == 0) cycle
		enum_val => mod_parser%enums%get(enum_slot)
		id_index  = mod_parser%enums%id_at(enum_slot)

		! Determine insert name (qualified or unqualified)
		if (qualified_import) then
			insert_name = qualified_prefix // "::" // enum_name
		else
			insert_name = enum_name
		end if

		! Insert into current parser with the SAME id_index from module parser.
		! This is critical: since we shared num_enums before parsing, indices
		! already match - no remapping needed (same pattern as structs).
		call parser%enums%insert(insert_name, enum_val, id_index, io)
		if (parser%ipass == 0) call parser%enum_names%push(insert_name)
	end do

	! Store the module's translation unit for later evaluation. This ensures
	! that module-level statements (like `let a = [0: 10];`) are evaluated,
	! not just parsed.
	statement%kind = use_statement
	statement%is_empty = .false.
	call syntax_node_move(mod_unit, statement%member)

end subroutine parse_use_statement

!===============================================================================

subroutine qualify_fn_struct_names(fn, prefix)

	! Update struct_name references in a function's return type and parameters
	! to use qualified names when importing from a module

	type(fn_t), intent(inout) :: fn
	character(len = *), intent(in) :: prefix

	integer :: j

	! Qualify return type struct_name
	call qualify_value_struct_name(fn%type, prefix)

	! Qualify parameter struct_names
	if (allocated(fn%params)) then
		do j = 1, size(fn%params)
			call qualify_value_struct_name(fn%params(j), prefix)
		end do
	end if

end subroutine qualify_fn_struct_names

!===============================================================================

subroutine qualify_value_struct_name(val, prefix)

	! Update struct_name/enum_name in a value_t to use qualified name

	type(value_t), intent(inout) :: val
	character(len = *), intent(in) :: prefix

	if (val%type == struct_type) then
		if (allocated(val%struct_name)) then
			val%struct_name = prefix // "::" // val%struct_name
		end if
	else if (val%type == enum_type) then
		if (allocated(val%enum_name)) then
			val%enum_name = prefix // "::" // val%enum_name
		end if
	else if (val%type == array_type) then
		! Handle arrays of structs
		if (allocated(val%array)) then
			if (val%array%type == struct_type) then
				if (allocated(val%struct_name)) then
					val%struct_name = prefix // "::" // val%struct_name
				end if
			else if (val%array%type == enum_type) then
				if (allocated(val%enum_name)) then
					val%enum_name = prefix // "::" // val%enum_name
				end if
			end if
		end if
	end if

end subroutine qualify_value_struct_name

!===============================================================================

recursive module subroutine parse_if_statement(parser, statement)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement

	!********

	integer :: cond_beg, cond_end, type_

	type(syntax_node_t)  :: condition, if_clause, else_clause
	type(syntax_token_t) :: if_token, else_token
	type(text_span_t) :: span

	!print *, 'parse_if_statement'

	call parser%match(if_keyword, if_token)

	cond_beg  = parser%peek_pos(0)
	call parser%parse_expr(expr=condition)
	cond_end  = parser%peek_pos(0) - 1

	! Check that condition type is bool.  If the condition depends on a fn which
	! is declared below, it may be unknown on pass 0
	type_ = condition%val%type
	if (type_ /= bool_type .and. type_ /= unknown_type) then
		span = new_span(cond_beg, cond_end - cond_beg + 1)
		call parser%diagnostics%push(err_non_bool_condition( &
			parser%context(), span, parser%text(cond_beg, cond_end), &
			"if-statement"))
	end if

	call parse_scoped_statement(parser, if_clause)

	statement%kind = if_statement
	call syntax_node_move(condition, statement%condition)
	call syntax_node_move(if_clause, statement%if_clause)

	if (parser%current_kind() == else_keyword) then
		call parser%match(else_keyword, else_token)
		call parse_scoped_statement(parser, else_clause)
		call syntax_node_move(else_clause, statement%else_clause)
	end if

	! No additional parsing work is required to handle "else if".  That's just
	! an else clause which contains another if statement

end subroutine parse_if_statement

!===============================================================================

recursive module subroutine parse_if_expr(parser, expr)

	! An `if` which is used as a value, like `let a = if c {1} else {2};`.  The
	! braces are required here, unlike an `if` statement's, because a value may
	! start with `-`, `(`, or `[`, which would continue the condition

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: expr

	!********

	integer :: cond_beg, cond_end, else_beg, else_end, iprev, ndiag0

	logical :: opt_struct, bad

	type(syntax_node_t)  :: condition, if_clause, else_clause
	type(syntax_token_t) :: if_token, else_token
	type(text_span_t) :: span

	type(value_t) :: if_val, else_val

	call parser%match(if_keyword, if_token)

	cond_beg = parser%peek_pos(0)
	call parser%parse_expr(expr=condition)
	cond_end = parser%peek_pos(0) - 1

	call parser%check_enum_name_value(condition)
	if (condition%val%type /= bool_type .and. condition%val%type /= unknown_type) then
		span = new_span(cond_beg, cond_end - cond_beg + 1)
		call parser%diagnostics%push(err_non_bool_condition( &
			parser%context(), span, parser%text(cond_beg, cond_end), &
			"if-expression"))
	end if

	ndiag0 = parser%diagnostics%len_
	call parse_if_branch(parser, if_clause)
	if_val = if_clause%val

	expr%kind = if_expr
	call syntax_node_move(condition, expr%condition)
	call syntax_node_move(if_clause, expr%if_clause)

	if (parser%current_kind() /= else_keyword) then
		! A malformed if-branch already has a diagnostic, and the parser may be
		! lost before the `else`
		if (parser%diagnostics%len_ == ndiag0) then
			span = new_span(if_token%pos, len(if_token%text))
			call parser%diagnostics%push(err_if_expr_no_else( &
				parser%context(), span))
		end if
		expr%val%type = unknown_type
		return
	end if
	call parser%match(else_keyword, else_token)

	else_beg = parser%peek_pos(0)
	if (parser%current_kind() == if_keyword) then
		call parser%parse_if_expr(else_clause)
	else
		call parse_if_branch(parser, else_clause)
	end if
	else_val = else_clause%val
	call syntax_node_move(else_clause, expr%else_clause)

	! The end of the last token of the else-branch
	iprev = parser%peek_index(0) - 1
	else_end = parser%tokens(iprev)%pos + len(parser%tokens(iprev)%text) - 1

	! A branch may be unknown on pass 0, or after another diagnostic
	if (if_val%type == unknown_type .or. else_val%type == unknown_type) then
		expr%val%type = unknown_type
		return
	end if

	! A struct and a `null` make a `?Struct`
	opt_struct = &
		(if_val%type == null_type .and. else_val%type == struct_type) .or. &
		(else_val%type == null_type .and. if_val%type == struct_type)

	! Either way around, so that a `?Struct` can be either branch
	bad = if_val%type == void_type .or. else_val%type == void_type
	if (.not. bad .and. .not. opt_struct) then
		if (types_match(if_val, else_val) /= TYPE_MATCH) &
			bad = types_match(else_val, if_val) /= TYPE_MATCH
	end if

	if (bad) then
		span = new_span(else_beg, else_end - else_beg + 1)
		call parser%diagnostics%push(err_if_expr_types( &
			parser%context(), span, type_name(if_val), type_name(else_val)))
		expr%val%type = unknown_type
		return
	end if

	! If either branch may be null, so may the result
	if (if_val%type == null_type .or. else_val%is_opt) then
		expr%val = else_val
	else
		expr%val = if_val
	end if
	if (opt_struct) expr%val%is_opt = .true.

end subroutine parse_if_expr

!===============================================================================

recursive subroutine parse_if_branch(parser, branch)

	! `{ value }`, in a scope of its own, so that a `let` can't leak out of a
	! branch which may not run

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: branch

	!********

	type(syntax_token_t) :: left, right

	call parser%match(lbrace_token, left)

	call parser%vars%push_scope()
	call parser%locs%push_scope()

	call parser%parse_expr_statement(branch)
	call parser%check_enum_name_value(branch)

	call parser%vars%pop_scope()
	call parser%locs%pop_scope()

	call parser%match(rbrace_token, right)

end subroutine parse_if_branch

!===============================================================================

recursive subroutine parse_scoped_statement(parser, statement)

	! A braceless body, like `if (c) let x = 1;`, gets its own scope like a
	! block does, so its `let` can't leak out to code where it never ran

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement

	call parser%vars%push_scope()
	call parser%locs%push_scope()

	call parser%parse_statement(statement)

	call parser%vars%pop_scope()
	call parser%locs%pop_scope()

end subroutine parse_scoped_statement

!===============================================================================

recursive module subroutine parse_for_statement(parser, statement)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement

	!********

	integer :: arr_beg, arr_end

	type(syntax_node_t)  :: array, body
	type(syntax_token_t) :: for_token, in_token, identifier

	type(text_span_t) :: span

	type(value_t) :: dummy

	!  For loop syntax:
	!
	!    for i in [1: 5]
	!       { i; }
	!    // 1, 2, 3, 4 // ubound not inclusive
	!
	!  steps:
	!
	!    for i in [1: 2: 7]
	!    // 1,    3,    5
	!
	!   // And finally, after doing some array handling work, something like:
	!    for i in [1, 2, 4, 5]
	!    // 1, 2,   4, 5  // last elem *is* included
	!
	!  * For steps, rust has `for x in (1..10).step_by(2) {}`, which I hate

	call parser%match(for_keyword, for_token)

	call parser%vars%push_scope()
	call parser%locs%push_scope()

	call parser%match(identifier_token, identifier)
	call parser%check_type_clash(identifier%text, identifier%pos)

	call parser%match(in_keyword, in_token)

	arr_beg  = parser%peek_pos(0)
	!array      = parser%parse_array_expr()
	call parser%parse_primary_expr(array)
	arr_end  = parser%peek_pos(0) - 1

	call parser%push_var(statement)

	! Auto declare loop iterator in for statement (HolyC doesn't let you do
	! that!).  The 'let' keyword is not used:
	!
	!     for i in [lower, upper]
	!        {}

	! Insert the identifier's type into the dict. This is a local scope, so
	! there's no need to check io

	!print *, 'identifier%text = ', identifier%text
	!print *, 'allocated(array%lbound) = ', allocated(array%lbound)

	!if (allocated(array%lbound)) then
	if (allocated(array%val%array)) then

		!print *, 'array%val%type = ', kind_name(array%val%type) ! "array_type" :(
		!print *, 'array type = ', kind_name(array%val%array%type)

		! Pathological code like `for <EOF>` can crash the parser :(

		! Array iterator type could be i32 or i64, and lbound type might not
		! match ubound type!
		dummy%type = array%val%array%type

		! `[[1]; n]` is an error (E57), but its element type is still an array,
		! which has no array_t behind this scalar loop var to subscript
		if (dummy%type == array_type) dummy%type = unknown_type

		if (dummy%type == enum_type) then
			! Propagate the enum identity so uses of the loop var (e.g. `s ==
			! Suit.Clubs` inside the body) don't misfire the cross-enum
			! mismatch check, which requires enum_name/enum_cookie to be set
			if (allocated(array%val%enum_name)) dummy%enum_name = array%val%enum_name
			if (allocated(array%val%enum_cookie)) dummy%enum_cookie = array%val%enum_cookie
		else if (dummy%type == struct_type) then
			! Likewise for the identity of a struct, which the Fortran backend needs
			! to know the type of the loop var
			if (allocated(array%val%struct_name)) dummy%struct_name = array%val%struct_name
			if (allocated(array%val%struct_cookie)) &
				dummy%struct_cookie = array%val%struct_cookie
			dummy%struct_reg_idx = array%val%struct_reg_idx
		end if
		if (parser%is_loc) then
			call parser%locs%insert(identifier%text, dummy, statement%id_index)
		else
			call parser%vars%insert(identifier%text, dummy, statement%id_index)
		end if

	else

		dummy%type = array%val%type
		if (parser%is_loc) then
			call parser%locs%insert(identifier%text, dummy, statement%id_index)
		else
			call parser%vars%insert(identifier%text, dummy, statement%id_index)
		end if

		! I guess we could allow a 1-loop iteration on a scalar if that's
		! worthwhile.  Eval would need some work

		if (array%val%type /= str_type) then
			span = new_span(arr_beg, arr_end - arr_beg + 1)
			call parser%diagnostics%push(err_non_array_loop( &
				parser%context(), span, parser%text(arr_beg, arr_end)))
		end if

	end if

	parser%loop_depth = parser%loop_depth + 1
	call parser%parse_statement(body)
	parser%loop_depth = parser%loop_depth - 1

	statement%kind       = for_statement
	statement%identifier = identifier
	call syntax_node_move(array, statement%array)
	call syntax_node_move(body,  statement%body)

	call parser%vars%pop_scope()
	call parser%locs%pop_scope()

end subroutine parse_for_statement

!===============================================================================

recursive module subroutine parse_while_statement(parser, statement)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement

	!********

	integer :: cond_beg, cond_end, type_

	type(syntax_node_t)  :: body, condition
	type(syntax_token_t) :: while_token
	type(text_span_t) :: span

	call parser%match(while_keyword, while_token)

	cond_beg  = parser%peek_pos(0)
	call parser%parse_expr(expr=condition)
	cond_end  = parser%peek_pos(0) - 1

	! Check that condition type is bool
	type_ = condition%val%type
	if (type_ /= bool_type .and. type_ /= unknown_type) then
		span = new_span(cond_beg, cond_end - cond_beg + 1)
		call parser%diagnostics%push(err_non_bool_condition( &
			parser%context(), span, parser%text(cond_beg, cond_end), &
			"while-loop"))
	end if

	parser%loop_depth = parser%loop_depth + 1
	call parse_scoped_statement(parser, body)
	parser%loop_depth = parser%loop_depth - 1

	statement%kind = while_statement
	call syntax_node_move(condition, statement%condition)
	call syntax_node_move(body,      statement%body)

end subroutine parse_while_statement

!===============================================================================

recursive logical function at_case_body_start(parser) result(at_body)

	! True when the parser is sitting at the start of a `case` arm's body
	! statement rather than another match-value expression.  Used to allow a
	! trailing comma in the value list, e.g. `case 1, 2, { ... }`, consistent
	! with enum declarations (parse_struct.f90's at_method_start() neighbor) and
	! array literals (parse_array.f90's trailing-comma check).  Kind list
	! mirrors parse_statement()'s select-case dispatch above.  when_keyword is
	! included too, so a trailing comma before a guard, e.g. `case 1, 2, when
	! c { ... }`, also terminates the value list

	class(parser_t) :: parser

	at_body = any(parser%current_kind() == [lbrace_token, return_keyword, &
		if_keyword, for_keyword, while_keyword, switch_keyword, &
		break_keyword, continue_keyword, let_keyword, use_keyword, &
		when_keyword])

end function at_case_body_start

!===============================================================================

subroutine check_case_range_bound(parser, subj_type, subj_val, bound, beg, end_)

	! Shared type check for both ends of a `case lo:hi` range: the bound must
	! be orderable against the switch subject with `<`, mirroring the
	! double_equals_token check that plain case values get in parse_case_clause()
	! below.  is_binary_op_allowed()'s greater/less-token branch already
	! restricts ordering to numeric-vs-numeric or str-vs-str, which is exactly
	! what excludes bool and enum range bounds

	class(parser_t) :: parser
	integer, intent(in) :: subj_type, beg, end_
	type(value_t), intent(in) :: subj_val
	type(syntax_node_t), intent(in) :: bound

	!********

	integer :: bound_type
	logical :: is_op_allowed
	type(text_span_t) :: span

	bound_type = bound%val%type

	if (subj_type == unknown_type .or. bound_type == unknown_type) then
		! Stop cascading errors.  May happen on pass 0 when the subject or a
		! range bound depends on a fn declared later in the file
		is_op_allowed = .true.
	else
		! There's no ordering on whole arrays, so an array subject can't take
		! a range either
		is_op_allowed = subj_type /= array_type .and. &
			bound_type /= array_type .and. &
			is_binary_op_allowed(subj_type, less_token, bound_type, &
			unknown_type, unknown_type)
	end if

	if (.not. is_op_allowed) then
		span = new_span(beg, end_ - beg + 1)
		call parser%diagnostics%push(err_bad_case_range_type( &
			parser%context(), span, parser%text(beg, end_), &
			type_name(bound%val), type_name(subj_val)))
	end if

end subroutine check_case_range_bound

!===============================================================================

recursive subroutine parse_case_range(parser, subj_type, subj_val, lo, lo_beg, lo_end, &
		range)

	! Parse the `:hi` half of a `case lo:hi` range, given the already-parsed
	! `lo` bound.  Half-open like every other `:` range in syntran (e.g.
	! `[0: 5]`): matches when lo <= subj < hi.
	!
	! AST shape:
	!
	!   case_range   %lbound_ = lower bound (inclusive)
	!                %ubound_ = upper bound (exclusive)

	class(parser_t) :: parser
	integer, intent(in) :: subj_type
	type(value_t), intent(in) :: subj_val
	type(syntax_node_t), intent(inout) :: lo
	integer, intent(in) :: lo_beg, lo_end
	type(syntax_node_t), intent(out) :: range

	!********

	integer :: hi_beg, hi_end
	type(syntax_node_t) :: hi

	call check_case_range_bound(parser, subj_type, subj_val, lo, lo_beg, lo_end)

	hi_beg = parser%peek_pos(0)
	call parser%parse_expr(expr = hi)
	hi_end = parser%peek_pos(0) - 1

	! An array subject makes both bounds unorderable for the same one reason,
	! so it's reported on lo only
	if (subj_type == array_type) then
		call check_case_range_bound(parser, unknown_type, subj_val, hi, hi_beg, hi_end)
	else
		call check_case_range_bound(parser, subj_type, subj_val, hi, hi_beg, hi_end)
	end if

	range%kind = case_range
	range%val%type = lo%val%type

	call syntax_node_move(lo, range%lbound_)
	call syntax_node_move(hi, range%ubound_)

end subroutine parse_case_range

!===============================================================================

recursive subroutine parse_case_clause(parser, subj_type, subj_val, clause)

	! Parse one `case <val>, <val>, ... [when <cond>] <body>` arm, or a
	! guard-only `case when <cond> <body>` arm.  Not a
	! parser_t type-bound procedure -- purely a local helper for
	! parse_switch_statement(), following the backpatch_breaks precedent in
	! compile_ctrl.f90.
	!
	! AST shape:
	!
	!   case_clause   %elems(:)   = this arm's match-value/case_range
	!                               expressions, in source order.  Zero-length
	!                               for a guard-only arm, which matches any
	!                               subject and so always has a %condition
	!                 %condition  = optional `when` guard, checked only after
	!                               a value/range has already matched (or
	!                               immediately, for a guard-only arm)
	!                 %body       = this arm's body statement

	class(parser_t) :: parser
	integer, intent(in) :: subj_type
	type(value_t), intent(in) :: subj_val
	type(syntax_node_t), intent(out) :: clause

	!********

	integer :: i, val_beg, val_end, val_type, cond_beg, cond_end
	logical :: is_op_allowed

	type(syntax_node_t)  :: val_tmp, range_tmp, guard, body
	type(syntax_node_vector_t) :: vals
	type(syntax_token_t) :: case_token, comma, colon, when_token
	type(text_span_t) :: span

	call parser%match(case_keyword, case_token)

	vals = new_syntax_node_vector()

	do
		! A guard-only arm, `case when <cond> { ... }`, has no match values at
		! all: it matches any subject for which the guard holds.  Leave elems(:)
		! zero-length -- compile_switch_statement() then falls straight into the
		! guard instead of emitting a "nothing matched" jump.  Only reachable on
		! the first iteration, since a trailing comma already exits the loop via
		! at_case_body_start().  This is sugar for a wildcard `case _ when
		! <cond>`, and must keep meaning the same thing if `_` ever lands
		if (parser%current_kind() == when_keyword .and. vals%len_ == 0) exit

		val_beg = parser%peek_pos(0)
		call parser%parse_expr(expr = val_tmp)
		val_end = parser%peek_pos(0) - 1

		if (parser%current_kind() == colon_token) then

			! `case lo:hi` range, e.g. `case 1:10`
			call parser%match(colon_token, colon)
			call parse_case_range(parser, subj_type, subj_val, val_tmp, val_beg, &
				val_end, range_tmp)
			call vals%push_move(range_tmp)

		else

			val_type = val_tmp%val%type

			if (subj_type == unknown_type .or. val_type == unknown_type) then
				! Stop cascading errors.  May happen on pass 0 when the subject
				! or a case value depends on a fn declared later in the file
				is_op_allowed = .true.
			else
				! Array vs scalar is never allowed here: an array subject only
				! matches whole-array values, and vice versa
				is_op_allowed = (subj_type == array_type) .eqv. &
					(val_type == array_type)
				! The _val wrapper also catches two same-kind enum_type values
				! that belong to different enums, e.g. `Suit.Hearts == Card.Jack`
				if (is_op_allowed) is_op_allowed = &
					is_binary_op_allowed_val(subj_val, double_equals_token, val_tmp%val)
			end if

			if (.not. is_op_allowed) then
				span = new_span(val_beg, val_end - val_beg + 1)
				call parser%diagnostics%push(err_bad_case_type( &
					parser%context(), span, parser%text(val_beg, val_end), &
					type_name(val_tmp%val), type_name(subj_val)))

			else if (subj_type == array_type .and. val_type == array_type .and. &
				allocated(subj_val%array) .and. allocated(val_tmp%val%array)) then
				! Rank is static and `==` between arrays of different rank is
				! E49 in parse_expr.f90, so `case v` (defined as `subj == v`)
				! reports the same.  A differing *extent* is a runtime
				! non-match instead, since sizes aren't static.  The allocated()
				! guards are needed since a value can be array_type with its
				! array not yet resolved (e.g. pass 0)
				if (subj_val%array%rank /= val_tmp%val%array%rank) then
					span = new_span(val_beg, val_end - val_beg + 1)
					call parser%diagnostics%push(err_binary_ranks( &
						parser%context(), span, "==", &
						subj_val%array%rank, val_tmp%val%array%rank))
				end if
			end if

			call vals%push_move(val_tmp)

		end if

		if (parser%current_kind() /= comma_token) exit
		call parser%match(comma_token, comma)

		! Allow a trailing comma before the body or a guard, e.g.
		! `case 1, 2, { ... }` or `case 1, 2, when c { ... }`
		if (at_case_body_start(parser)) exit
	end do

	if (parser%current_kind() == when_keyword) then

		! `when <cond>` guard, checked only once one of this arm's values or
		! ranges has already matched.  Must be spelled `when`, never `if`:
		! `case 1 if c { ... }` already parses as value `1` with the
		! if-statement as the arm's body
		call parser%match(when_keyword, when_token)

		cond_beg = parser%peek_pos(0)
		call parser%parse_expr(expr = guard)
		cond_end = parser%peek_pos(0) - 1

		if (guard%val%type /= bool_type .and. guard%val%type /= unknown_type) then
			span = new_span(cond_beg, cond_end - cond_beg + 1)
			call parser%diagnostics%push(err_non_bool_condition( &
				parser%context(), span, parser%text(cond_beg, cond_end), &
				"case-guard"))
		end if

		call syntax_node_move(guard, clause%condition)

	end if

	call parse_scoped_statement(parser, body)

	clause%kind = case_clause
	call syntax_node_move(body, clause%body)

	allocate(clause%elems(vals%len_))
	do i = 1, vals%len_
		call syntax_node_move_into(vals%v(i), clause%elems(i))
	end do

end subroutine parse_case_clause

!===============================================================================

recursive module subroutine parse_switch_statement(parser, statement)

	! switch-statement syntax:
	!
	!   switch <subject>
	!   {
	!       case <val1>, <lo>:<hi>, ... [when <cond>] { <body> }
	!       ...
	!       default { <body> }
	!   }
	!
	! The subject is evaluated exactly once (compile_ctrl.f90 caches it in a
	! hidden slot), arms are tested top-to-bottom, and the first match wins;
	! there is no fallthrough.  `default` is optional and its position among
	! the arms doesn't matter.  A `lo:hi` value is a half-open range
	! (lo <= subj < hi, like every other `:` range in syntran), and an
	! optional `when` guard is checked only once one of the arm's values or
	! ranges has already matched -- a false guard falls through to the next
	! arm, not to `default`.
	!
	! AST shape (no new syntax_node_t members -- see parse_case_clause() and
	! parse_case_range() above for case_clause's and case_range's shapes):
	!
	!   switch_statement   %condition   = subject expression
	!                      %members(:)  = case_clause nodes, in source order
	!                      %else_clause = the `default` arm body (optional)
	!                      %id_index /
	!                      %is_loc      = the hidden subject slot

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement

	!********

	integer :: i, subj_beg, subj_end, subj_type, pos0
	logical :: has_default, bad_subj

	type(syntax_node_t)  :: subject, def_body, clause
	type(syntax_node_vector_t) :: arms
	type(syntax_token_t) :: switch_token, lbrace, rbrace, dummy, default_token
	type(text_span_t) :: span

	call parser%match(switch_keyword, switch_token)

	subj_beg  = parser%peek_pos(0)
	call parser%parse_expr(expr = subject)
	subj_end  = parser%peek_pos(0) - 1

	! Whitelist rather than is_binary_op_allowed(): that helper permits
	! void == void.  An array subject is matched by whole-array equality
	! (OP_EQ_ARRAY) rather than the elementwise `==`, which would yield a
	! bool array that can't drive a scalar conditional jump.  Its element type
	! must be one that equality supports, so struct arrays are still out
	subj_type = subject%val%type
	bad_subj = .not. any(subj_type == [bool_type, i32_type, i64_type, &
		f32_type, f64_type, str_type, enum_type, array_type, unknown_type])
	if (subj_type == array_type .and. .not. bad_subj) then
		if (allocated(subject%val%array)) then
			bad_subj = .not. any(subject%val%array%type == [bool_type, &
				i32_type, i64_type, f32_type, f64_type, str_type, enum_type, &
				unknown_type])
		end if
	end if
	if (bad_subj) then
		span = new_span(subj_beg, subj_end - subj_beg + 1)
		call parser%diagnostics%push(err_bad_switch_type( &
			parser%context(), span, parser%text(subj_beg, subj_end), &
			type_name(subject%val)))
		! Stop cascading errors: treat the subject as unknown_type so
		! parse_case_clause() doesn't also flag every case value as
		! incomparable to it
		subj_type = unknown_type
	end if

	! Hidden subject slot, mirroring the for-loop iterator idiom in
	! parse_for_statement() above.  Not inserted into any symbol table (it
	! has no name), so no scope needs to be pushed for it
	call parser%push_var(statement)

	call parser%match(lbrace_token, lbrace)

	arms = new_syntax_node_vector()
	has_default = .false.

	do while ( &
		parser%current_kind() /= eof_token .and. &
		parser%current_kind() /= rbrace_token)

		pos0 = parser%pos

		if (parser%current_kind() == default_keyword) then

			call parser%match(default_keyword, default_token)

			if (has_default) then
				span = new_span(default_token%pos, len(default_token%text))
				call parser%diagnostics%push(err_dup_default( &
					parser%context(), span))
			end if

			call parse_scoped_statement(parser, def_body)

			if (.not. has_default) &
				call syntax_node_move(def_body, statement%else_clause)
			has_default = .true.

		else

			call parse_case_clause(parser, subj_type, subject%val, clause)
			call arms%push_move(clause)

		end if

		! Avoid infinite loops on malformed input
		if (parser%pos == pos0) call parser%next(dummy)

	end do

	call parser%match(rbrace_token, rbrace)

	statement%kind = switch_statement
	call syntax_node_move(subject, statement%condition)

	allocate(statement%members(arms%len_))
	do i = 1, arms%len_
		call syntax_node_move_into(arms%v(i), statement%members(i))
	end do

end subroutine parse_switch_statement

!===============================================================================

recursive module subroutine parse_block_statement(parser, block)

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: block

	!********

	type(syntax_node_vector_t) :: members
	type(syntax_token_t) :: left, right, dummy
	type(syntax_node_t)  :: stmt_tmp

	integer :: i, pos0

	members = new_syntax_node_vector()
	i = 0

	call parser%match(lbrace_token, left)

	call parser%vars%push_scope()
	call parser%locs%push_scope()

	do while ( &
		parser%current_kind() /= eof_token .and. &
		parser%current_kind() /= rbrace_token)

		pos0 = parser%pos
		i = i + 1

		call parser%parse_statement(stmt_tmp)
		call members%push_move(stmt_tmp)

		! Avoid infinite loops on malformed blocks
		if (parser%pos == pos0) call parser%next(dummy)

	end do

	call parser%vars%pop_scope()
	call parser%locs%pop_scope()

	call parser%match(rbrace_token, right)

	block%kind = block_statement

	! Move members from vector directly (avoids deep copy)
	allocate(block%members(members%len_))
	do i = 1, members%len_
		call syntax_node_move_into(members%v(i), block%members(i))
	end do

end subroutine parse_block_statement

!===============================================================================

recursive module subroutine parse_statement(parser, statement)

	use syntran__errors_m

	class(parser_t) :: parser
	type(syntax_node_t), intent(out) :: statement

	!********

	integer :: pos_beg, pos_end

	type(syntax_token_t) :: semi

	type(text_span_t) :: span

	! Unit (file) of the statement's first token, for diagnostics pushed after
	! its trailing `;` is matched.  By then the current token can belong to a
	! `#include` spliced in right after, so parser%context() would report them
	! against the wrong file.  c.f. parse_use_statement().  This is an index,
	! not a copy of the context, because that would copy the whole source text
	! for every statement
	integer :: stmt_unit

	! Captured before dispatch so every statement kind gets a location --
	! not just the `default` expr-statement case below -- for runtime-error
	! stack traces (c.f. append_rt_trace(), vm_exec.f90).  parser%contexts
	! is a per-compilation copy (new_parser(), parse_misc.f90) of the
	! process-global src_registry (errors.f90); its %src_id field is what
	! survives past parsing
	integer :: stmt_src_id, stmt_src_pos

	stmt_src_pos = parser%peek_pos(0)
	stmt_unit    = parser%current_unit()
	stmt_src_id  = parser%contexts%v(stmt_unit)%src_id

	select case (parser%current_kind())
	case (lbrace_token)
		call parser%parse_block_statement(statement)

	case (if_keyword)
		call parser%parse_if_statement(statement)

	case (for_keyword)
		call parser%parse_for_statement(statement)

	case (while_keyword)
		call parser%parse_while_statement(statement)

	case (switch_keyword)
		call parser%parse_switch_statement(statement)

	case (return_keyword)
		call parser%parse_return_statement(statement)

	case (break_keyword)
		call parser%parse_break_statement(statement)

	case (continue_keyword)
		call parser%parse_continue_statement(statement)

	case (use_keyword)
		call parser%parse_use_statement(statement)

	case default
		pos_beg   = parser%peek_pos(0)
		call parser%parse_expr_statement(statement)
		pos_end   = parser%peek_pos(0)
		call parser%match(semicolon_token, semi)

		! A statement that is just a fn name, e.g. `hi;`, is a call that is
		! missing its parens.  Unlike other expression statements this is an
		! error in the REPL too, where it would otherwise silently do nothing
		if (parser%ipass > 0 .and. statement%kind == fn_ref_expr) then
			span = new_span(statement%identifier%pos, len(statement%identifier%text))
			call parser%diagnostics%push( &
				err_fn_missing_parens(parser%contexts%v(stmt_unit), &
				span, statement%identifier%text))
		end if

		if (.not. parser%repl .and. parser%ipass > 0) then
			!print *, "statement kind = ", kind_name(statement%kind)

			! Ban expression statements.  I tried for a while to put this
			! logic inside of parse_expr_statement() but it is difficult to
			! get the recursive descent parsing logic correct, especially
			! considering that it is allowed in the REPL but not in script
			! files, and moreso with edge cases like nested assignment.
			! It's much easier to parse it unconditionally and then check it
			! afterwards here
			!
			! Many tests depend on the REPL style behavior where there is
			! just one statement, and the value is returned implicitly
			! without an explicit `return`

			! unknown_type means a prior error already tainted this expression;
			! skip the expression-statement check to avoid cascading E9 errors
			if (statement%val%type /= unknown_type) then

				select case (statement%kind)
				case (let_expr, assignment_expr)
					! Do nothing.  These kinds of expressions are allowed

				case (fn_ref_expr)
					! Already reported above as a missing-parens error

				case (fn_call_expr, fn_call_intr_expr, method_call_expr, fn_call_ptr_expr)
					! Only allow void fn call statements.  Don't allow
					! discarding fn return value

					!print *, "fn ret type = ", kind_name(statement%val%type)

					if (statement%val%type /= void_type) then
						span = new_span(pos_beg, pos_end - pos_beg + 1)
						call parser%diagnostics%push( &
							err_bad_expr(parser%contexts%v(stmt_unit), &
							span))
					end if

				case default
					span = new_span(pos_beg, pos_end - pos_beg + 1)
					call parser%diagnostics%push( &
						err_bad_expr(parser%contexts%v(stmt_unit), &
						span))
				end select

			end if

		end if

	end select

	! Stamp the location captured above onto the finished node.  statement
	! is intent(out), so this must come after every branch above has had a
	! chance to set it -- not before
	statement%src_id  = stmt_src_id
	statement%src_pos = stmt_src_pos

end subroutine parse_statement

!===============================================================================

end submodule syntran__parse_control

!===============================================================================

