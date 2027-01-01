
!===============================================================================

module syntran__intr_fns_io_m

	use syntran__types_m

	implicit none

!===============================================================================

contains

!===============================================================================

subroutine declare_io_fns(fns, id_index, fn_array)

	! Declare I/O and string intrinsic functions

	type(fns_t), intent(inout) :: fns
	integer, intent(inout) :: id_index
	type(fn_t), allocatable, intent(out) :: fn_array(:)

	!********

	type(fn_t) :: println_fn, str_fn, len_fn, repeat_i32_fn, repeat_i64_fn, args_fn, &
		parse_i32_fn, parse_i64_fn, parse_f32_fn, parse_f64_fn, parse_bool_fn, &
		char_fn, i32_sca_fn, i32_arr_fn, i64_sca_fn, i64_arr_fn, &
		f32_sca_fn, f32_arr_fn, f64_sca_fn, f64_arr_fn, &
		open_fn, readln_fn, writeln_fn, eof_fn, close_fn, exit_fn, &
		getenv_fn, hasenv_fn, system_fn, exists_fn, read_file_fn, variant_of_fn, &
		type_of_fn, name_of_fn, debug_fn, try_open_fn, &
		print_trace_fn, stack_trace_fn, caller_fn, print_fn, write_fn, format_fn, printf_fn, writef_fn

	! std::read_<type>(): the stub that is registered as the std-only name, then
	! the scalar overload and the array overload, for each of 4 types
	type(fn_t) :: read_fns(12)

	integer :: k, elem_type
	character(len = :), allocatable :: type_name_

	!********

	! std::format(fmt, values...) is a string built from a literal format string, with
	! a `{}` or `{:spec}` for each value.  Its placeholders are checked against
	! the values by check_format_call() in parse_fn.f90
	format_fn%type%type = str_type

	allocate(format_fn%params(1))
	allocate(format_fn%param_names%v(1))
	format_fn%params(1)%type = str_type
	format_fn%param_names%v(1)%s = "fmt"

	format_fn%variadic_min  = 0
	format_fn%variadic_type = any_type
	format_fn%variadic_name = "value"

	call fns%insert("std::format", format_fn, id_index)

	!********

	! std::print() is println() without the trailing newline
	print_fn%type%type = void_type

	allocate(print_fn%params(0))
	allocate(print_fn%param_names%v(0))

	print_fn%variadic_min  = 0
	print_fn%variadic_type = any_type
	print_fn%variadic_name = "value"

	call fns%insert("std::print", print_fn, id_index)

	!********

	println_fn%type%type = void_type

	allocate(println_fn%params(0))
	allocate(println_fn%param_names%v(0))
	!println_fn%param_names%v(1)%s = "a"

	println_fn%variadic_min  = 0
	println_fn%variadic_type = any_type
	println_fn%variadic_name = "value"

	call fns%insert("println", println_fn, id_index)

	!********

	str_fn%type%type = str_type

	allocate(str_fn%params(0))
	allocate(str_fn%param_names%v(0))
	!str_fn%param_names%v(1)%s = "a"

	str_fn%variadic_min  = 0
	str_fn%variadic_type = any_type
	str_fn%variadic_name = "value"

	call fns%insert("str", str_fn, id_index)

	!********

	len_fn%type%type = i64_type
	allocate(len_fn%params(1))
	allocate(len_fn%param_names%v(1))
	len_fn%params(1)%type = str_type
	len_fn%param_names%v(1)%s = "str"

	call fns%insert("len", len_fn, id_index)

	!********

	! repeat() is overloaded on the type of ncopies, so that e.g. the i64 result
	! of len() can be used directly.  See resolve_overload() in intr_fns.f90
	repeat_i32_fn%type%type = str_type
	allocate(repeat_i32_fn%params(2))
	allocate(repeat_i32_fn%param_names%v(2))

	repeat_i32_fn%params(1)%type = str_type
	repeat_i32_fn%param_names%v(1)%s = "str"

	repeat_i32_fn%params(2)%type = i32_type
	repeat_i32_fn%param_names%v(2)%s = "ncopies"

	call fns%insert("0repeat_i32", repeat_i32_fn, id_index)

	!********

	repeat_i64_fn%type%type = str_type
	allocate(repeat_i64_fn%params(2))
	allocate(repeat_i64_fn%param_names%v(2))

	repeat_i64_fn%params(1)%type = str_type
	repeat_i64_fn%param_names%v(1)%s = "str"

	repeat_i64_fn%params(2)%type = i64_type
	repeat_i64_fn%param_names%v(2)%s = "ncopies"

	call fns%insert("0repeat_i64", repeat_i64_fn, id_index)

	!********

	! std::args() returns an array of strings containing command-line arguments
	! passed after `--`.  This is an std-only function: it must be called as
	! std::args(), not just args()
	args_fn%type%type = array_type
	allocate(args_fn%type%array)
	args_fn%type%array%type = str_type
	args_fn%type%array%rank = 1

	allocate(args_fn%params(0))
	allocate(args_fn%param_names%v(0))

	call fns%insert("std::args", args_fn, id_index)

	!********

	! Should this accept any type?  f32 can be converted implicitly so there
	! shouldn't be a need for other types

	! Each one takes an optional by-ref `ok`, see new_parse_fn()

	parse_i32_fn = new_parse_fn(i32_type)
	call fns%insert("parse_i32", parse_i32_fn, id_index)

	!********

	parse_i64_fn = new_parse_fn(i64_type)
	call fns%insert("parse_i64", parse_i64_fn, id_index)

	!********

	parse_f32_fn = new_parse_fn(f32_type)
	call fns%insert("parse_f32", parse_f32_fn, id_index)

	!********

	parse_f64_fn = new_parse_fn(f64_type)
	call fns%insert("parse_f64", parse_f64_fn, id_index)

	!********

	parse_bool_fn = new_parse_fn(bool_type)
	call fns%insert("parse_bool", parse_bool_fn, id_index)

	!********

	char_fn%type%type = str_type
	allocate(char_fn%params(1))
	allocate(char_fn%param_names%v(1))

	char_fn%params(1)%type = i32_type

	char_fn%param_names%v(1)%s = "i"

	call fns%insert("char", char_fn, id_index)

	!********

	i32_sca_fn%type%type = i32_type
	allocate(i32_sca_fn%params(1))
	allocate(i32_sca_fn%param_names%v(1))

	i32_sca_fn%params(1)%type = any_type

	i32_sca_fn%param_names%v(1)%s = "a"

	call fns%insert("0i32_sca", i32_sca_fn, id_index)

	!********

	i32_arr_fn%type%type = array_type
	allocate(i32_arr_fn%type%array)
	i32_arr_fn%type%array%type = i32_type
	i32_arr_fn%type%array%rank = -1

	allocate(i32_arr_fn%params(1))
	allocate(i32_arr_fn%param_names%v(1))

	i32_arr_fn%params(1)%type = any_type

	i32_arr_fn%param_names%v(1)%s = "a"

	call fns%insert("0i32_arr", i32_arr_fn, id_index)

	!********

	i64_sca_fn%type%type = i64_type
	allocate(i64_sca_fn%params(1))
	allocate(i64_sca_fn%param_names%v(1))

	i64_sca_fn%params(1)%type = any_type

	i64_sca_fn%param_names%v(1)%s = "a"

	call fns%insert("0i64_sca", i64_sca_fn, id_index)

	!********

	i64_arr_fn%type%type = array_type
	allocate(i64_arr_fn%type%array)
	i64_arr_fn%type%array%type = i64_type
	i64_arr_fn%type%array%rank = -1

	allocate(i64_arr_fn%params(1))
	allocate(i64_arr_fn%param_names%v(1))

	i64_arr_fn%params(1)%type = any_type

	i64_arr_fn%param_names%v(1)%s = "a"

	call fns%insert("0i64_arr", i64_arr_fn, id_index)

	!********

	f32_sca_fn%type%type = f32_type
	allocate(f32_sca_fn%params(1))
	allocate(f32_sca_fn%param_names%v(1))

	f32_sca_fn%params(1)%type = any_type

	f32_sca_fn%param_names%v(1)%s = "a"

	call fns%insert("0f32_sca", f32_sca_fn, id_index)

	!********

	f32_arr_fn%type%type = array_type
	allocate(f32_arr_fn%type%array)
	f32_arr_fn%type%array%type = f32_type
	f32_arr_fn%type%array%rank = -1

	allocate(f32_arr_fn%params(1))
	allocate(f32_arr_fn%param_names%v(1))

	f32_arr_fn%params(1)%type = any_type

	f32_arr_fn%param_names%v(1)%s = "a"

	call fns%insert("0f32_arr", f32_arr_fn, id_index)

	!********

	f64_sca_fn%type%type = f64_type
	allocate(f64_sca_fn%params(1))
	allocate(f64_sca_fn%param_names%v(1))

	f64_sca_fn%params(1)%type = any_type

	f64_sca_fn%param_names%v(1)%s = "a"

	call fns%insert("0f64_sca", f64_sca_fn, id_index)

	!********

	f64_arr_fn%type%type = array_type
	allocate(f64_arr_fn%type%array)
	f64_arr_fn%type%array%type = f64_type
	f64_arr_fn%type%array%rank = -1

	allocate(f64_arr_fn%params(1))
	allocate(f64_arr_fn%param_names%v(1))

	f64_arr_fn%params(1)%type = any_type

	f64_arr_fn%param_names%v(1)%s = "a"

	call fns%insert("0f64_arr", f64_arr_fn, id_index)

	!********

	open_fn%type%type = file_type
	allocate(open_fn%params(2))
	allocate(open_fn%param_names%v(2))

	open_fn%params(1)%type = str_type
	open_fn%param_names%v(1)%s = "filename"

	open_fn%params(2)%type = str_type
	open_fn%param_names%v(2)%s = "mode"

	call fns%insert("open", open_fn, id_index)

	!********

	readln_fn%type%type = str_type
	allocate(readln_fn%params(0))
	allocate(readln_fn%param_names%v(0))

	! With no arg, readln() reads a line from stdin.  With a file_handle arg,
	! it reads a line from that file, same as before
	readln_fn%variadic_min  = 0
	readln_fn%variadic_max  = 1
	readln_fn%variadic_type = file_type
	readln_fn%variadic_name = "file_handle"

	call fns%insert("readln", readln_fn, id_index)

	!********

	writeln_fn%type%type = void_type
	allocate(writeln_fn%params(1))
	allocate(writeln_fn%param_names%v(1))
	writeln_fn%params(1)%type = file_type
	writeln_fn%param_names%v(1)%s = "file_handle"

	writeln_fn%variadic_min  = 0
	!writeln_fn%variadic_min = 1
	writeln_fn%variadic_type = any_type
	writeln_fn%variadic_name = "value"

	call fns%insert("writeln", writeln_fn, id_index)

	!********

	! std::write() is writeln() without the trailing newline
	write_fn%type%type = void_type
	allocate(write_fn%params(1))
	allocate(write_fn%param_names%v(1))
	write_fn%params(1)%type = file_type
	write_fn%param_names%v(1)%s = "file_handle"

	write_fn%variadic_min  = 0
	write_fn%variadic_type = any_type
	write_fn%variadic_name = "value"

	call fns%insert("std::write", write_fn, id_index)

	!********

	! std::printf(fmt, values...) is std::print(std::format(fmt, values...)), and
	! std::writef(f, fmt, values...) is std::write(f, std::format(fmt, values...)).
	! The parser rewrites them into those calls, after checking the format string
	! like format() does
	printf_fn%type%type = void_type
	allocate(printf_fn%params(1))
	allocate(printf_fn%param_names%v(1))
	printf_fn%params(1)%type = str_type
	printf_fn%param_names%v(1)%s = "fmt"

	printf_fn%variadic_min  = 0
	printf_fn%variadic_type = any_type
	printf_fn%variadic_name = "value"

	call fns%insert("std::printf", printf_fn, id_index)

	writef_fn%type%type = void_type
	allocate(writef_fn%params(2))
	allocate(writef_fn%param_names%v(2))
	writef_fn%params(1)%type = file_type
	writef_fn%param_names%v(1)%s = "file_handle"
	writef_fn%params(2)%type = str_type
	writef_fn%param_names%v(2)%s = "fmt"

	writef_fn%variadic_min  = 0
	writef_fn%variadic_type = any_type
	writef_fn%variadic_name = "value"

	call fns%insert("std::writef", writef_fn, id_index)

	!********

	! std::read_<type>(file_handle) reads one value from a file, and
	! std::read_<type>(file_handle, n) reads an array of n values.  A text file
	! has whitespace-separated values, possibly across lines.  A binary file has
	! the raw bytes of the values.  Like std::solve(), the std::-only name is a
	! stub that diagnoses an unqualified call, and resolve_overload() picks the
	! mangled overload
	do k = 1, 4
		select case (k)
		case (1)
			elem_type = i32_type
			type_name_ = "i32"
		case (2)
			elem_type = i64_type
			type_name_ = "i64"
		case (3)
			elem_type = f32_type
			type_name_ = "f32"
		case default
			elem_type = f64_type
			type_name_ = "f64"
		end select

		read_fns(3*k - 2) = new_read_fn(elem_type, .false.)
		call fns%insert("std::read_"//type_name_, read_fns(3*k - 2), id_index)

		read_fns(3*k - 1) = new_read_fn(elem_type, .false.)
		call fns%insert("0read_"//type_name_//"_sca", read_fns(3*k - 1), id_index)

		read_fns(3*k) = new_read_fn(elem_type, .true.)
		call fns%insert("0read_"//type_name_//"_arr", read_fns(3*k), id_index)
	end do

	!********

	eof_fn%type%type = bool_type
	allocate(eof_fn%params(0))
	allocate(eof_fn%param_names%v(0))

	! With no arg, eof() checks the stdin eof flag.  With a file_handle arg,
	! it checks that file's eof flag, same as before
	eof_fn%variadic_min  = 0
	eof_fn%variadic_max  = 1
	eof_fn%variadic_type = file_type
	eof_fn%variadic_name = "file_handle"

	call fns%insert("eof", eof_fn, id_index)

	!********

	close_fn%type%type = void_type
	allocate(close_fn%params(1))
	allocate(close_fn%param_names%v(1))
	close_fn%params(1)%type = file_type
	close_fn%param_names%v(1)%s = "file_handle"

	call fns%insert("close", close_fn, id_index)

	!********

	exit_fn%type%type = void_type
	allocate(exit_fn%params(1))
	allocate(exit_fn%param_names%v(1))
	exit_fn%params(1)%type = i32_type
	exit_fn%param_names%v(1)%s = "exit_status"

	call fns%insert("exit", exit_fn, id_index)

	!********

	! std::getenv(name) returns the value of environment variable `name`.  It
	! is a runtime error if `name` is not set; guard with std::hasenv() first.
	! This is an std-only function: it must be called as std::getenv(name)
	getenv_fn%type%type = str_type
	allocate(getenv_fn%params(1))
	allocate(getenv_fn%param_names%v(1))
	getenv_fn%params(1)%type = str_type
	getenv_fn%param_names%v(1)%s = "name"

	call fns%insert("std::getenv", getenv_fn, id_index)

	!********

	! std::hasenv(name) returns whether environment variable `name` is set.
	! This is an std-only function: it must be called as std::hasenv(name)
	hasenv_fn%type%type = bool_type
	allocate(hasenv_fn%params(1))
	allocate(hasenv_fn%param_names%v(1))
	hasenv_fn%params(1)%type = str_type
	hasenv_fn%param_names%v(1)%s = "name"

	call fns%insert("std::hasenv", hasenv_fn, id_index)

	!********

	! std::system(cmd) runs the command line `cmd` through the shell and returns
	! its exit status, or -1 if it can't be started.  Quoting is up to the
	! caller.  This is an std-only function: it must be called as std::system(cmd)
	system_fn%type%type = i32_type
	allocate(system_fn%params(1))
	allocate(system_fn%param_names%v(1))
	system_fn%params(1)%type = str_type
	system_fn%param_names%v(1)%s = "cmd"

	call fns%insert("std::system", system_fn, id_index)

	!********

	! std::exists(path) returns whether a file exists at `path`.  Relative
	! paths are resolved the same way open() resolves them (against the
	! script dir under --cd).  Note that a `true` result is not a guarantee
	! that a subsequent open() will succeed -- use std::try_open() if you
	! need to recover from that.  This is an std-only function
	exists_fn%type%type = bool_type
	allocate(exists_fn%params(1))
	allocate(exists_fn%param_names%v(1))
	exists_fn%params(1)%type = str_type
	exists_fn%param_names%v(1)%s = "path"

	call fns%insert("std::exists", exists_fn, id_index)

	!********

	! std::read_file(path) returns the whole contents of a file as a str, byte for
	! byte, so unlike readln() it keeps line feeds, including a missing one at the
	! end.  Relative paths are resolved the same way open() resolves them.  It is
	! a runtime error if the file can't be read, like open().  This is an std-only
	! function
	read_file_fn%type%type = str_type
	allocate(read_file_fn%params(1))
	allocate(read_file_fn%param_names%v(1))
	read_file_fn%params(1)%type = str_type
	read_file_fn%param_names%v(1)%s = "path"

	call fns%insert("std::read_file", read_file_fn, id_index)

	!********

	! std::variant_of(e) is the name of the variant of an enum value, without
	! the name of the enum, which str() has, e.g. "Clubs" for `Suit.Clubs`.  The
	! parser checks that the arg is a scalar enum.  This is an std-only function
	variant_of_fn%type%type = str_type
	allocate(variant_of_fn%params(1))
	allocate(variant_of_fn%param_names%v(1))
	variant_of_fn%params(1)%type = any_type
	variant_of_fn%param_names%v(1)%s = "value"

	call fns%insert("std::variant_of", variant_of_fn, id_index)

	!********

	! std::type_of(x) is the name of the type of x, e.g. "[f64; :, :]", and
	! std::name_of(x) is the name of a variable, member, fn, struct, or enum, e.g.
	! "x".  Both are known at parse time, so the parser replaces the call with a
	! str literal (see fold_type_name_of() in parse_fn.f90), and the arg is never
	! evaluated.  These are std-only functions
	type_of_fn%type%type = str_type
	allocate(type_of_fn%params(1))
	allocate(type_of_fn%param_names%v(1))
	type_of_fn%params(1)%type = any_type
	type_of_fn%param_names%v(1)%s = "value"

	call fns%insert("std::type_of", type_of_fn, id_index)

	name_of_fn%type%type = str_type
	allocate(name_of_fn%params(1))
	allocate(name_of_fn%param_names%v(1))
	name_of_fn%params(1)%type = any_type
	name_of_fn%param_names%v(1)%s = "name"

	call fns%insert("std::name_of", name_of_fn, id_index)

	! std::debug(x, ...) prints each arg on its own line as `x: i32 = 42`, with
	! the source text of the arg and its type.  The parser rewrites the call as
	! a println() (see desugar_debug() in parse_fn.f90).  This is an std-only
	! function
	debug_fn%type%type = void_type
	allocate(debug_fn%params(0))
	allocate(debug_fn%param_names%v(0))
	debug_fn%variadic_min  = 1
	debug_fn%variadic_type = any_type
	debug_fn%variadic_name = "value"

	call fns%insert("std::debug", debug_fn, id_index)

	!********

	! std::try_open(filename, mode) is a non-throwing open().  On failure it
	! returns a closed handle instead of a runtime error; check f.is_open
	! before using it.  A malformed `mode` is still a runtime error (R6/R7).
	! This is an std-only function
	try_open_fn%type%type = file_type
	allocate(try_open_fn%params(2))
	allocate(try_open_fn%param_names%v(2))
	try_open_fn%params(1)%type = str_type
	try_open_fn%param_names%v(1)%s = "filename"
	try_open_fn%params(2)%type = str_type
	try_open_fn%param_names%v(2)%s = "mode"

	call fns%insert("std::try_open", try_open_fn, id_index)

	!********

	! std::print_trace([label]) prints a stack trace of the current call
	! chain to stdout on demand, without halting execution -- e.g. for
	! logging deep inside a call chain you don't want to actually crash.
	! Same frame format as the trace runtime (R*) errors append
	! automatically (append_rt_trace(), vm_exec.f90), minus the source-line
	! snippet, since there's no faulting token to point at here.  The
	! optional str arg is a label appended to the "Stack trace:" header line
	! (JS console.trace(label)-style debug checkpoint).  This is an
	! std-only function.  Handled inline in OP_CALL_INTR (vm_exec.f90), not
	! vm_call_intr() (vm_intr.f90), since it needs the VM's call-frame stack
	print_trace_fn%type%type = void_type
	allocate(print_trace_fn%params(0))
	allocate(print_trace_fn%param_names%v(0))

	print_trace_fn%variadic_min  = 0
	print_trace_fn%variadic_max  = 1
	print_trace_fn%variadic_type = str_type
	print_trace_fn%variadic_name = "label"

	call fns%insert("std::print_trace", print_trace_fn, id_index)

	!********

	! std::stack_trace([skip]) returns the same text std::print_trace()
	! prints, as a str, so it can be logged to a file/std::ERR or otherwise
	! inspected instead of going straight to stdout.  The optional i32 arg
	! drops the `skip` innermost frames (V8 Error.captureStackTrace-style),
	! so a user logging helper that wraps this call can omit its own frame.
	! This is an std-only function
	stack_trace_fn%type%type = str_type
	allocate(stack_trace_fn%params(0))
	allocate(stack_trace_fn%param_names%v(0))

	stack_trace_fn%variadic_min  = 0
	stack_trace_fn%variadic_max  = 1
	stack_trace_fn%variadic_type = i32_type
	stack_trace_fn%variadic_name = "skip"

	call fns%insert("std::stack_trace", stack_trace_fn, id_index)

	!********

	! std::caller([depth]) returns the single "<fn> (file:line)" label
	! `depth` frames up the call chain, with no "  at " prefix (Ruby
	! caller()/Go runtime.Caller(skip)-style) -- depth 0 is the current fn
	! (where std::caller() itself was called from), and the default, 1, is
	! the fn that called *that* fn.  Out of range (including a chain
	! shorter than depth) returns "".  This is an std-only function.
	! Handled inline in OP_CALL_INTR (vm_exec.f90), like std::print_trace()/
	! std::stack_trace() above, for the same call-frame-stack reason
	caller_fn%type%type = str_type
	allocate(caller_fn%params(0))
	allocate(caller_fn%param_names%v(0))

	caller_fn%variadic_min  = 0
	caller_fn%variadic_max  = 1
	caller_fn%variadic_type = i32_type
	caller_fn%variadic_name = "depth"

	call fns%insert("std::caller", caller_fn, id_index)

	!********

	! Return array of all functions declared in this module
	fn_array = &
		[ &
			println_fn, str_fn, len_fn, repeat_i32_fn, repeat_i64_fn, args_fn, &
			parse_i32_fn, parse_i64_fn, parse_f32_fn, parse_f64_fn, parse_bool_fn, &
			char_fn, i32_sca_fn, i32_arr_fn, i64_sca_fn, i64_arr_fn, &
			f32_sca_fn, f32_arr_fn, f64_sca_fn, f64_arr_fn, &
			open_fn, readln_fn, writeln_fn, eof_fn, close_fn, exit_fn, &
			getenv_fn, hasenv_fn, system_fn, exists_fn, read_file_fn, variant_of_fn, &
			type_of_fn, name_of_fn, debug_fn, try_open_fn, &
			print_trace_fn, stack_trace_fn, caller_fn, print_fn, write_fn, format_fn, printf_fn, writef_fn, read_fns &
		]

end subroutine declare_io_fns

!===============================================================================

function new_read_fn(elem_type, is_arr) result(fn)

	! The signature of std::read_<type>() for one element type:
	!
	!     read_<t>(file_handle: file):          t
	!     read_<t>(file_handle: file, n: i32):  [t; :]

	integer, intent(in) :: elem_type
	logical, intent(in) :: is_arr

	type(fn_t) :: fn

	!********

	if (is_arr) then
		fn%type%type = array_type
		allocate(fn%type%array)
		fn%type%array%type = elem_type
		fn%type%array%rank = 1

		allocate(fn%params(2))
		allocate(fn%param_names%v(2))
		fn%params(2)%type = i32_type
		fn%param_names%v(2)%s = "n"
	else
		fn%type%type = elem_type

		allocate(fn%params(1))
		allocate(fn%param_names%v(1))
	end if

	fn%params(1)%type = file_type
	fn%param_names%v(1)%s = "file_handle"

end function new_read_fn

!===============================================================================

function new_parse_fn(ret_type) result(fn)

	! The signature of parse_<type>() for one result type:
	!
	!     parse_<t>(str: str):                t
	!     parse_<t>(str: str, ok: &bool):     t
	!
	! With no `ok`, bad text is a runtime error.  With one, it sets `ok` to
	! whether the text parsed, and the result is 0 if it didn't.  `ok` is the only
	! variadic param, set up the same way as the `info` of lu_factor(), and is
	! by-ref, see fn_t%ref_params

	integer, intent(in) :: ret_type

	type(fn_t) :: fn

	!********

	fn%type%type = ret_type

	allocate(fn%params(1))
	allocate(fn%param_names%v(1))
	fn%params(1)%type = str_type
	fn%param_names%v(1)%s = "str"

	fn%variadic_min  = 0
	fn%variadic_max  = 1
	fn%variadic_type = bool_type
	fn%variadic_name = "ok"

	fn%ref_params       = [.false., .true.]
	fn%const_ref_params = [.false., .false.]

end function new_parse_fn

!===============================================================================

end module syntran__intr_fns_io_m

!===============================================================================

