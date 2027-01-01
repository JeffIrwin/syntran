
module test_m

	use syntran__test_core_m
	use syntran__compiler_m, only: bounds_check

	implicit none

	! Test-group filters, set from --only/--skip by `program test` below and
	! read by run_group().  Unallocated means "no filter"
	character(len = :), allocatable :: test_only, test_skip

	! Set by --native.  Then eval() and the like compile their programs with LLVM
	! and run them in this process, rather than on the VM, and run_group() skips
	! the groups which can't mean anything that way
	logical :: test_native = .false.

	! Anchor for symbolizing -fbacktrace output, printed by --anchor.  The exe
	! is relocated by ASLR on every run, so the raw addresses gfortran prints
	! on a crash mean nothing on their own.  This is an ordinary saved symbol;
	! the whole image relocates by one delta, so
	!
	!     link_time_addr_of_crash = crash_addr - loc(aslr_anchor) + L
	!
	! where L is this variable's link-time address from `nm test.exe`.  Feed
	! that to addr2line.  See utils/symbolize-backtrace.sh
	integer, save :: aslr_anchor = 0

contains

!===============================================================================

logical function native_mode_skips(name)

	! Groups which don't test the language, or which can't mean anything with
	! --native.  The rest is what the native backend has to do the same as the VM

	character(len = *), intent(in) :: name

	native_mode_skips = &
		index(name, 'native') == 1 .or.   & ! they test the backend on its own
		index(name, 'transpile') == 1 .or. & ! the other backend
		index(name, 'repl') == 1 .or.      & ! the REPL is the VM's alone
		index(name, 'eval_api') == 1 .or.  & ! it reads the VM's value_t
		name == 'args'                       ! script arguments are the VM's too

end function native_mode_skips

!===============================================================================

logical function run_group(name)

	! Should the test group `name` run?  Every call in unit_tests() is guarded
	! by this.  --only and --skip both match a substring of the group name (the
	! part after `unit_test_`), so `--only repl` selects repl_fns and
	! repl_structs both.
	!
	! This exists to make flaky-failure hunts cheap: a crash that only shows up
	! in one group once every few hundred full-suite runs can be isolated with
	!
	!     test.exe --only repl_fns --repeat 5000
	!
	! or excluded, to see whether it disappears or just relocates, with
	!
	!     test.exe --skip repl_fns

	character(len = *), intent(in) :: name

	run_group = .true.
	if (allocated(test_only)) run_group = index(name, test_only) > 0
	if (.not. run_group) return
	if (allocated(test_skip)) run_group = index(name, test_skip) == 0
	if (.not. run_group) return
	if (test_native) run_group = .not. native_mode_skips(name)

end function run_group

!===============================================================================

! Shared helpers for unit_test_error_codes(), unit_test_error_locations(), and
! unit_test_dir_unreadable_errors(), all of which check diagnostics emitted
! for bad syntran programs against expected error codes and/or locations

function get_diags(str_, src_file) result(diag_)
	character(len = *), intent(in) :: str_
	character(len = *), intent(in), optional :: src_file

	type(string_vector_t) :: diag_
	character(len = :), allocatable :: res_
	if (present(src_file)) then
		res_ = eval(str_, .true., src_file = src_file, diags = diag_)
	else
		res_ = eval(str_, .true., diags = diag_)
	end if
end function get_diags

!===============================================================================

function get_diags_file(filename) result(diag_)
	character(len = *), intent(in) :: filename
	type(string_vector_t) :: diag_
	character(len = :), allocatable :: res_
	res_ = interpret_file(filename, quiet = .true., diags = diag_)
end function get_diags_file

!===============================================================================

function transpile_src(str_, print_result, trim_result, shake_fns) result(src)

	! The Fortran source that a syntran string transpiles to, as one string with
	! a line_feed after each line.  Empty if there were diagnostics

	character(len = *), intent(in) :: str_
	logical, intent(in), optional :: print_result, trim_result, shake_fns
	character(len = :), allocatable :: src

	character(len = :), allocatable :: res_
	integer :: i
	type(string_vector_t) :: diag_
	type(transpile_t) :: t

	if (present(print_result)) t%print_result = print_result
	if (present(trim_result )) t%trim_result  = trim_result
	if (present(shake_fns)) then
		t%shake_fns = shake_fns
	end if

	res_ = eval(str_, .true., diags = diag_, transpile = t)

	src = ''
	if (diag_%len_ > 0) return
	do i = 1, t%src%len_
		src = src//t%src%v(i)%s//line_feed
	end do

end function transpile_src

!===============================================================================

function transpile_is_empty(str_) result(empty)

	! Does transpiling a program generate nothing?  A fn rather than `len()` of
	! transpile_src() in the list of tests, which Intel Fortran takes for a
	! constant expression

	character(len = *), intent(in) :: str_
	logical :: empty

	empty = len(transpile_src(str_)) == 0

end function transpile_is_empty

!===============================================================================

function get_diags_transpile(str_) result(diag_)
	! Diagnostics from transpiling a string, which for a valid program are
	! only constructs that aren't supported yet
	character(len = *), intent(in) :: str_
	type(string_vector_t) :: diag_
	character(len = :), allocatable :: res_
	type(transpile_t) :: t
	res_ = eval(str_, .true., diags = diag_, transpile = t)
end function get_diags_transpile

!===============================================================================

function get_diags_transpile_file(filename) result(diag_)
	character(len = *), intent(in) :: filename
	type(string_vector_t) :: diag_
	character(len = :), allocatable :: res_
	type(transpile_t) :: t
	res_ = interpret_file(filename, quiet = .true., diags = diag_, transpile = t)
end function get_diags_transpile_file

!===============================================================================

function get_diags_native(str_) result(diag_)
	! Diagnostics from compiling a string natively, which for a valid program
	! are only constructs that aren't supported yet.  Without LLVM, the only
	! diagnostic is that.  A program with none is written to a scratch file
	character(len = *), intent(in) :: str_
	type(string_vector_t) :: diag_
	character(len = :), allocatable :: res_
	type(native_t) :: n
	n%out = 'build/native-unit-test.ll'
	res_ = eval(str_, .true., diags = diag_, native = n)
end function get_diags_native

!===============================================================================

function native_ndiags(str_) result(n)
	! How many diagnostics compiling a string natively gives
	character(len = *), intent(in) :: str_
	integer :: n
	type(string_vector_t) :: d
	d = get_diags_native(str_)
	n = d%len_
end function native_ndiags

!===============================================================================

function get_diags_native_file(filename) result(diag_)
	character(len = *), intent(in) :: filename
	type(string_vector_t) :: diag_
	character(len = :), allocatable :: res_
	type(native_t) :: n
	n%out = 'build/native-unit-test.ll'
	res_ = interpret_file(filename, quiet = .true., diags = diag_, native = n)
end function get_diags_native_file

!===============================================================================

function native_file_ok(filename) result(ok)
	! Does a file compile natively without any diagnostics?
	character(len = *), intent(in) :: filename
	logical :: ok
	type(string_vector_t) :: d
	d = get_diags_native_file(filename)
	ok = d%len_ == 0
end function native_file_ok

!===============================================================================

function native_ir(str_, bounds_check_) result(ir)

	! The LLVM IR that a program is compiled to, as one string.  Empty if it
	! didn't compile.  Subscripts are checked if `bounds_check_`, which is off by
	! default, like the CLI

	character(len = *), intent(in) :: str_
	logical, intent(in), optional :: bounds_check_
	character(len = :), allocatable :: ir

	character(len = *), parameter :: filename = 'build/native-unit-ir.ll'

	character(len = 1024) :: line
	integer :: ios, u
	type(string_vector_t) :: diag_

	ir = ''
	diag_ = get_diags_native_to(str_, filename, bounds_check_)
	if (diag_%len_ > 0) return

	open(newunit = u, file = filename, status = 'old', action = 'read', iostat = ios)
	if (ios /= 0) return
	do
		read(u, '(a)', iostat = ios) line
		if (ios /= 0) exit
		ir = ir//trim(line)//line_feed
	end do
	close(u, status = 'delete')

end function native_ir

!===============================================================================

function native_ir_is_empty(str_) result(empty)

	! Does compiling a program natively generate nothing?  A fn rather than
	! `len()` of native_ir() in the list of tests, which Intel Fortran takes for
	! a constant expression

	character(len = *), intent(in) :: str_
	logical :: empty

	empty = len(native_ir(str_)) == 0

end function native_ir_is_empty

!===============================================================================

function get_diags_native_to(str_, filename, bounds_check_) result(diag_)
	character(len = *), intent(in) :: str_, filename
	logical, intent(in), optional :: bounds_check_
	type(string_vector_t) :: diag_
	character(len = :), allocatable :: res_
	type(native_t) :: n
	n%out = filename
	if (present(bounds_check_)) n%bounds_check = bounds_check_
	res_ = eval(str_, .true., diags = diag_, native = n)
end function get_diags_native_to

!===============================================================================

function transpiles_ok(filename) result(ok)
	! Does a file transpile without any diagnostics?
	character(len = *), intent(in) :: filename
	logical :: ok
	type(string_vector_t) :: diag_
	diag_ = get_diags_transpile_file(filename)
	ok = diag_%len_ == 0
end function transpiles_ok

!===============================================================================

function diag_has_code(diag_, code) result(found)
	type(string_vector_t), intent(in) :: diag_
	character(len = *), intent(in) :: code
	logical :: found
	integer :: k
	found = .false.
	do k = 1, diag_%len_
		if (index(diag_%v(k)%s, '['//code//']') > 0) found = .true.
	end do
end function diag_has_code

!===============================================================================

function diag_has_text(diag_, text) result(found)
	! Like diag_has_code(), but checks for an arbitrary substring anywhere in
	! some diagnostic (e.g. a "help: ..." line), not just the error code
	type(string_vector_t), intent(in) :: diag_
	character(len = *), intent(in) :: text
	logical :: found
	integer :: k
	found = .false.
	do k = 1, diag_%len_
		if (index(diag_%v(k)%s, text) > 0) found = .true.
	end do
end function diag_has_text

!===============================================================================

function diag_suggests(diag_, suggest) result(found)

	! Like diag_has_text(), but for the "did you mean `<suggest>`?" spellcheck
	! help line specifically.  Per err_undeclare_var()/err_undeclare_fn()/
	! err_bad_type()/err_bad_member_name*() in errors.f90, the suggested name
	! itself is color-highlighted (ANSI codes sit between it and the
	! surrounding backticks), so a plain diag_has_text() for the whole phrase
	! would never match -- reconstruct the exact colored substring instead,
	! mirroring how diag_loc_ok() reconstructs the colored caret run

	type(string_vector_t), intent(in) :: diag_
	character(len = *), intent(in) :: suggest
	logical :: found

	character(len = :), allocatable :: expect
	integer :: k

	expect = 'did you mean `'//fg_bright_green//suggest//color_reset//'`?'

	found = .false.
	do k = 1, diag_%len_
		if (index(diag_%v(k)%s, expect) > 0) found = .true.
	end do

end function diag_suggests

!===============================================================================

function diag_count_code(diag_, code) result(count_)
	! Like diag_has_code(), but returns how many diagnostics carry [code].
	! Used to catch duplicate-diagnostic regressions that diag_has_code()
	! can't see (it only checks presence, not count)
	type(string_vector_t), intent(in) :: diag_
	character(len = *), intent(in) :: code
	integer :: count_
	integer :: k
	count_ = 0
	do k = 1, diag_%len_
		if (index(diag_%v(k)%s, '['//code//']') > 0) count_ = count_ + 1
	end do
end function diag_count_code

!===============================================================================

function diag_loc_ok(diag_, code, src_file, line, col, ncaret) result(ok)

	! Check that some diagnostic in diag_ carries [code], reports
	! src_file:line:col, and underlines exactly ncaret characters starting
	! at column col.  Per underline() in errors.f90, the caret line's
	! gutter is always exactly "| " followed by (col - 1) spaces and then
	! the bright-red carets, so reconstructing that substring pins down
	! both the position and the exact length of the "^^^" span (the
	! trailing index() check rules out a longer caret run)

	type(string_vector_t), intent(in) :: diag_
	character(len = *), intent(in) :: code, src_file
	integer, intent(in) :: line, col, ncaret
	logical :: ok

	character(len = :), allocatable :: s, loc, carets
	integer :: k

	loc    = src_file//':'//str(line)//':'//str(col)
	carets = '| '//repeat(' ', col - 1)//fg_bright_red//repeat('^', ncaret)

	ok = .false.
	do k = 1, diag_%len_
		s = diag_%v(k)%s
		if (index(s, '['//code//']') > 0 .and. &
		    index(s, loc) > 0 .and. &
		    index(s, carets) > 0 .and. &
		    index(s, carets//'^') == 0) ok = .true.
	end do

end function diag_loc_ok

!===============================================================================

! Helper for unit_test_runtime_errors().  Unlike compile-time E* diags, a
! runtime (R*) diagnostic has no caret/underline (err_rt() has no token span
! to underline), so diag_loc_ok() doesn't apply here -- but it does now carry
! a stack trace with its own "--> file:line:col" + source-line snippet (plus
! "at fn (file:line)" per call frame), appended by append_rt_trace()
! (vm_exec.f90) after rt_throw() halts evaluation; see unit_test_runtime_traces()
! for coverage of that part specifically. This helper itself just checks that
! a reproduction file raises [code].  Each repro lives under
! src/tests/test-src/errors/ (also linked as an example from doc/errors.md),
! mirroring how get_diags_file()/diag_loc_ok() work for compile-time E* errors.
!
! The "_both_" in the name is a holdover from when this also checked the AST
! walker; only the VM remains, but the name was left alone to avoid touching
! its ~25 call sites below

function rt_code_both_file(filename, code) result(both)
	character(len = *), intent(in) :: filename, code
	logical :: both
	both = diag_has_code(get_diags_file(filename), code)
end function rt_code_both_file

!===============================================================================

! Helper for unit_test_runtime_traces().  Checks that some single diagnostic
! entry in diag_ contains text1 followed later by text2 -- used to confirm
! stack-trace frames print innermost-first (e.g. "at inner" before
! "at outer" before "at <main>")
function diag_text_order_ok(diag_, text1, text2) result(ok)
	type(string_vector_t), intent(in) :: diag_
	character(len = *), intent(in) :: text1, text2
	logical :: ok
	integer :: k, i1, i2
	ok = .false.
	do k = 1, diag_%len_
		i1 = index(diag_%v(k)%s, text1)
		i2 = index(diag_%v(k)%s, text2)
		if (i1 > 0 .and. i2 > i1) ok = .true.
	end do
end function diag_text_order_ok

!===============================================================================

subroutine unit_test_levenshtein(npass, nfail)

	! Test the Levenshtein edit-distance utility used for "did you mean?"
	! spellcheck suggestions on undefined variable/function errors.

	integer, intent(inout) :: npass, nfail

	logical, parameter :: quiet = .true.

	call unit_test_coda( [ &
		levenshtein("kitten"  , "sitting") == 3, &
		levenshtein("abc"     , "abc"    ) == 0, &
		levenshtein(""        , "abc"    ) == 3, &
		levenshtein("abc"     , ""       ) == 3, &
		levenshtein(""        , ""       ) == 0, &
		levenshtein("println" , "prntln" ) == 1, &
		levenshtein("xvalue"  , "xvaluw" ) == 1, &
		levenshtein("a"       , "b"      ) == 1  &
		], "Levenshtein distance", npass, nfail)

end subroutine unit_test_levenshtein

!===============================================================================

subroutine unit_test_synup(npass, nfail)

	! The pure parts of the toolchain manager, src/synup.f90.  The downloads,
	! links, and updates are covered by utils/test-synup.sh, which needs a
	! shell and curl

	use syntran__synup_m

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: file = 'synup-test.tmp'

	character(len = 64) :: h_empty, h_abc, h_two, h_missing
	character(len = :), allocatable :: sums

	integer :: iu, v(3), v1(3), v2(3)

	logical :: ok_empty, ok_abc, ok_two, ok_missing, ok1, ok2
	logical, parameter :: quiet = .true.

	type(string_vector_t) :: names, tags, none

	! FIPS 180-4 examples.  The second needs two blocks of padding
	open(newunit = iu, file = file, status = 'replace', access = 'stream', &
		form = 'unformatted')
	close(iu)
	ok_empty = sha256_of(file, h_empty)

	open(newunit = iu, file = file, status = 'replace', access = 'stream', &
		form = 'unformatted')
	write(iu) 'abc'
	close(iu)
	ok_abc = sha256_of(file, h_abc)

	open(newunit = iu, file = file, status = 'replace', access = 'stream', &
		form = 'unformatted')
	write(iu) 'abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq'
	close(iu)
	ok_two = sha256_of(file, h_two)

	open(newunit = iu, file = file, status = 'old')
	close(iu, status = 'delete')
	ok_missing = sha256_of(file, h_missing)

	call unit_test_coda([ &
		ok_empty, &
		h_empty == 'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855', &
		ok_abc, &
		h_abc == 'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad', &
		ok_two, &
		h_two == '248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1', &
		.not. ok_missing &
		], "synup sha256", npass, nfail)

	! sha256sum's format, with a binary-mode `*` and CRLF line ends
	sums = repeat('A', 64)//'  a.zip'//line_feed// &
		repeat('b', 64)//' *b.zip'//carriage_return//line_feed// &
		'not a line'//line_feed// &
		repeat('c', 64)//'  c.zip'
	call unit_test_coda([ &
		sums_hash(sums, 'a.zip') == repeat('a', 64), &
		sums_hash(sums, 'b.zip') == repeat('b', 64), &
		sums_hash(sums, 'c.zip') == repeat('c', 64), &
		sums_hash(sums, 'd.zip') == '', &
		sums_hash(sums, '.zip') == '', &
		sums_hash('', 'a.zip') == '' &
		], "synup SHA256SUMS", npass, nfail)

	! Not in the array below, because the order that it evaluates the calls in
	! (which set v) isn't defined
	ok1 = ver_parse('1.7.0', v1)
	ok2 = ver_parse('10.20.30', v2)

	call unit_test_coda([ &
		ok1, &
		all(v1 == [1, 7, 0]), &
		ok2, &
		all(v2 == [10, 20, 30]), &
		.not. ver_parse('1.7', v), &
		.not. ver_parse('1.7.0.1', v), &
		.not. ver_parse('1..0', v), &
		.not. ver_parse('1.7.x', v), &
		.not. ver_parse('dev', v), &
		.not. ver_parse('', v), &
		ver_cmp('1.7.0', '1.7.0') == 0, &
		ver_cmp('1.7.1', '1.7.0') == 1, &
		ver_cmp('1.7.0', '1.7.1') == -1, &
		ver_cmp('1.10.0', '1.9.0') == 1, &
		ver_cmp('9.9.10', '9.9.9') == 1, &
		ver_cmp('dev', '0.0.1') == -1, &
		ver_cmp('0.0.1', 'dev') == 1 &
		], "synup versions", npass, nfail)

	names = new_string_vector()
	call names%push('dev')
	call names%push('1.6.0')
	call names%push('1.10.0')
	call names%push('1.7.0')

	call unit_test_coda([ &
		newest_of(names) == '1.10.0', &
		newest_of(new_string_vector()) == '', &
		parse_version(' syntran 1.7.0'//line_feed) == '1.7.0', &
		parse_version(esc//'[95msyntran 10.0.1'//esc//'[0m') == '10.0.1', &
		parse_version('synup 1.7.0') == '', &
		parse_version('syntran dev') == '', &
		parse_version('') == '' &
		], "synup newest version", npass, nfail)

	tags = tag_names('[{"url": "u", "tag_name": "dev-latest", "name": "d"},' &
		//'{"tag_name":"1.7.0"},{"tag_name" : "1.6.0"}]')
	none = tag_names('[]')

	call unit_test_coda([ &
		tags%len_ == 3, &
		tags%v(1)%s == 'dev-latest', &
		tags%v(2)%s == '1.7.0', &
		tags%v(3)%s == '1.6.0', &
		none%len_ == 0 &
		], "synup release tags", npass, nfail)

end subroutine unit_test_synup

!===============================================================================

subroutine unit_test_overload_display_name(npass, nfail)

	! Test the overload_display_name() helper that de-mangles internal
	! "0"-prefixed overloaded intrinsic keys into user-facing names for the
	! "did you mean?" spellcheck suggestion.

	integer, intent(inout) :: npass, nfail

	logical, parameter :: quiet = .true.

	call unit_test_coda( [ &
		overload_display_name("0tan_f32"    ) == "tan"    , &
		overload_display_name("0abs_f64_arr") == "abs"    , &
		overload_display_name("0i32_sca"    ) == "i32"    , &
		overload_display_name("0i32_arr"    ) == "i32"    , &
		overload_display_name("0minval_i32" ) == "minval" , &
		overload_display_name("0log2_f32"   ) == "log2"   , &
		overload_display_name("0dot_f64"    ) == "dot"    , &
		overload_display_name("0norm2_f32"  ) == "norm2"  , &
		overload_display_name("println"     ) == "println", &
		overload_display_name("my_fn"       ) == "my_fn"   &
		], "overload_display_name", npass, nfail)

end subroutine unit_test_overload_display_name

!===============================================================================

subroutine unit_test_unqualified_name(npass, nfail)

	! Test the unqualified_name() helper that strips a module "::" prefix off
	! a qualified name, used to rank "did you mean?" spellcheck suggestions by
	! their unqualified form first and their qualified form as a tie-breaker.

	integer, intent(inout) :: npass, nfail

	logical, parameter :: quiet = .true.

	call unit_test_coda( [ &
		unqualified_name("poople::read_dict") == "read_dict", &
		unqualified_name("math::vectors::fn") == "fn"       , &
		unqualified_name("plain"             ) == "plain"    , &
		unqualified_name(""                  ) == ""          &
		], "unqualified_name", npass, nfail)

end subroutine unit_test_unqualified_name

!===============================================================================

subroutine unit_test_bbcode_escape(npass, nfail)

	! Test the bbcode_escape() helper that escapes chars special to isocline's
	! bbcode prompt markup ('\' and '['; a lone ']' is not special -- see the
	! comment in bbcode_escape() itself), so REPL prompts like the
	! missing-semicolon hint "[Hint `;`]> " render literally instead of being
	! parsed (and silently dropped) as an unrecognized bbcode tag

	integer, intent(inout) :: npass, nfail

	logical, parameter :: quiet = .true.

	call unit_test_coda( [ &
		bbcode_escape("[Hint `;`]> ") == "\[Hint `;`]> ", &
		bbcode_escape("syntran$ "   ) == "syntran$ "     , &
		bbcode_escape("> "         ) == "> "             , &
		bbcode_escape(""           ) == ""               , &
		bbcode_escape("a\b"        ) == "a\\b"             &
		], "bbcode_escape", npass, nfail)

end subroutine unit_test_bbcode_escape

!===============================================================================

subroutine unit_test_help_topic(npass, nfail)

	! Test help_topic() in src/app.f90, which maps the <OPTION> of `syntran
	! help <OPTION>`, `syntran -h <OPTION>`, etc. to the option's long name

	use syntran__app_m, only: help_topic

	integer, intent(inout) :: npass, nfail

	call unit_test_coda( [ &
		help_topic("-c"               ) == "--command"        , &
		help_topic("--command"        ) == "--command"        , &
		help_topic("command"          ) == "--command"        , &
		help_topic("-o"               ) == "--aot"            , &
		help_topic("aot"              ) == "--aot"            , &
		help_topic("--keep-unused-fns") == "--keep-unused-fns", &
		help_topic("--"               ) == "--"               , &
		help_topic("-h"               ) == "--help"           , &
		help_topic("help"             ) == "--help"           , &
		help_topic("c"                ) == ""                 , &
		help_topic("--lex"            ) == ""                 , &
		help_topic("main.syntran"     ) == ""                 , &
		help_topic(""                 ) == ""                   &
		], "help_topic", npass, nfail)

end subroutine unit_test_help_topic

!===============================================================================

subroutine unit_test_bin_arith(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'binary arithmetic'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval_i32('1;') == 1, &
			eval_i32('69;') == 69, &
			eval_i32('420;') == 420, &
			eval_i32('1337;') == 1337, &
			eval_i32('1 + 2;') == 1 + 2, &
			eval_i32('1 + 2 + 34;') == 1 + 2 + 34, &
			eval_i32('1+2+34;') == 1+2+34, &
			eval_i32('1-2-34;') == 1-2-34, &
			eval_i32('1 + 2 * 3;') == 1 + 2 * 3, &
			eval_i32('1 * 2 * 3 * 4;') == 1 * 2 * 3 * 4, &
			eval_i32('73 - 48;') == 73 - 48, &
			eval_i32('73 - 48 - 21;') == 73 - 48 - 21, &
			eval_i32('24 / 6;') == 24 / 6, &
			eval_i32('24 / 6 / 2;') == 24 / 6 / 2, &
			eval_i32('2 ** 5;') == 2 ** 5, &
			eval_i32('3 ** 4;') == 3 ** 4, &
			eval_i32('2 ** 3 ** 2;') == 2 ** 3 ** 2, &
			eval_i32('2 ** 3 ** 2;') == 512, &
			eval_i32('(2 ** 3) ** 2;') == (2 ** 3) ** 2, &
			eval_i32('2 ** (3 ** 2);') == 2 ** (3 ** 2), &
			eval_i32('2 ** 2 ** 2 ** 2;') == 2 ** 2 ** 2 ** 2, &
			eval_i32('2 * 3 ** 2;') == 2 * 3 ** 2, &
			eval_i32('3 ** 2 * 2;') == 3 ** 2 * 2, &
			eval_i32('2 ** 3 ** 2 - 1;') == 2 ** 3 ** 2 - 1, &
			eval_i32('13 % 4;') == mod(13, 4), &
			eval_i32('14 % 4;') == mod(14, 4), &
			eval_i32('15 % 4;') == mod(15, 4), &
			eval_i32('13 % -4;') == mod(13, -4), &
			eval_i32('14 % -4;') == mod(14, -4), &
			eval_i32('15 % -4;') == mod(15, -4), &
			eval_i32('343 - 87654345 / 27 + 76 * 234 - 65432 / 63;') &
			       == 343 - 87654345 / 27 + 76 * 234 - 65432 / 63 &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_bin_arith

!===============================================================================

subroutine unit_test_paren_arith(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'parenthesized arithmetic'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! In the first 3 tests, the parens don't change the result, but they should
	! at least be parsed
	tests = &
		[   &
			eval_i32('(69);') == (69), &
			eval_i32('(1) + 2;') == (1) + 2, &
			eval_i32('1 + (2 + 34);') == 1 + (2 + 34), &
			eval_i32('(1 + 2) * 3;') == (1 + 2) * 3, &
			eval_i32('1 * (2 * 3 * 4);') == 1 * (2 * 3 * 4), &
			eval_i32('73 - (48);') == 73 - (48), &
			eval_i32('73 - (48 - 21);') == 73 - (48 - 21), &
			eval_i32('24 / (6 / 2);') == 24 / (6 / 2), &
			eval_i32('1 * (2 % 3 * 4);') == 1 * (mod(2, 3) * 4), &
			eval_i32('73 - (48 % 3);') == 73 - (mod(48, 3)), &
			eval_i32('73 - (48 - 21 % 2);') == 73 - (48 - mod(21, 2)), &
			eval_i32('24 / (156 % 17 / 2);') == 24 / (mod(156, 17) / 2), &
			eval_i32('343 - (87654345 / 27 + 76 * (234 - 65432)) / 63;') &
			   == 343 - (87654345 / 27 + 76 * (234 - 65432)) / 63,  &
			eval_i32(  &
				'(1 + (2 - (3 * (456789 / (5 + (6 - 7) * 8) + (9 ' &
				//' - (0 + 1) - 2) * 3) / (4 + (5 - (6 * 7) + 8) ' &
				//' - 9) * 8) + 1 - (2 * (3 + (4 - (5 % 6) / 2)  ' &
				//' + 7) - 8) * 9) + 1) * 42;')   &
				== &
				 (1 + (2 - (3 * (456789 / (5 + (6 - 7) * 8) + (9   &
				    - (0 + 1) - 2) * 3) / (4 + (5 - (6 * 7) + 8)   &
				    - 9) * 8) + 1 - (2 * (3 + (4 - (mod(5, 6)) / 2)    &
				    + 7) - 8) * 9) + 1) * 42,     &
			eval_i32(  &
				'(1 + (2 - (3 * (456789 / (5 + (6 - 7) * 8) + (9 ' &
				//' - (0 + 1) - 2) * 3) / (4 + (5 - (6 * 7) + 8) ' &
				//' - 9) * 8) + 1 - (2 * (3 + (4 - (5 * 6) / 2)  ' &
				//' + 7) - 8) * 9) + 1) * 42;')   &
				== &
				 (1 + (2 - (3 * (456789 / (5 + (6 - 7) * 8) + (9   &
				    - (0 + 1) - 2) * 3) / (4 + (5 - (6 * 7) + 8)   &
				    - 9) * 8) + 1 - (2 * (3 + (4 - (5 * 6) / 2)    &
				    + 7) - 8) * 9) + 1) * 42     &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_paren_arith

!===============================================================================

subroutine unit_test_unary_arith(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'unary arithmetic'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! I'm intentionally not testing things like '--69' or '-+-69' since those
	! will conflict with the prefix/postfix increment/decrement operators that
	! I'm planning.  Use parentheses if you want to write that bullshit.
	tests = &
		[   &
			eval_i32('-(69);') == -(69), &
			eval_i32('(-69);') == (-69), &
			eval_i32('+(69);') == +(69), &
			eval_i32('(+69);') == (+69), &
			eval_i32('(-1) + 2;') == (-1) + 2, &
			eval_i32('1 + (+2 + 34);') == 1 + (+2 + 34), &
			eval_i32('(1 + 2) * -3;') == (1 + 2) * -3, &
			eval_i32('-1 * (2 * -3 * -4);') == -1 * (2 * -3 * -4), &
			eval_i32('-73 - (+48);') == -73 - (+48), &
			! Like Fortran, `**` binds tighter than a unary operator, but a
			! unary operator still binds tighter than `*`
			eval_i32('-2 ** 2;') == -2 ** 2, &
			eval_i32('-2 ** 2;') == -4, &
			eval_i32('(-2) ** 2;') == (-2) ** 2, &
			eval_i32('-(2 ** 2);') == -(2 ** 2), &
			eval_i32('+2 ** 2;') == +2 ** 2, &
			eval_i32('-2 ** 3 ** 2;') == -2 ** 3 ** 2, &
			eval_i32('3 * -2 ** 2;') == 3 * (-2 ** 2), &
			eval_i32('-2 ** 2 * 3;') == (-2 ** 2) * 3, &
			eval_i32('-2 * 3 ** 2;') == (-2) * 3 ** 2, &
			eval_i32('2 ** -(-3);') == 2 ** (-(-3)), &
			eval_f64('2.0 ** -1;') == 2.0d0 ** (-1), &
			eval_f64('2.0 ** -1 ** 2;') == 0.5d0, &
			eval_f64('-2.0 ** 2;') == -4.0d0, &
			eval_i32('24 / (-6 / 2);') == 24 / (-6 / 2), &
			eval_i32('343 - (-87654345 / 27 + -76 * (+234 - 65432)) / -63;') &
			       == 343 - (-87654345 / 27 + -76 * (+234 - 65432)) / (-63)  &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_unary_arith

!===============================================================================

subroutine unit_test_bool(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'Boolean logic'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('true;')  == 'true' , &
			eval('false;') == 'false', &
			eval('not true;')  == 'false', &
			eval('not false;')  == 'true',  &
			eval('not not true;')  == 'true',  &
			eval('not not false;')  == 'false',  &
			eval('false and false;')  == 'false',  &
			eval('true  and false;')  == 'false',  &
			eval('false and true ;')  == 'false',  &
			eval('true  and true ;')  == 'true' ,  &
			eval('false or  false;')  == 'false',  &
			eval('true  or  false;')  == 'true' ,  &
			eval('false or  true ;')  == 'true' ,  &
			eval('true  or  true ;')  == 'true' ,  &
			eval('not true or true  ;')  == 'true' ,  &
			eval('not (true or true);')  == 'false'   &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_bool

!===============================================================================

subroutine unit_test_comparisons(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'comparisons'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('true  == true ;')  == 'true' ,  &
			eval('false == false;')  == 'true' ,  &
			eval('42    == 1337 ;')  == 'false',  &
			eval('31415 == 31415;')  == 'true' ,  &
			eval('36+7  == 43   ;')  == 'true' ,  &
			eval('12    == 36/3 ;')  == 'true' ,  &
			eval('12    == 36*3 ;')  == 'false',  &
			eval('12    != 36*3 ;')  == 'true' ,  &
			eval('12    != 36/3 ;')  == 'false',  &
			eval('true  != true ;')  == 'false',  &
			eval('false != true ;')  == 'true' ,  &
			eval('1337  < 1338  ;')  == 'true' ,  &
			eval('1337  < 1337  ;')  == 'false',  &
			eval('1337  < 1336  ;')  == 'false',  &
			eval('1337 <= 1338  ;')  == 'true' ,  &
			eval('1337 <= 1337  ;')  == 'true' ,  &
			eval('1337 <= 1336  ;')  == 'false',  &
			eval('1337  > 1338  ;')  == 'false',  &
			eval('1337  > 1337  ;')  == 'false',  &
			eval('1337  > 1336  ;')  == 'true' ,  &
			eval('1337 >= 1338  ;')  == 'false',  &
			eval('1337 >= 1337  ;')  == 'true' ,  &
			eval('1337 >= 1336  ;')  == 'true' ,  &
			eval('"a"   == "a"  ;')  == 'true' ,  &
			eval('"a"   == "b"  ;')  == 'false',  &
			eval('"c"   == "a"  ;')  == 'false',  &
			eval('"aoe" == "aoe";')  == 'true' ,  &
			eval('"hoe" == "aoe";')  == 'false',  &
			eval('"ahe" == "aoe";')  == 'false',  &
			eval('"aoh" == "aoe";')  == 'false',  &
			eval('"aoe" == "hoe";')  == 'false',  &
			eval('"aoe" == "ahe";')  == 'false',  &
			eval('"aoe" == "aoh";')  == 'false',  &
			eval('" oe" == "aoe";')  == 'false',  &
			eval('"a e" == "aoe";')  == 'false',  &
			eval('"ao " == "aoe";')  == 'false',  &
			eval('"aoe" == " oe";')  == 'false',  &
			eval('"aoe" == "a e";')  == 'false',  &
			eval('"aoe" == "ao ";')  == 'false',  &
			eval('"aoe" != "aoe";')  == 'false',  &
			eval('"hoe" != "aoe";')  == 'true',  &
			eval('"ahe" != "aoe";')  == 'true',  &
			eval('"aoh" != "aoe";')  == 'true',  &
			eval('"aoe" != "hoe";')  == 'true',  &
			eval('"aoe" != "ahe";')  == 'true',  &
			eval('"aoe" != "aoh";')  == 'true',  &
			eval('" oe" != "aoe";')  == 'true',  &
			eval('"a e" != "aoe";')  == 'true',  &
			eval('"ao " != "aoe";')  == 'true',  &
			eval('"aoe" != " oe";')  == 'true',  &
			eval('"aoe" != "a e";')  == 'true',  &
			eval('"aoe" != "ao ";')  == 'true',  &
			eval('true  == false;')  == 'false'   &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_comparisons

!===============================================================================

subroutine unit_test_comp_f32(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f32 comparisons'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('13.37f >  13.36f ;')  == 'true',  &
			eval('13.37f >  13.36f ;')  == 'true',  &
			eval('13.37f >  13.37f ;')  == 'false',  &
			eval('13.37f >  13.38f ;')  == 'false',  &
			eval('13.37f <  13.36f ;')  == 'false',  &
			eval('13.37f <  13.37f ;')  == 'false',  &
			eval('13.37f <  13.38f ;')  == 'true',  &
			eval('13.37f >= 13.36f ;')  == 'true',  &
			eval('13.37f >= 13.37f ;')  == 'true',  &
			eval('13.37f >= 13.38f ;')  == 'false',  &
			eval('13.37f <= 13.36f ;')  == 'false',  &
			eval('13.37f <= 13.37f ;')  == 'true',  &
			eval('13.37f <= 13.38f ;')  == 'true',  &
			eval('13.37f != 13.36f ;')  == 'true',  &
			eval('13.37f != 13.37f ;')  == 'false',  &
			eval('13.37f != 13.38f ;')  == 'true',  &
			eval('13.37f == 4.2f   ;')  == 'false',  &
			eval('4.2f   == 13.37f ;')  == 'false',  &
			eval('1.0f   == 1.0f   ;')  == 'true'    &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_comp_f32

!===============================================================================

subroutine unit_test_comp_f64(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f64 comparisons'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('13.37 >  13.36 ;')  == 'true',  &
			eval('13.37 >  13.37 ;')  == 'false',  &
			eval('13.37 >  13.38 ;')  == 'false',  &
			eval('13.37 <  13.36 ;')  == 'false',  &
			eval('13.37 <  13.37 ;')  == 'false',  &
			eval('13.37 <  13.38 ;')  == 'true',  &
			eval('13.37 >= 13.36 ;')  == 'true',  &
			eval('13.37 >= 13.37 ;')  == 'true',  &
			eval('13.37 >= 13.38 ;')  == 'false',  &
			eval('13.37 <= 13.36 ;')  == 'false',  &
			eval('13.37 <= 13.37 ;')  == 'true',  &
			eval('13.37 <= 13.38 ;')  == 'true',  &
			eval('13.37 != 13.36 ;')  == 'true',  &
			eval('13.37 != 13.37 ;')  == 'false',  &
			eval('13.37 != 13.38 ;')  == 'true',  &
			eval('13.37 == 4.2   ;')  == 'false',  &
			eval('4.2   == 13.37 ;')  == 'false',  &
			eval('1.0   == 1.0   ;')  == 'true',   &
			eval('13.37f >  13.36 ;')  == 'true',  &
			eval('13.37 >  13.36f ;')  == 'true',  &
			eval('13.37f >= 13.38 ;')  == 'false',  &
			eval('13.37 >= 13.38f ;')  == 'false',  &
			eval('13.37f <= 13.38 ;')  == 'true',  &
			.false.  &
		]

	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_comp_f64

!===============================================================================

subroutine unit_test_assignment(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'assignment'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! We're getting into dangerous Fortran territory here.  I think there's
	! a limit on how many chars and lines can be in a statement, and this may be
	! pushing it

	tests = &
		[   &
			eval('let x = 1 ;') == '1' ,  &
			eval('let a =  let b = 42 ;') == '42' ,  &
			eval('let a = (let b = 42);') == '42' ,  &
			eval('{'// &
				'let a = 42;'// &
				'let b = a = 1337;'// &
				'}') == '1337' ,  &
			eval('{'// &
				'let a = 42;'// &
				'let b = 69;'// &
				'b = a = 1337;'// &
				'}') == '1337' ,  &
			interpret('{ '// &
				'let a = 2;'// &
				'let b = a;}') == '2',     &
			interpret('{'// &
				'let a = 2;'// &
				'let b = a + 1;}') == '3', &
			interpret('{'// &
				'let a = 1;'// &
				'let b = a;'// &
				'a = a + 1;'// &
				'a == 2 and b == 1;}') == 'true', &
			interpret('{'// &
				'let a = 1;'// &
				'let aa = 2;'// &
				'let aaa = 3;'// &
				'let aaaa = 4;'// &
				'a == 1 and aa == 2 and aaa == 3 and aaaa == 4;}') == 'true', &
			interpret('{'// &
				'let aaaa = 4;'// &
				'let aaa = 3;'// &
				'let aa = 2;'// &
				'let a = 1;'// &
				'a == 1 and aa == 2 and aaa == 3 and aaaa == 4;}') == 'true', &
			interpret('{'// &
				'let aaa = 3;'// &
				'let aaaa = 4;'// &
				'let a = 1;'// &
				'let aa = 2;'// &
				'a == 1 and aa == 2 and aaa == 3 and aaaa == 4;}') == 'true', &
			interpret('{'// &
				'let a = 1;'// &
				'let b = 2;'// &
				'let c = 3;'// &
				'let d = 4;'// &
				'a == 1 and b == 2 and c == 3 and d == 4;}') == 'true', &
			interpret('{'// &
				'let d = 4;'// &
				'let c = 3;'// &
				'let b = 2;'// &
				'let a = 1;'// &
				'a == 1 and b == 2 and c == 3 and d == 4;}') == 'true', &
			interpret('{'// &
				'let c = 3;'// &
				'let d = 4;'// &
				'let a = 1;'// &
				'let b = 2;'// &
				'a == 1 and b == 2 and c == 3 and d == 4;}') == 'true', &
			interpret('{'// &
				'let p = true;'// &
				'let q = false;'// &
				'p and not q;}') == 'true', &
			eval('(let a = 10) * a;') == '100' ,  &
			interpret('{'// &
				'let b = (let a = 5) * a;'// &
				'let c = b - a;}') == '20', &
			interpret('{'// &
				'let b = (let a = 5) * a;'// &
				'let d = (let c = b - a) + c;}') == '40', &
			eval('let myVariable = 1337;')  == '1337' ,  &

			! Pin intentional semantics: `a[f()].b = g()` now compiles the
			! LHS subscript before the RHS (compile_subscript_slots emitted
			! ahead of compile_node(node%right) in compile_ctrl.f90), so f()
			! runs before g().  This also fixes a pre-existing double
			! evaluation of the LHS subscript, since the old AST-walking
			! fallback re-walked it after evaluating the RHS.
			eval('let ord="";' &
				//'struct S{b:i32}' &
				//'fn f():i32 { ord=ord+"L"; return 0; }' &
				//'fn g():i32 { ord=ord+"R"; return 7; }' &
				//'let a=[S{b=1},S{b=2}];' &
				//'a[f()].b = g();' &
				//'return ord;' &
				, .true.) == 'LR', &
			! Pin intentional semantics: a compound assignment through a
			! subscripted dot-chain (`s.v[nxt()] += 5`) now evaluates the
			! subscript once (get_val and set_val replay the SAME
			! pre-compiled slot window, OP_STORE_MEMBER resets pos to 0
			! between them) instead of twice like the deleted AST walker,
			! which re-walked the subscript expression for each of the
			! get/set halves.
			eval('let calls=0;' &
				//'fn nxt():i32 { calls += 1; return 0; }' &
				//'struct S{v:[i32; :]}' &
				//'let s=S{v=[1,2,3]};' &
				//'s.v[nxt()] += 5;' &
				//'return calls;' &
				, .true.) == '1'   &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_assignment

!===============================================================================

subroutine unit_test_comp_ass(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'compound assignment'

	logical, allocatable :: tests(:)
	logical, parameter :: quiet = .true.

	real, parameter :: tol = 1.e-9

	write(*,*) 'Unit testing '//label//' ...'

	! We're getting into dangerous Fortran territory here.  I think there's
	! a limit on how many chars and lines can be in a statement, and this may be
	! pushing it

	tests = &
		[   &
			eval('let j = 10; j += 3; j;', quiet) == '13', &
			abs(eval_f32('let f = 0.5f; f += 0.25f; f;', quiet) - 0.75) < tol, &
			abs(eval_f64('let f = 0.5; f += 0.25; f;', quiet) - 0.75d0) < tol, &
			eval('let s = "hello "; s += "world"; s;', quiet) == 'hello world', &
			abs(eval_f32('let f = 0.5f; f += 0.25f;', quiet) - 0.75) < tol, &
			abs(eval_f64('let f = 0.5; f += 0.25;', quiet) - 0.75d0) < tol, &
			eval('let s = "hello "; s += "world";', quiet) == 'hello world', &
			eval('let iv = [10; 3]; iv[0] += 5;', quiet) == '15', &
			eval('let iv = [10; 3]; iv[0] += 5; iv;', quiet) == '[15, 10, 10]', &
			eval('let iv = [10; 3]; iv[1] += 5; iv;', quiet) == '[10, 15, 10]', &
			eval('let iv = [10; 3]; iv[1] += 5.1; iv;', quiet) == '[10, 15, 10]', &
			abs(eval_f32('let v = [10.0f; 3]; v[0] += 5.0f;', quiet) - 15) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[0] += 5.0;', quiet) - 15) < tol, &
			eval('let v = [10.0f; 3]; v[0] += 5.0f; v;', quiet) == '[1.500000E+01, 1.000000E+01, 1.000000E+01]', &
			eval('let v = [10.0f; 3]; v[1] += 5.0f; v;', quiet) == '[1.000000E+01, 1.500000E+01, 1.000000E+01]', &
			eval('let v = [10.0f; 3]; v[1] += 5; v;', quiet) == '[1.000000E+01, 1.500000E+01, 1.000000E+01]', &
			abs(eval_f64('let v = [10.0; 3]; v[0] += 5.0; sum(v);', quiet) - 35) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[1] += 5.0; sum(v);', quiet) - 35) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[1] += 5; sum(v);', quiet) - 35) < tol, &
			eval('let i = 20; i += 5.1f;', quiet) == '25', &
			eval('let i = 20; i += 5.1;', quiet) == '25', &
			abs(eval_f32('let i = 20.1f; i += 5;', quiet) - 25.1) < tol, &
			abs(eval_f64('let i = 20.1; i += 5;', quiet) - 25.1d0) < tol, &
			eval('let j = 10; j -= 3; j;', quiet) == '7', &
			abs(eval_f32('let f = 0.75f; f -= 0.25f; f;', quiet) - 0.5) < tol, &
			abs(eval_f64('let f = 0.75; f -= 0.25; f;', quiet) - 0.5d0) < tol, &
			eval('let j = 10; j -= 3;', quiet) == '7', &
			abs(eval_f32('let f = 0.75f; f -= 0.25f;', quiet) - 0.5) < tol, &
			abs(eval_f64('let f = 0.75; f -= 0.25;', quiet) - 0.5d0) < tol, &
			eval('let iv = [10; 3]; iv[0] -= 4;', quiet) == '6', &
			eval('let iv = [10; 3]; iv[0] -= 4; iv;', quiet) == '[6, 10, 10]', &
			eval('let iv = [10; 3]; iv[1] -= 4; iv;', quiet) == '[10, 6, 10]', &
			eval('let iv = [10; 3]; iv[1] -= 3.9; iv;', quiet) == '[10, 6, 10]', &
			abs(eval_f32('let v = [10.0f; 3]; v[0] -= 4.0f;', quiet) - 6) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[0] -= 4.0;', quiet) - 6) < tol, &
			eval('let v = [10.0f; 3]; v[0] -= 4.0f; v;', quiet) == '[6.000000E+00, 1.000000E+01, 1.000000E+01]', &
			eval('let v = [20.0f; 3]; v[1] -= 4.0f; v;', quiet) == '[2.000000E+01, 1.600000E+01, 2.000000E+01]', &
			eval('let v = [20.0f; 3]; v[1] -= 4; v;', quiet) == '[2.000000E+01, 1.600000E+01, 2.000000E+01]', &
			abs(eval_f64('let v = [10.0; 3]; v[0] -= 4.0; sum(v);', quiet) - 26) < tol, &
			abs(eval_f64('let v = [20.0; 3]; v[1] -= 4.0; sum(v);', quiet) - 56) < tol, &
			abs(eval_f64('let v = [20.0; 3]; v[1] -= 4; sum(v);', quiet) - 56) < tol, &
			eval('let i = 20; i -= 5.1f;', quiet) == '14', &
			abs(eval_f32('let i = 20.1f; i -= 5;', quiet) - 15.1) < tol, &
			eval('let i = 20; i -= 3.1f;', quiet) == '16', &
			abs(eval_f32('let i = 20.1f; i -= 3;', quiet) - 17.1) < tol, &
			eval('let i = 20; i -= 5.1;', quiet) == '14', &
			abs(eval_f64('let i = 20.1; i -= 5;', quiet) - 15.1d0) < tol, &
			eval('let i = 20; i -= 3.1;', quiet) == '16', &
			abs(eval_f64('let i = 20.1; i -= 3;', quiet) - 17.1d0) < tol, &
			eval('let j =  7; j *= 6; j;', quiet) == '42', &
			eval('let j = 10; j *= 3; j;', quiet) == '30', &
			abs(eval_f32('let f = 0.5f; f *= 0.25f; f;', quiet) - 0.125) < tol, &
			abs(eval_f32('let f = 0.5f; f *= 0.25f;', quiet) - 0.125) < tol, &
			abs(eval_f64('let f = 0.5; f *= 0.25; f;', quiet) - 0.125d0) < tol, &
			abs(eval_f64('let f = 0.5; f *= 0.25;', quiet) - 0.125d0) < tol, &
			eval('let iv = [10; 3]; iv[0] *= 5;', quiet) == '50', &
			eval('let iv = [10; 3]; iv[0] *= 5; iv;', quiet) == '[50, 10, 10]', &
			eval('let iv = [10; 3]; iv[1] *= 5; iv;', quiet) == '[10, 50, 10]', &
			eval('let iv = [10; 3]; iv[1] *= 5.101; iv;', quiet) == '[10, 51, 10]', &
			abs(eval_f32('let v = [10.0f; 3]; v[0] *= 5.0f;', quiet) - 50) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[0] *= 5.0;', quiet) - 50) < tol, &
			eval('let v = [10.0f; 3]; v[0] *= 5.0f; v;', quiet) == '[5.000000E+01, 1.000000E+01, 1.000000E+01]', &
			eval('let v = [10.0f; 3]; v[1] *= 5.0f; v;', quiet) == '[1.000000E+01, 5.000000E+01, 1.000000E+01]', &
			eval('let v = [10.0f; 3]; v[1] *= 5; v;', quiet) == '[1.000000E+01, 5.000000E+01, 1.000000E+01]', &
			abs(eval_f64('let v = [10.0; 3]; v[0] *= 5.0; sum(v);', quiet) - 70) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[1] *= 5.0; sum(v);', quiet) - 70) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[1] *= 5; sum(v);', quiet) - 70) < tol, &
			eval('let i = 20; i *= 5.101f;', quiet) == '102', &
			abs(eval_f32('let i = 20.1f; i *= 5;', quiet) - 100.5) < tol, &
			eval('let j = 12; j /= 3; j;', quiet) == '4', &
			abs(eval_f32('let f = 0.5f; f /= 0.25f; f;', quiet) - 2.0) < tol, &
			abs(eval_f32('let f = 0.5f; f /= 0.25f;', quiet) - 2.0) < tol, &
			eval('let i = 20; i *= 5.101;', quiet) == '102', &
			abs(eval_f64('let i = 20.1; i *= 5;', quiet) - 100.5) < tol, &
			eval('let j = 12; j /= 3; j;', quiet) == '4', &
			abs(eval_f64('let f = 0.5; f /= 0.25; f;', quiet) - 2.0d0) < tol, &
			abs(eval_f64('let f = 0.5; f /= 0.25;', quiet) - 2.0d0) < tol, &
			eval('let iv = [10; 3]; iv[0] /= 5;', quiet) == '2', &
			eval('let iv = [10; 3]; iv[0] /= 5; iv;', quiet) == '[2, 10, 10]', &
			eval('let iv = [10; 3]; iv[1] /= 5; iv;', quiet) == '[10, 2, 10]', &
			eval('let iv = [10; 3]; iv[1] /= 4.9; iv;', quiet) == '[10, 2, 10]', &
			abs(eval_f32('let v = [10.0f; 3]; v[0] /= 5.0f;', quiet) - 2) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[0] /= 5.0;', quiet) - 2) < tol, &
			eval('let v = [10.0f; 3]; v[0] /= 5.0f; v;', quiet) == '[2.000000E+00, 1.000000E+01, 1.000000E+01]', &
			eval('let v = [10.0f; 3]; v[1] /= 5.0f; v;', quiet) == '[1.000000E+01, 2.000000E+00, 1.000000E+01]', &
			eval('let v = [10.0f; 3]; v[1] /= 5; v;', quiet) == '[1.000000E+01, 2.000000E+00, 1.000000E+01]', &
			abs(eval_f64('let v = [10.0; 3]; v[0] /= 5.0; sum(v);', quiet) - 22) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[1] /= 5.0; sum(v);', quiet) - 22) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v[1] /= 5; sum(v);', quiet) - 22) < tol, &
			eval('let i = 20; i /= 4.9;', quiet) == '4', &
			abs(eval_f32('let i = 20.5f; i /= 5;', quiet) - 4.1) < tol, &
			abs(eval_f64('let i = 20.5; i /= 5;', quiet) - 4.1d0) < tol, &
			eval('let j = 3; j **= 2; j;', quiet) == '9', &
			eval('let j = 4; j **= 2; j;', quiet) == '16', &
			eval('let j = 2; j **= 3; j;', quiet) == '8', &
			eval('let j = 3; j **= 4; j;', quiet) == '81', &
			eval('let j = 5; j %= 3; j;', quiet) == '2', &
			eval('let j = 4; j %= 3; j;', quiet) == '1', &
			eval('let j = 3; j %= 3; j;', quiet) == '0', &
			eval('let j = 5; j %= 4; j;', quiet) == '1', &
			eval('let j = 4; j %= 4; j;', quiet) == '0', &
			eval('let j = 3; j %= 4; j;', quiet) == '3', &
			eval('let j = i64(3); j += i64(4); j;', quiet) == '7', &
			eval('let j = 3; j += i64(4); j;', quiet) == '7', &
			eval('let j = i64(3); j += 4; j;', quiet) == '7', &
			eval('let j = 3; j -= i64(4); j;', quiet) == '-1', &
			eval('let j = i64(3); j -= 4; j;', quiet) == '-1', &
			eval('let j = 3; j *= i64(4); j;', quiet) == '12', &
			eval('let j = i64(3); j *= 4; j;', quiet) == '12', &
			eval('let j = 20; j /= i64(4); j;', quiet) == '5', &
			eval('let j = i64(24); j /= 4; j;', quiet) == '6', &
			eval('let j = 13; j %= i64(4); j;', quiet) == '1', &
			eval('let j = i64(14); j %= 4; j;', quiet) == '2', &
			! %= between i64 and a float (c.f. modulo_value_t in math.f90)
			eval('let j = i64(9); j %= 2.5; j;', quiet) == '1', &
			eval('let j = i64(9); j %= f32(2.5); j;', quiet) == '1', &
			! The float operand is not truncated before the mod, like `+=` and `/=`
			eval('let j = i64(7); j %= 2.5; j;', quiet) == '2', &
			eval('let j = i64(7); j %= f32(2.5); j;', quiet) == '2', &
			eval('let j = 7; j %= 2.5; j;', quiet) == '2', &
			eval('let j = 7; j %= f32(2.5); j;', quiet) == '2', &
			abs(eval_f64('let j = 9.5; j %= i64(2); j;', quiet) - 1.5) < tol, &
			abs(eval_f32('let j = f32(9.5); j %= i64(2); j;', quiet) - 1.5) < tol, &
			eval('let j = 2; j **= i64(4); j;', quiet) == '16', &
			eval('let j = i64(2); j **= 5; j;', quiet) == '32', &
			eval('let j = 10; j += 3;', quiet) == '13'  &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_comp_ass

!===============================================================================

subroutine unit_test_comp_ass_arr(npass, nfail)

	! Regression tests for commit 99ffa35f: whole-array compound assignment
	! (`v += rhs`, not just `v[i] += rhs`) must preserve the LHS array's
	! element type instead of silently promoting to the wider operand type.
	! This was latent in the AST walker but gave wrong results / a hang in
	! the bytecode VM, which these tests exercise by default (see eval()).
	!
	! Element type is checked two ways:
	!   * f32 arrays print with 6 decimals (es16.6), f64 with 15 (es25.15),
	!     so a wrongly-promoted f32->f64 array fails the string match
	!   * i32 vs i64 print identically, so those rely on the numeric value
	!     alone, matching how the bug actually manifested for ints

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'array compound assignment'

	logical, allocatable :: tests(:)
	logical, parameter :: quiet = .true.

	real, parameter :: tol = 1.e-9

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! += baseline (same type scalar/array rhs)
			eval('let v = [10; 3]; v += 5; v;', quiet) == '[15, 15, 15]', &
			eval('let v = [10; 3]; v += [1, 2, 3]; v;', quiet) == '[11, 12, 13]', &
			eval('let v = i64([10; 3]); v += i64(5); v;', quiet) == '[15, 15, 15]', &
			eval('let v = i64([10; 3]); v += i64([1, 2, 3]); v;', quiet) == '[11, 12, 13]', &
			eval('let v = [10.0f; 3]; v += 5.0f; v;', quiet) == &
				'[1.500000E+01, 1.500000E+01, 1.500000E+01]', &
			eval('let v = [10.0f; 3]; v += [1.0f, 2.0f, 3.0f]; v;', quiet) == &
				'[1.100000E+01, 1.200000E+01, 1.300000E+01]', &
			eval('let v = [10.0; 3]; v += 5.0; v;', quiet) == &
				'[1.500000000000000E+01, 1.500000000000000E+01, 1.500000000000000E+01]', &
			eval('let v = [10.0; 3]; v += [1.0, 2.0, 3.0]; v;', quiet) == &
				'[1.100000000000000E+01, 1.200000000000000E+01, 1.300000000000000E+01]', &

			! += cross-type rhs must stay at the LHS's element type
			eval('let v = [10; 3]; v += i64(5); v;', quiet) == '[15, 15, 15]', &
			eval('let v = [10; 3]; v += 5.9f; v;', quiet) == '[15, 15, 15]', &
			eval('let v = [10; 3]; v += 5.9; v;', quiet) == '[15, 15, 15]', &
			eval('let v = [10; 3]; v += i64([1, 2, 3]); v;', quiet) == '[11, 12, 13]', &
			eval('let v = i64([10; 3]); v += 5; v;', quiet) == '[15, 15, 15]', &
			eval('let v = i64([10; 3]); v += 5.9f; v;', quiet) == '[15, 15, 15]', &
			eval('let v = i64([10; 3]); v += 5.9; v;', quiet) == '[15, 15, 15]', &
			eval('let v = i64([10; 3]); v += [1, 2, 3]; v;', quiet) == '[11, 12, 13]', &
			eval('let v = [10.0f; 3]; v += 5; v;', quiet) == &
				'[1.500000E+01, 1.500000E+01, 1.500000E+01]', &
			eval('let v = [10.0f; 3]; v += i64(5); v;', quiet) == &
				'[1.500000E+01, 1.500000E+01, 1.500000E+01]', &
			eval('let v = [10.0f; 3]; v += 5.0; v;', quiet) == &
				'[1.500000E+01, 1.500000E+01, 1.500000E+01]', &
			eval('let v = [10.0f; 3]; v += [1.0, 2.0, 3.0]; v;', quiet) == &
				'[1.100000E+01, 1.200000E+01, 1.300000E+01]', &
			eval('let v = [10.0; 3]; v += 5; v;', quiet) == &
				'[1.500000000000000E+01, 1.500000000000000E+01, 1.500000000000000E+01]', &
			eval('let v = [10.0; 3]; v += i64(5); v;', quiet) == &
				'[1.500000000000000E+01, 1.500000000000000E+01, 1.500000000000000E+01]', &
			eval('let v = [10.0; 3]; v += 5.0f; v;', quiet) == &
				'[1.500000000000000E+01, 1.500000000000000E+01, 1.500000000000000E+01]', &
			eval('let v = [10.0; 3]; v += [1.0f, 2.0f, 3.0f]; v;', quiet) == &
				'[1.100000000000000E+01, 1.200000000000000E+01, 1.300000000000000E+01]', &
			abs(eval_f32('let v = [10.0f; 3]; v += 5.0; sum(v);', quiet) - 45) < tol, &
			abs(eval_f64('let v = [10.0; 3]; v += 5.0f; sum(v);', quiet) - 45.d0) < tol, &

			! -= baseline and cross-type
			eval('let v = [10; 3]; v -= 4; v;', quiet) == '[6, 6, 6]', &
			eval('let v = i64([10; 3]); v -= i64(4); v;', quiet) == '[6, 6, 6]', &
			eval('let v = [10.0f; 3]; v -= 4.0f; v;', quiet) == &
				'[6.000000E+00, 6.000000E+00, 6.000000E+00]', &
			eval('let v = [10.0; 3]; v -= 4.0; v;', quiet) == &
				'[6.000000000000000E+00, 6.000000000000000E+00, 6.000000000000000E+00]', &
			eval('let v = [10; 3]; v -= i64(3); v;', quiet) == '[7, 7, 7]', &
			eval('let v = i64([10; 3]); v -= 3.9f; v;', quiet) == '[7, 7, 7]', &
			eval('let v = [10.0f; 3]; v -= 4.0; v;', quiet) == &
				'[6.000000E+00, 6.000000E+00, 6.000000E+00]', &
			eval('let v = [10.0; 3]; v -= 4.0f; v;', quiet) == &
				'[6.000000000000000E+00, 6.000000000000000E+00, 6.000000000000000E+00]', &

			! *= baseline and cross-type
			eval('let v = [10; 3]; v *= 3; v;', quiet) == '[30, 30, 30]', &
			eval('let v = i64([10; 3]); v *= i64(3); v;', quiet) == '[30, 30, 30]', &
			eval('let v = [10.0f; 3]; v *= 3.0f; v;', quiet) == &
				'[3.000000E+01, 3.000000E+01, 3.000000E+01]', &
			eval('let v = [10.0; 3]; v *= 3.0; v;', quiet) == &
				'[3.000000000000000E+01, 3.000000000000000E+01, 3.000000000000000E+01]', &
			eval('let v = [10; 3]; v *= 2.5; v;', quiet) == '[20, 20, 20]', &
			eval('let v = i64([10; 3]); v *= 2.9; v;', quiet) == '[20, 20, 20]', &
			eval('let v = [10.0f; 3]; v *= 2.0; v;', quiet) == &
				'[2.000000E+01, 2.000000E+01, 2.000000E+01]', &
			eval('let v = [10.0; 3]; v *= 2.0f; v;', quiet) == &
				'[2.000000000000000E+01, 2.000000000000000E+01, 2.000000000000000E+01]', &

			! /= baseline and cross-type
			eval('let v = [10; 3]; v /= 2; v;', quiet) == '[5, 5, 5]', &
			eval('let v = i64([10; 3]); v /= i64(2); v;', quiet) == '[5, 5, 5]', &
			eval('let v = [10.0f; 3]; v /= 2.0f; v;', quiet) == &
				'[5.000000E+00, 5.000000E+00, 5.000000E+00]', &
			eval('let v = [10.0; 3]; v /= 2.0; v;', quiet) == &
				'[5.000000000000000E+00, 5.000000000000000E+00, 5.000000000000000E+00]', &
			eval('let v = [10; 3]; v /= 3.0; v;', quiet) == '[3, 3, 3]', &
			eval('let v = [10.0f; 3]; v /= 2.0; v;', quiet) == &
				'[5.000000E+00, 5.000000E+00, 5.000000E+00]', &
			eval('let v = [10.0; 3]; v /= 2.0f; v;', quiet) == &
				'[5.000000000000000E+00, 5.000000000000000E+00, 5.000000000000000E+00]', &

			! **= and %= baseline and cross-type
			eval('let v = [2; 3]; v **= i64(3); v;', quiet) == '[8, 8, 8]', &
			eval('let v = i64([2; 3]); v **= 3; v;', quiet) == '[8, 8, 8]', &
			eval('let v = [7; 3]; v %= i64(4); v;', quiet) == '[3, 3, 3]', &
			eval('let v = [2.0f; 3]; v **= 3.0f; v;', quiet) == &
				'[8.000000E+00, 8.000000E+00, 8.000000E+00]', &
			eval('let v = [2.0f; 3]; v **= 3.0; v;', quiet) == &
				'[8.000000E+00, 8.000000E+00, 8.000000E+00]', &
			eval('let v = [2.0; 3]; v **= 3.0f; v;', quiet) == &
				'[8.000000000000000E+00, 8.000000000000000E+00, 8.000000000000000E+00]', &
			eval('let v = [7.0f; 3]; v %= 4.0f; v;', quiet) == &
				'[3.000000E+00, 3.000000E+00, 3.000000E+00]', &

			! &=, |=, ^= (matching int sizes) and <<=, >>= (mixed int sizes ok)
			eval('let v = [12; 3]; v &= 10; v;', quiet) == '[8, 8, 8]', &
			eval('let v = [12; 3]; v |= 3; v;', quiet) == '[15, 15, 15]', &
			eval('let v = [12; 3]; v ^= 10; v;', quiet) == '[6, 6, 6]', &
			eval('let v = i64([12; 3]); v &= i64(10); v;', quiet) == '[8, 8, 8]', &
			eval('let v = [1; 3]; v <<= 4; v;', quiet) == '[16, 16, 16]', &
			eval('let v = [16; 3]; v >>= 2; v;', quiet) == '[4, 4, 4]', &
			eval('let v = i64([1; 3]); v <<= 4; v;', quiet) == '[16, 16, 16]', &
			eval('let v = i64([1; 3]); v <<= i64(4); v;', quiet) == '[16, 16, 16]'  &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_comp_ass_arr

!===============================================================================

subroutine unit_test_intr_fns(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'intrinsic functions'
	character(len = :), allocatable :: spi

	integer :: i

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:), tests1(:), tests2(:)

	double precision, parameter :: pi = 4.d0 * atan(1.d0)
	real, parameter :: tol = 1.e-9, ftol = 1.e-5

	write(*,*) 'Unit testing '//label//' ...'

	spi = str(pi)

	! It's important to use ftol for f32 instead of (double) tol.  This has a
	! tendency to work for one compiler/os but not all, e.g. it may break but
	! only for ifx, or only in docker env, etc.

	tests1 = [ &
			abs(eval_f32('abs(0.01f);') - abs(0.01)) < ftol,  &
			abs(eval_f32('abs(-0.1f);') - abs(-0.1)) < ftol,  &
			abs(eval_f64('abs(-0.01);') - abs(-0.01d0)) < tol,  &
			abs(eval_f64('abs(0.1);') - abs(0.1d0)) < tol,  &
			abs(eval_f32('sum(abs([0.01f, 0.1f]));') - sum(abs([0.01, 0.1])))   < ftol,  &
			abs(eval_f32('sum(abs([-0.5f, -0.1f]));') - sum(abs([-0.5, -0.1])))   < ftol,  &
			abs(eval_f32('sum(abs([0.2f, 0.1f]));') - sum(abs([0.2, 0.1])))   < ftol,  &
			abs(eval_f64('sum(abs([-0.01, -0.1]));') - sum(abs([-0.01d0, -0.1d0])))  < tol,  &
			abs(eval_f64('sum(abs([0.5, -0.1]));') - sum(abs([0.5d0, -0.1d0]))) < tol,  &
			abs(eval_f64('sum(abs([0.2, -0.1]));') - sum(abs([0.2d0, -0.1d0])))  < tol,  &
			eval('abs(1) == 1;') == 'true', &
			eval('abs(-1) == 1;') == 'true', &
			eval('all(abs([-1, 3, -2]) == [1, 3, 2]);') == 'true', &
			eval('abs(i64(-4)) == 4;') == 'true', &
			eval('all(abs(i64([-10, 30, -20])) == [10, 30, 20]);') == 'true', &
			abs(eval_f32('exp(0.0f);') - 1.0) < ftol,  &
			abs(eval_f32('exp(1.0f);') - exp(1.0)) < ftol,  &
			abs(eval_f64('exp(0.0);') - 1.0d0) < tol,  &
			abs(eval_f64('exp(1.0);') - exp(1.0d0)) < tol,  &
			abs(eval_f32('sum(exp([0.0f, 1.0f]));') - sum(exp([0.0, 1.0])))   < ftol,  &
			abs(eval_f32('sum(exp([0.5f, 1.0f]));') - sum(exp([0.5, 1.0])))   < ftol,  &
			abs(eval_f32('sum(exp([2.0f, 1.0f]));') - sum(exp([2.0, 1.0])))   < ftol,  &
			abs(eval_f64('sum(exp([0.0, 1.0]));') - sum(exp([0.d0, 1.0d0])))  < tol,  &
			abs(eval_f64('sum(exp([0.5, 1.0]));') - sum(exp([0.5d0, 1.0d0]))) < tol,  &
			abs(eval_f64('sum(exp([2.0, 1.0]));') - sum(exp([2.d0, 1.0d0])))  < tol,  &
			abs(eval_f32('log(0.01f);') - log(0.01)) < ftol,  &
			abs(eval_f32('log(0.1f);') - log(0.1)) < ftol,  &
			abs(eval_f64('log(0.01);') - log(0.01d0)) < tol,  &
			abs(eval_f64('log(0.1);') - log(0.1d0)) < tol,  &
			abs(eval_f32('sum(log([0.01f, 0.1f]));') - sum(log([0.01, 0.1])))   < ftol,  &
			abs(eval_f32('sum(log([0.5f, 0.1f]));') - sum(log([0.5, 0.1])))   < ftol,  &
			abs(eval_f32('sum(log([0.2f, 0.1f]));') - sum(log([0.2, 0.1])))   < ftol,  &
			abs(eval_f64('sum(log([0.01, 0.1]));') - sum(log([0.01d0, 0.1d0])))  < tol,  &
			abs(eval_f64('sum(log([0.5, 0.1]));') - sum(log([0.5d0, 0.1d0]))) < tol,  &
			abs(eval_f64('sum(log([0.2, 0.1]));') - sum(log([0.2d0, 0.1d0])))  < tol,  &
			abs(eval_f32('log10(0.01f);') - log10(0.01)) < ftol,  &
			abs(eval_f32('log10(0.1f);') - log10(0.1)) < ftol,  &
			abs(eval_f64('log10(0.01);') - log10(0.01d0)) < tol,  &
			abs(eval_f64('log10(0.1);') - log10(0.1d0)) < tol,  &
			abs(eval_f64('log10(10.0);') - 1.0) < tol,  &
			abs(eval_f64('log10(100.0);') - 2.0) < tol,  &
			abs(eval_f32('sum(log10([0.01f, 0.1f]));') - sum(log10([0.01, 0.1])))   < ftol,  &
			abs(eval_f32('sum(log10([0.5f, 0.1f]));') - sum(log10([0.5, 0.1])))   < ftol,  &
			abs(eval_f32('sum(log10([0.2f, 0.1f]));') - sum(log10([0.2, 0.1])))   < ftol,  &
			abs(eval_f64('sum(log10([0.01, 0.1]));') - sum(log10([0.01d0, 0.1d0])))  < tol,  &
			abs(eval_f64('sum(log10([0.5, 0.1]));') - sum(log10([0.5d0, 0.1d0]))) < tol,  &
			abs(eval_f64('sum(log10([0.2, 0.1]));') - sum(log10([0.2d0, 0.1d0])))  < tol,  &
			abs(eval_f32('log2(0.01f);') - log(0.01)/log(2.d0)) < ftol,  &
			abs(eval_f32('log2(0.1f);') - log(0.1)/log(2.d0)) < ftol,  &
			abs(eval_f64('log2(0.01);') - log(0.01d0)/log(2.d0)) < tol,  &
			abs(eval_f64('log2(0.1);') - log(0.1d0)/log(2.d0)) < tol,  &
			abs(eval_f64('log2(8.0);') - 3.0) < tol,  &
			abs(eval_f64('log2(32.0);') - 5.0) < tol,  &
			abs(eval_f32('sum(log2([0.01f, 0.1f]));') - sum(log([0.01, 0.1])/log(2.d0)))   < ftol,  &
			abs(eval_f32('sum(log2([0.5f, 0.1f]));') - sum(log([0.5, 0.1])/log(2.d0)))   < ftol,  &
			abs(eval_f32('sum(log2([0.2f, 0.1f]));') - sum(log([0.2, 0.1])/log(2.d0)))   < ftol,  &
			abs(eval_f64('sum(log2([0.01, 0.1]));') - sum(log([0.01d0, 0.1d0])/log(2.d0)))  < tol,  &
			abs(eval_f64('sum(log2([0.5, 0.1]));') - sum(log([0.5d0, 0.1d0])/log(2.d0))) < tol,  &
			abs(eval_f64('sum(log2([0.2, 0.1]));') - sum(log([0.2d0, 0.1d0])/log(2.d0)))  < tol,  &
			abs(eval_f32('sqrt(1.0f);') - sqrt(1.0)) < ftol,  &
			abs(eval_f64('sqrt(4.0);') - sqrt(4.0d0)) < tol,  &
			abs(eval_f32('sum(sqrt([0.2f, 0.1f]));') - sum(sqrt([0.2, 0.1])))   < ftol,  &
			abs(eval_f64('sum(sqrt([0.01, 0.1]));') - sum(sqrt([0.01d0, 0.1d0])))  < tol,  &
			abs(eval_f32('cos(0.0f);') - cos(0.0)) < ftol,  &
			abs(eval_f32('cos(1.0f);') - cos(1.0)) < ftol,  &
			abs(eval_f64('cos(0.0);') - cos(0.d0)) < tol,  &
			abs(eval_f64('cos(1.0);') - cos(1.0d0)) < tol,  &
			abs(eval_f32('sum(cos([0.0f, 1.0f]));') - sum(cos([0.0, 1.0])))   < ftol,  &
			abs(eval_f32('sum(cos([0.5f, 1.0f]));') - sum(cos([0.5, 1.0])))   < ftol,  &
			abs(eval_f32('sum(cos([2.0f, 1.0f]));') - sum(cos([2.0, 1.0])))   < ftol,  &
			abs(eval_f64('sum(cos([0.0, 1.0]));') - sum(cos([0.d0, 1.0d0])))  < tol,  &
			abs(eval_f64('sum(cos([0.5, 1.0]));') - sum(cos([0.5d0, 1.0d0]))) < tol,  &
			abs(eval_f64('sum(cos([2.0, 1.0]));') - sum(cos([2.d0, 1.0d0])))  < tol,  &
			abs(eval_f32('sin(0.0f);') - sin(0.0)) < ftol,  &
			abs(eval_f32('sin(1.0f);') - sin(1.0)) < ftol,  &
			abs(eval_f64('sin(0.0);') - sin(0.d0)) < tol,  &
			abs(eval_f64('sin(1.0);') - sin(1.0d0)) < tol,  &
			abs(eval_f32('sum(sin([0.0f, 1.0f]));') - sum(sin([0.0, 1.0])))   < ftol,  &
			abs(eval_f32('sum(sin([0.5f, 1.0f]));') - sum(sin([0.5, 1.0])))   < ftol,  &
			abs(eval_f32('sum(sin([2.0f, 1.0f]));') - sum(sin([2.0, 1.0])))   < ftol,  &
			abs(eval_f64('sum(sin([0.0, 1.0]));') - sum(sin([0.d0, 1.0d0])))  < tol,  &
			abs(eval_f64('sum(sin([0.5, 1.0]));') - sum(sin([0.5d0, 1.0d0]))) < tol,  &
			abs(eval_f64('sum(sin([2.0, 1.0]));') - sum(sin([2.d0, 1.0d0])))  < tol,  &
			abs(eval_f32('tan(0.0f);') - tan(0.0)) < ftol,  &
			abs(eval_f32('tan(1.0f);') - tan(1.0)) < ftol,  &
			abs(eval_f64('tan(0.0);') - tan(0.d0)) < tol,  &
			abs(eval_f64('tan(1.0);') - tan(1.0d0)) < tol,  &
			abs(eval_f32('sum(tan([0.0f, 1.0f]));') - sum(tan([0.0, 1.0])))   < ftol,  &
			abs(eval_f32('sum(tan([0.5f, 1.0f]));') - sum(tan([0.5, 1.0])))   < ftol,  &
			abs(eval_f32('sum(tan([2.0f, 1.0f]));') - sum(tan([2.0, 1.0])))   < ftol,  &
			abs(eval_f64('sum(tan([0.0, 1.0]));') - sum(tan([0.d0, 1.0d0])))  < tol,  &
			abs(eval_f64('sum(tan([0.5, 1.0]));') - sum(tan([0.5d0, 1.0d0]))) < tol,  &
			abs(eval_f64('sum(tan([2.0, 1.0]));') - sum(tan([2.d0, 1.0d0])))  < tol,  &
			abs(eval_f32('acos(0.0f);') - acos(0.0)) < ftol,  &
			abs(eval_f32('acos(1.0f);') - acos(1.0)) < ftol,  &
			abs(eval_f64('acos(0.0);') - acos(0.d0)) < tol,  &
			abs(eval_f64('acos(1.0);') - acos(1.0d0)) < tol,  &
			abs(eval_f32('sum(acos([0.0f, 0.1f]));') - sum(acos([0.0, 0.1])))   < ftol,  &
			abs(eval_f32('sum(acos([0.5f, 0.1f]));') - sum(acos([0.5, 0.1])))   < ftol,  &
			abs(eval_f32('sum(acos([0.2f, 0.1f]));') - sum(acos([0.2, 0.1])))   < ftol,  &
			abs(eval_f64('sum(acos([0.0, 0.1]));') - sum(acos([0.d0, 0.1d0])))  < tol,  &
			abs(eval_f64('sum(acos([0.5, 0.1]));') - sum(acos([0.5d0, 0.1d0]))) < tol,  &
			abs(eval_f64('sum(acos([0.2, 0.1]));') - sum(acos([0.2d0, 0.1d0])))  < tol,  &
			abs(eval_f32('asin(0.0f);') - asin(0.0)) < ftol,  &
			abs(eval_f32('asin(0.1f);') - asin(0.1)) < ftol,  &
			abs(eval_f64('asin(0.0);') - asin(0.d0)) < tol,  &
			abs(eval_f64('asin(0.1);') - asin(0.1d0)) < tol,  &
			abs(eval_f32('sum(asin([0.0f, 0.1f]));') - sum(asin([0.0, 0.1])))   < ftol,  &
			abs(eval_f32('sum(asin([0.5f, 0.1f]));') - sum(asin([0.5, 0.1])))   < ftol,  &
			abs(eval_f32('sum(asin([0.2f, 0.1f]));') - sum(asin([0.2, 0.1])))   < ftol,  &
			abs(eval_f64('sum(asin([0.0, 0.1]));') - sum(asin([0.d0, 0.1d0])))  < tol,  &
			abs(eval_f64('sum(asin([0.5, 0.1]));') - sum(asin([0.5d0, 0.1d0]))) < tol,  &
			abs(eval_f64('sum(asin([0.2, 0.1]));') - sum(asin([0.2d0, 0.1d0])))  < tol,  &
			abs(eval_f32('atan(0.0f);') - atan(0.0)) < ftol,  &
			abs(eval_f32('atan(1.0f);') - atan(1.0)) < ftol,  &
			abs(eval_f64('atan(0.0);') - atan(0.d0)) < tol,  &
			abs(eval_f64('atan(1.0);') - atan(1.0d0)) < tol,  &
			abs(eval_f32('sum(atan([0.0f, 1.0f]));') - sum(atan([0.0, 1.0])))   < ftol,  &
			abs(eval_f32('sum(atan([0.5f, 1.0f]));') - sum(atan([0.5, 1.0])))   < ftol,  &
			abs(eval_f32('sum(atan([2.0f, 1.0f]));') - sum(atan([2.0, 1.0])))   < ftol,  &
			abs(eval_f64('sum(atan([0.0, 1.0]));') - sum(atan([0.d0, 1.0d0])))  < tol,  &
			abs(eval_f64('sum(atan([0.5, 1.0]));') - sum(atan([0.5d0, 1.0d0]))) < tol,  &
			abs(eval_f64('sum(atan([2.0, 1.0]));') - sum(atan([2.d0, 1.0d0])))  < tol,  &
			abs(eval_f64('sin(0.0);') - 0.d0) < tol, &
			abs(eval_f64('sin('//spi//');') - 0.d0) < tol, &
			abs(eval_f64('sin('//spi//' / 2);') - 1.d0) < tol, &
			abs(eval_f64('sin(-'//spi//' / 2);') - -1.d0) < tol, &
			abs(eval_f64('sin('//spi//' / 6);') - 0.5d0) < tol, &
			abs(eval_f64('sin('//spi//' / 4);') - sqrt(2.d0)/2) < tol, &
			abs(eval_f64('sin('//spi//' / 3);') - sqrt(3.d0)/2) < tol, &
			abs(eval_f64('cos(0.0);')           - 1.0d0) < tol, &
			abs(eval_f64('cos('//spi//' / 6);') - sqrt(3.d0)/2) < tol, &
			abs(eval_f64('cos('//spi//' / 4);') - sqrt(2.d0)/2) < tol, &
			abs(eval_f64('cos('//spi//' / 3);') - 0.5d0       ) < tol, &
			abs(eval_f64('tan(0.0);')           - 0.0d0) < tol, &
			abs(eval_f64('tan('//spi//' / 6);') - sqrt(3.d0)/3) < tol, &
			abs(eval_f64('tan('//spi//' / 4);') - 1.d0        ) < tol, &
			abs(eval_f64('tan('//spi//' / 3);') - sqrt(3.d0)  ) < tol, &
			abs(eval_f64('asin(0.0);') - 0.d0) < tol, &
			abs(eval_f64('asin(0.5);') - pi/6) < tol, &
			abs(eval_f64('asin(2.0**0.5 / 2);') - pi/4) < tol, &
			abs(eval_f64('asin(3.0**0.5 / 2);') - pi/3) < tol, &
			abs(eval_f64('acos(1.0);')           - 0.d0) < tol, &
			abs(eval_f64('acos(3.0**0.5 / 2);') - pi/6) < tol, &
			abs(eval_f64('acos(2.0**0.5 / 2);') - pi/4) < tol, &
			abs(eval_f64('acos(0.5);') - pi/3) < tol, &
			abs(eval_f64('atan(0.0);')           - 0.d0) < tol, &
			abs(eval_f64('atan(3.0**0.5 / 3);') - pi/6) < tol, &
			abs(eval_f64('atan(1.0);') - pi/4) < tol, &
			abs(eval_f64('atan(3.0**0.5);') - pi/3) < tol, &
			abs(eval_f64('sind(0.0);') - 0.d0) < tol, &
			abs(eval_f64('sind(180.0);') - 0.d0) < tol, &
			abs(eval_f64('sind(180.0 / 2);') - 1.d0) < tol, &
			abs(eval_f64('sind(-180.0 / 2);') - -1.d0) < tol, &
			abs(eval_f64('sind(180.0 / 6);') - 0.5d0) < tol, &
			abs(eval_f64('sind(180.0 / 4);') - sqrt(2.d0)/2) < tol, &
			abs(eval_f64('sind(180.0 / 3);') - sqrt(3.d0)/2) < tol, &
			abs(eval_f64('cosd(0.0);')           - 1.0d0) < tol, &
			abs(eval_f64('cosd(180.0 / 6);') - sqrt(3.d0)/2) < tol, &
			abs(eval_f64('cosd(180.0 / 4);') - sqrt(2.d0)/2) < tol, &
			abs(eval_f64('cosd(180.0 / 3);') - 0.5d0       ) < tol, &
			abs(eval_f64('tand(0.0);')           - 0.0d0) < tol, &
			abs(eval_f64('tand(180.0 / 6);') - sqrt(3.d0)/3) < tol, &
			abs(eval_f64('tand(180.0 / 4);') - 1.d0        ) < tol, &
			abs(eval_f64('tand(180.0 / 3);') - sqrt(3.d0)  ) < tol, &
			abs(eval_f32('sum(cosd([0.2f, 0.8f]));') - sum(cosd([0.2, 0.8])))   < ftol,  &
			abs(eval_f64('sum(cosd([0.1, 0.9]));') - sum(cosd([0.1d0, 0.9d0])))  < tol,  &
			abs(eval_f32('sum(sind([0.2f, 0.8f]));') - sum(sind([0.2, 0.8])))   < ftol,  &
			abs(eval_f64('sum(sind([0.1, 0.9]));') - sum(sind([0.1d0, 0.9d0])))  < tol,  &
			abs(eval_f32('sum(tand([0.2f, 0.8f]));') - sum(tand([0.2, 0.8])))   < ftol,  &
			abs(eval_f64('sum(tand([0.1, 0.9]));') - sum(tand([0.1d0, 0.9d0])))  < tol,  &
			abs(eval_f32('sum(acosd([0.2f, 0.8f]));') - sum(acosd([0.2, 0.8])))   < ftol,  &
			abs(eval_f64('sum(acosd([0.1, 0.9]));') - sum(acosd([0.1d0, 0.9d0])))  < tol,  &
			abs(eval_f32('sum(asind([0.2f, 0.8f]));') - sum(asind([0.2, 0.8])))   < ftol,  &
			abs(eval_f64('sum(asind([0.1, 0.9]));') - sum(asind([0.1d0, 0.9d0])))  < tol,  &
			abs(eval_f32('sum(atand([0.2f, 0.8f]));') - sum(atand([0.2, 0.8])))   < ftol,  &
			abs(eval_f64('sum(atand([0.1, 0.9]));') - sum(atand([0.1d0, 0.9d0])))  < tol,  &
			abs(eval_f64('asind(0.0);') - 0.d0) < tol, &
			abs(eval_f64('asind(0.5);') - 180.d0/6) < tol, &
			abs(eval_f64('asind(2.0**0.5 / 2);') - 180.d0/4) < tol, &
			abs(eval_f64('asind(3.0**0.5 / 2);') - 180.d0/3) < tol, &
			abs(eval_f64('acosd(1.0);')           - 0.d0) < tol, &
			abs(eval_f64('acosd(3.0**0.5 / 2);') - 180.d0/6) < tol, &
			abs(eval_f64('acosd(2.0**0.5 / 2);') - 180.d0/4) < tol, &
			abs(eval_f64('acosd(0.5);') - 180.d0/3) < tol, &
			abs(eval_f64('atand(0.0);')           - 0.d0) < tol, &
			abs(eval_f64('atand(3.0**0.5 / 3);') - 180.d0/6) < tol, &
			abs(eval_f64('atand(1.0);') - 180.d0/4) < tol, &
			abs(eval_f64('atand(3.0**0.5);') - 180.d0/3) < tol, &
			eval_i32('min(3, 2);')  == 2,  &
			eval_i32('min(2, 2);')  == 2,  &
			eval_i32('min(2, 3, 4);')  == 2,  &
			eval_i32('min(2, 4, 3);')  == 2,  &
			eval_i32('min(3, 2, 4);')  == 2,  &
			eval_i32('min(3, 4, 2);')  == 2,  &
			eval_i32('min(4, 2, 3);')  == 2,  &
			eval_i32('min(4, 3, 2);')  == 2,  &
			eval_i32('min(3, 2, 2);')  == 2,  &
			eval_i32('min(2, 2, 2);')  == 2,  &
			eval_i32('min(2, 4, 3, 5);')  == 2,  &
			eval_i32('min(5, 2, 3, 4);')  == 2,  &
			eval_i32('min(5, 1, 3, 4);')  == 1,  &
			eval_i32('min(5, 0, 3, 4);')  == 0,  &
			eval('min(4000000000, 3000000000);')  == "3000000000",  &
			eval('min(4000000000, 5000000000);')  == "4000000000",  &
			abs(eval_f32('min(3.0f, 2.0f);') - 2.0) < tol, &
			abs(eval_f32('min(2.0f, 3.0f);') - 2.0) < tol, &
			abs(eval_f32('min(4.0f, 3.0f, 5.0f);') - 3.0) < tol, &
			abs(eval_f32('min(4.0f, 3.0f, -5.0f);') - (-5.0)) < tol, &
			abs(eval_f32('max(3.0f, 2.0f);') - 3.0) < tol, &
			abs(eval_f32('max(2.0f, 3.0f);') - 3.0) < tol, &
			abs(eval_f32('max(4.0f, 3.0f, 5.0f);') - 5.0) < tol, &
			abs(eval_f32('max(4.0f, 3.0f, -5.0f);') - 4.0) < tol, &
			abs(eval_f64('min(3.0, 2.0);') - 2.0) < tol, &
			abs(eval_f64('min(2.0, 3.0);') - 2.0) < tol, &
			eval_i32('max(3, 2);')  == 3,  &
			eval_i32('max(2, 2);')  == 2,  &
			eval_i32('max(2, 3, 4);')  == 4,  &
			eval_i32('max(2, 4, 3);')  == 4,  &
			eval_i32('max(3, 2, 4);')  == 4,  &
			eval_i32('max(3, 4, 2);')  == 4,  &
			eval_i32('max(4, 2, 3);')  == 4,  &
			eval_i32('max(4, 3, 2);')  == 4,  &
			eval_i32('max(3, 2, 2);')  == 3,  &
			eval_i32('max(2, 2, 2);')  == 2,  &
			eval_i32('max(2, 4, 3, 5);')  == 5,  &
			eval_i32('max(5, 2, 3, 4);')  == 5,  &
			eval('max(4000000000, 3000000000);')  == "4000000000",  &
			eval('max(4000000000, 5000000000);')  == "5000000000",  &
			eval_i64('size([0; 5], 0);')  == 5,  &
			eval_i64('size([0; 6, 7], 0);')  == 6,  &
			eval_i64('size([0; 6, 7], 1);')  == 7,  &
			eval_i64('size([0; 6, 7, 8], 2);')  == 8,  &
			eval_i64('size([0.0; 5], 0);')  == 5,  &
			eval_i64('size([0.0; 6, 7], 0);')  == 6,  &
			eval_i64('size([0.0; 6, 7], 1);')  == 7,  &
			eval_i64('size([0.0; 6, 7, 8], 2);')  == 8,  &
			eval_i64('size([0; 5]);')  == 5,  &  ! size() without dim arg
			eval_i64('size([0; 2, 3]);')  == 6,  &
			eval_i64('size([0; 3, 2]);')  == 6,  &
			eval_i32('parse_i32(    "0");')  ==     0,  &
			eval_i32('parse_i32(    "1");')  ==     1,  &
			eval_i32('parse_i32(    "2");')  ==     2,  &
			eval_i32('parse_i32(   "34");')  ==    34,  &
			eval_i32('parse_i32( "1337");')  ==  1337,  &
			eval_i32('parse_i32(   "-1");')  ==    -1,  &
			eval_i32('parse_i32(   "-2");')  ==    -2,  &
			eval_i32('parse_i32(  "-34");')  ==   -34,  &
			eval_i32('parse_i32("-1337");')  == -1337,  &
			eval_i32('parse_i32("12 abc");')  == 12,  &  ! a blank ends the value
			eval_i32('parse_i32("  7  ");')  == 7,  &
			abs(eval_f64('parse_f64("1.5 x");') - 1.5d0) < tol, &
			eval('parse_i64(    "0");')  ==     "0",  &
			eval('parse_i64(    "1");')  ==     "1",  &
			eval('parse_i64(    "2");')  ==     "2",  &
			eval('parse_i64(   "34");')  ==    "34",  &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	tests2 = [ &
			eval('parse_i64( "1337");')  ==  "1337",  &
			eval('parse_i64(   "-1");')  ==    "-1",  &
			eval('parse_i64(   "-2");')  ==    "-2",  &
			eval('parse_i64(  "-34");')  ==   "-34",  &
			eval('parse_i64("-1337");')  == "-1337",  &
			eval('parse_i64("-9123123123");')  == "-9123123123",  &
			eval('parse_i64( "9123123123");')  ==  "9123123123",  &
			abs(eval_f32('parse_f32("6.000000E+00");') - 6.000000E+00) < tol, &
			abs(eval_f32('parse_f32("3.000000E+00");') - 3.000000E+00) < tol, &
			abs(eval_f32('parse_f32("2.000000E+00");') - 2.000000E+00) < tol, &
			abs(eval_f32('parse_f32("-3.000000E+00");') - -3.000000E+00) < tol, &
			abs(eval_f32('parse_f32("-2.000000E+00");') - -2.000000E+00) < tol, &
			abs(eval_f32('parse_f32("3.0");') - 3.000000E+00) < tol, &
			abs(eval_f32('parse_f32("2.0");') - 2.000000E+00) < tol, &
			abs(eval_f32('parse_f32("-3.0");') - -3.000000E+00) < tol, &
			abs(eval_f32('parse_f32("-2.0");') - -2.000000E+00) < tol, &
			abs(eval_f32('parse_f32("3");') - 3.000000E+00) < tol, &
			abs(eval_f32('parse_f32("2");') - 2.000000E+00) < tol, &
			abs(eval_f32('parse_f32("-3");') - -3.000000E+00) < tol, &
			abs(eval_f32('parse_f32("-2");') - -2.000000E+00) < tol, &
			abs(eval_f64('parse_f64("-3.000000E+00");') - (-3.000000d+00)) < tol, &
			abs(eval_f64('parse_f64("-2.000000E+00");') - (-2.000000d+00)) < tol, &
			abs(eval_f64('parse_f64("3.0");') - 3.000000d+00) < tol, &
			abs(eval_f64('parse_f64("2.0");') - 2.000000d+00) < tol, &
			eval_i64('len(     "");')  == 0,  &
			eval_i64('len(    " ");')  == 1,  &
			eval_i64('len(   "  ");')  == 2,  &
			eval_i64('len(  "   ");')  == 3,  &
			eval_i64('len( "    ");')  == 4,  &
			eval_i64('len("     ");')  == 5,  &
			eval_i64('len(    "h");')  == 1,  &
			eval_i64('len(   "ht");')  == 2,  &
			eval_i64('len(  "htn");')  == 3,  &
			eval_i64('len( "htns");')  == 4,  &
			eval_i64('len("htns-");')  == 5,  &
			eval('repeat("a", 2);')  == "aa",  &
			eval('repeat("aBcD ", 3);')  == "aBcD aBcD aBcD ",  &
			eval('repeat(" aBcD", 3);')  == " aBcD aBcD aBcD",  &
			eval('repeat(" ", 4);')  == "    ",  &
			eval('repeat("aBcD", 0);')  == "",  &  ! 0 is empty. negatives crash
			eval('repeat("ab", len("abc"));')  == "ababab",  &  ! i64 ncopies
			eval('repeat("ab", 2''i64);')  == "abab",  &
			eval('repeat("ab", 0''i64);')  == "",  &
			eval('repeat("a", i64(3) * 2);')  == "aaaaaa",  &
			eval('parse_bool("true");')  == "true",  &
			eval('parse_bool("false");')  == "false",  &
			eval('parse_bool("  true");')  == "true",  &
			eval('parse_bool("false  ");')  == "false",  &
			eval('parse_bool("true") and not parse_bool("false");')  == "true",  &

			! parse_<t>(s, &ok) sets ok instead of being a runtime error.  The
			! result is 0 for bad text.  ok is set again by every call
			eval('let ok = false; parse_i32("42", &ok);') == '42', &
			eval('let ok = false; parse_i32("42", &ok); ok;') == 'true', &
			eval('let ok = true; parse_i32("abc", &ok);') == '0', &
			eval('let ok = true; parse_i32("abc", &ok); ok;') == 'false', &
			eval('let ok = true; parse_i32("", &ok); ok;') == 'false', &
			eval('let ok = true; parse_i32("2147483648", &ok); ok;') == 'false', &  ! overflow
			eval('let ok = true; parse_i32("2147483647", &ok); ok;') == 'true', &
			eval('let ok = true; parse_i32("12 abc", &ok); ok;') == 'true', &  ! same as 1-arg
			eval('let ok = true; parse_i32("abc", &ok); parse_i32("7", &ok); ok;') == 'true', &
			eval('let ok = false; parse_i64("2147483648", &ok);') == '2147483648', &
			eval('let ok = false; parse_i64("2147483648", &ok); ok;') == 'true', &
			eval('let ok = true; parse_i64("9223372036854775808", &ok); ok;') == 'false', &
			eval('let ok = true; parse_i64("1.5", &ok); ok;') == 'false', &
			eval('let ok = true; parse_i32("1.5", &ok); ok;') == 'false', &
			eval('let ok = true; parse_i32("1e3", &ok); ok;') == 'false', &
			eval('let ok = true; parse_i32("-", &ok); ok;') == 'false', &
			eval('let ok = true; parse_i32("12x", &ok); ok;') == 'false', &
			eval('let ok = false; parse_i32(" -7 ", &ok); ok;') == 'true', &
			eval('let ok = false; parse_i32("+7", &ok);') == '7', &
			diag_has_code(get_diags('parse_i32("1.5");'), RC_PARSE_I32), &
			abs(eval_f32('let ok = false; parse_f32("1.5", &ok);') - 1.5) < tol, &
			eval('let ok = false; parse_f32("1.5", &ok); ok;') == 'true', &
			eval('let ok = true; parse_f32("1.2e+1e+2", &ok); ok;') == 'false', &
			abs(eval_f64('let ok = false; parse_f64("1.5", &ok);') - 1.5d0) < tol, &
			abs(eval_f64('let ok = false; parse_f64("1.5d2", &ok);') - 150.d0) < tol, &
			abs(eval_f64('let ok = true; parse_f64("1.2e+1e+2", &ok);')) < tol, &
			eval('let ok = true; parse_f64("1.2e+1e+2", &ok); ok;') == 'false', &
			eval('let ok = true; parse_f64("x", &ok); ok;') == 'false', &
			eval('let ok = false; parse_bool("true", &ok); ok;') == 'true', &
			eval('let ok = false; parse_bool("true", &ok);') == 'true', &
			eval('let ok = true; parse_bool("false", &ok);') == 'false', &
			eval('let ok = true; parse_bool("false", &ok); ok;') == 'true', &
			eval('let ok = true; parse_bool("tx", &ok);') == 'false', &
			eval('let ok = true; parse_bool("tx", &ok); ok;') == 'false', &
			eval('let ok = true; parse_bool("t", &ok); ok;') == 'false', &
			eval('fn p(s: str): i32 { let ok = false; let v = parse_i32(s, &ok); ' // &
				'if ok { return v; } return -1; } p("5") + p("x");') == '4', &
			diag_has_code(get_diags('parse_i32("x");'), RC_PARSE_I32), &
			diag_has_code(get_diags('parse_i64("x");'), RC_PARSE_I64), &
			diag_has_code(get_diags('parse_f32("x");'), RC_PARSE_F32), &
			diag_has_code(get_diags('parse_f64("x");'), RC_PARSE_F64), &
			diag_has_code(get_diags('parse_bool("x");'), RC_PARSE_BOOL), &
			diag_has_code(get_diags('let ok = true; parse_i32("1", ok);'), EC_BAD_ARG_VAL), &
			diag_has_code(get_diags('let ok = 1; parse_i32("1", &ok);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let ok = true; parse_f64("1", &ok, &ok);'), EC_TOO_MANY_ARGS), &
			abs(eval_f32('f32(3);') - 3.0) < tol, &
			abs(eval_f32('f32(3) / 2;') - 1.5) < tol, &
			abs(eval_f32('f32(7''i64);') - 7.0) < tol, &
			abs(eval_f32('f32(1.5);') - 1.5) < tol, &
			abs(eval_f32('f32(1.5f);') - 1.5) < tol, &
			abs(eval_f64('f64(3) / 2;') - 1.5d0) < tol, &
			abs(eval_f64('f64(7''i64);') - 7.0d0) < tol, &
			abs(eval_f64('f64(2.5f);') - 2.5d0) < tol, &
			abs(eval_f64('f64(2.5);') - 2.5d0) < tol, &
			eval('f32([1, 2, 3]);')  == "[1.000000E+00, 2.000000E+00, 3.000000E+00]",  &
			eval('f64([1, 2, 3]);')  == &
				"[1.000000000000000E+00, 2.000000000000000E+00, 3.000000000000000E+00]",  &
			eval('f64([1''i64, 2''i64]);')  == "[1.000000000000000E+00, 2.000000000000000E+00]",  &
			eval('f32([1.5, 2.5]);')  == "[1.500000E+00, 2.500000E+00]",  &
			abs(eval_f64('sum(f64([1, 2, 3, 4; 2, 2]));') - 10.0d0) < tol, &
			eval('size(f32([1, 2, 3, 4; 2, 2]), 0);')  == "2",  &
			eval('i32( 0.0);') ==   "0", &
			eval('i32( 1.1);') ==   "1", &
			eval('i32(-1.1);') ==  "-1", &
			eval('i32( 0.0f);') ==   "0", &
			eval('i32( 1.1f);') ==   "1", &
			eval('i32(-1.1f);') ==  "-1", &
			eval('i32(  0);') ==   "0", &
			eval('i32(  1);') ==   "1", &
			eval('i32( -1);') ==  "-1", &
			eval('i32(123);') == "123", &
			eval('i32(432);') == "432", &
			eval('i32("c");') ==  "99", &
			eval('i32("d");') == "100", &
			eval('i32("C");') ==  "67", &
			eval('i32("D");') ==  "68", &
			eval('i32("1");') ==  "49", &
			eval('i32("2");') ==  "50", &
			eval('i32("(");') ==  "40", &
			eval('i32(")");') ==  "41", &
			eval('i32(" ");') ==  "32", &
			eval('i64(" ");') ==  "32", &
			eval('i64("A");') ==  "65", &
			eval('i32([ 0.0, 2.2, 3.3]);') ==  "[0, 2, 3]", &
			eval('i32([ 1.1, 2.2, 3.3]);') ==  "[1, 2, 3]", &
			eval('i32([-1.1, 2.2, 3.3]);') ==  "[-1, 2, 3]", &
			eval('i32([i64( 0), i64(2), i64(3)]);') ==  "[0, 2, 3]", &
			eval('i32([i64( 1), i64(2), i64(3)]);') ==  "[1, 2, 3]", &
			eval('i32([i64(-1), i64(2), i64(3)]);') ==  "[-1, 2, 3]", &
			eval('i32([ 0, 2, 3]);') ==  "[0, 2, 3]", &
			eval('i32([ 1, 2, 3]);') ==  "[1, 2, 3]", &
			eval('i32([-1, 2, 3]);') ==  "[-1, 2, 3]", &
			eval('char(99);') ==  "c", &  ! char() is inverse of i32(), but i32() can also do float-to-int casting
			eval('char(100);') ==  "d", &
			eval('char(67);') ==  "C", &
			eval('char(68);') ==  "D", &
			eval('char(49);') ==  "1", &
			eval('char(50);') ==  "2", &
			eval('char(40);') ==  "(", &
			eval('char(41);') ==  ")", &
			eval('char(32);') ==  " ", &
			eval('i64([ 0.0f, 2.2f, 3.3f]);') ==  "[0, 2, 3]", &
			eval('i64([ 0.0, 2.2, 3.3]);') ==  "[0, 2, 3]", &
			eval('i64([ 1.1, 2.2, 3.3]);') ==  "[1, 2, 3]", &
			eval('i64([-1.1, 2.2, 3.3]);') ==  "[-1, 2, 3]", &
			eval('i64([i64( 0), i64(2), i64(3)]);') ==  "[0, 2, 3]", &
			eval('i64([i64( 1), i64(2), i64(3)]);') ==  "[1, 2, 3]", &
			eval('i64([i64(-1), i64(2), i64(3)]);') ==  "[-1, 2, 3]", &
			eval('i64([ 0, 2, 3]);') ==  "[0, 2, 3]", &
			eval('i64([ 1, 2, 3]);') ==  "[1, 2, 3]", &
			eval('i64([-1, 2, 3]);') ==  "[-1, 2, 3]", &
			eval('i32(["a", "B", " "]);') ==  "[97, 66, 32]", &
			eval('i64(["a", "B", " "]);') ==  "[97, 66, 32]", &
			eval('i32(["A"]);') ==  "[65]", &
			eval('sum(i32(["a", "b", "c", "d"; 2, 2]));') ==  "394", &
			eval('any([true]);') == "true", &
			eval('any([false]);') == "false", &
			eval('any([false, true]);') == "true", &
			eval('any([false, false]);') == "false", &
			eval('all([true]);') == "true", &
			eval('all([false]);') == "false", &
			eval('all([false, true]);') == "false", &
			eval('all([true, true]);') == "true", &
			eval('count([true]);') == "1", &
			eval('count([true, true]);') == "2", &
			eval('count([0: 10] <  4);') == "4", &
			eval('count([0: 10] <  7);') == "7", &
			eval('count([0: 10] < 15);') == "10", &

			! Reductions along a dim.  This is 0-based like size(), the result has
			! one less rank, and a rank-1 array reduces to a scalar
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; sum(m, 0);', quiet) == "[3, 7, 11]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; sum(m, 1);', quiet) == "[9, 12]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; minval(m, 1);', quiet) == "[1, 2]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; maxval(m, 0);', quiet) == "[2, 4, 6]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; product(m, 1);', quiet) == "[15, 48]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; count(m > 2, 0);', quiet) == "[0, 2, 2]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; all(m > 1, 0);', quiet) == "[false, true, true]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; any(m > 5, 1);', quiet) == "[false, true]", &
			eval('sum([1, 2, 3], 0);') == "6", &
			eval('minval([4, 2, 3], 0);') == "2", &
			eval('maxval([4, 2, 3], 0);') == "4", &
			eval('product([4, 2, 3], 0);') == "24", &
			eval('count([true, false, true], 0);') == "2", &
			eval('all([true, true], 0);') == "true", &
			eval('any([false, false], 0);') == "false", &
			eval('sum(i64([1, 2, 3]), 0);') == "6", &
			eval('let m = [1, 2, 3, 4; 2, 2]; sum(i64(m), 1);', quiet) == "[4, 6]", &
			eval('let m = [1.5, 2.5, 3.5, 4.5; 2, 2]; sum(m, 1);', quiet) == &
				"[5.000000000000000E+00, 7.000000000000000E+00]", &
			eval('let m = [1.5f, 2.5f, 3.5f, 4.5f; 2, 2]; minval(m, 0);', quiet) == &
				"[1.500000E+00, 3.500000E+00]", &

			! product/minval/maxval with a mask
			eval('product([1, 2, 3, 4], [true, false, true, true]);') == "12", &
			eval('minval([5, 2, 3, 4], [true, false, true, true]);') == "3", &
			eval('maxval([5, 2, 3, 4], [false, true, true, true]);') == "4", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; product(m, 0, m > 2);', quiet) == "[1, 12, 30]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; minval(m, 1, m > 2);', quiet) == "[3, 4]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; maxval(m, 1, m > 2);', quiet) == "[5, 6]", &
			eval('product([1, 2, 3], [false, false, false]);') == "1", &

			! sum() with a mask, and with both a dim and a mask
			eval('sum([1, 2, 3, 4], [true, false, true, false]);') == "4", &
			eval('sum([1, 2, 3, 4], 0, [true, false, true, false]);') == "4", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; sum(m, m > 2);', quiet) == "18", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; sum(m, 0, m > 2);', quiet) == "[0, 7, 11]", &
			eval('let m = [1, 2, 3, 4, 5, 6; 2, 3]; sum(m, 1, m > 2);', quiet) == "[8, 10]", &
			abs(eval_f64('sum([1.5, 2.5, 3.5], [true, false, true]);') - 5.d0) < tol, &

			! Rank of the result is known at parse time: a dim reduction can be
			! subscripted, chained, and passed on to other fns
			eval('let m = [1, 2, 3, 4; 2, 2]; sum(m, 0)[1];', quiet) == "7", &
			eval('let m = [1, 2, 3, 4; 2, 2]; sum(sum(m, 0), 0);', quiet) == "10", &
			eval('let m = [1, 2, 3, 4; 2, 2]; sum(sum(m, 0) * 2, 0);', quiet) == "20", &
			eval('fn f(a: [i32; :, :]): [i32; :] { return sum(a, 0); } f([1, 2, 3, 4; 2, 2]);', quiet) == "[3, 7]", &
			eval('fn f(a: [i32; :]): i32 { return sum(a, 0); } f([1, 2, 3]);', quiet) == "6", &
			eval('sum([1: 4]);') == "6", &
			eval('sum([2: 4]);') == "5", &
			eval('sum([1: 5]);') == "10", &
			eval('sum([1: 2: 6]);') == "9", &
			eval('sum([7, 3, 15, 1; 2, 2]);') == "26", &
			eval('[sum([0.0f: 3.0f; 4])];') == "[6.000000E+00]", &
			eval('i32([sum([0.0: 3.0; 4])]);') == "[6]", &
			eval('sum(i64([1: 4]));') == "6", &
			eval('product([1: 5]);') == "24", &
			eval('product([2: 5]);') == "24", &
			eval('product(i64([3: 5]));') == "12", &
			abs(eval_f64('product([1.0: 4.0; 4]);') - 24.d0) < tol, &
			abs(eval_f32('product([1.0f: 4.0f; 4]);') - 24.0) < ftol, &
			abs(eval_f64('norm2([3.0, 4.0]);') - 5.d0) < tol, &
			abs(eval_f64('norm2([3.0, 4.0, 12.0]);') - 13.d0) < tol, &
			abs(eval_f32('norm2([3.0f, 4.0f]);') - 5.0) < ftol, &
			abs(eval_f64('norm2([1.0: 6.0; 6]);') - norm2(1.d0 * [(i, i = 1, 6)])) < tol, &
			abs(eval_f64('norm2([1.0,2.0,  3.0,4.0,  5.0,6.0;  2,3]);') - norm2(1.d0 * [(i, i = 1, 6)])) < tol, &
			abs(eval_f32('dot([1.0f, 2.0f], [3.0f, 4.0f]);') - 11.0) < ftol, &
			abs(eval_f64('dot([1.0, 2.0], [3.0, 4.0]);') - 11.d0) < tol, &
			abs(eval_i32('dot([1, 2], [3, 4]);') - 11) == 0, &
			abs(eval_i64('dot(i64([1, 2]), i64([3, 4]));') - 11) == 0, &
			eval('minval([2, 1, 3]);') == '1', &
			eval('minval([2, 4, 3]);') == '2', &
			eval('minval([6, 4, 3]);') == '3', &
			eval('minval(i64([3, 2, 4]));') == '2', &
			abs(eval_f64('minval([3.0, 2.0, 4.0]);') - 2.d0) < tol, &
			abs(eval_f32("minval([3.0'f32, 2.0'f32, 4.0'f32]);") - 2.0) < ftol, &
			eval('maxval(-[3, 2, 4]);') == '-2', &
			eval('maxval(-i64([3, 2, 4]));') == '-2', &
			abs(eval_f64('maxval(-[3.0, 2.0, 4.0]);') - (-2.d0)) < tol, &
			abs(eval_f32("maxval(-[3.0'f32, 2.0'f32, 4.0'f32]);") - (-2.0)) < ftol, &
			eval_i32('min(1, 2);')  == 1,   &

			! std::PI constant
			abs(eval_f64('std::PI;') - pi) < tol, &
			abs(eval_f64('2.0 * std::PI;') - 2.d0 * pi) < tol, &
			abs(eval_f64('sin(std::PI);')) < tol, &
			abs(eval_f64('cos(std::PI);') + 1.d0) < tol, &

			! std::IN/OUT/ERR: standard file handle constants
			interpret('writeln(std::OUT, "hi");') == '', &
			interpret('writeln(std::ERR, "hi");') == '', &
			diag_has_code(get_diags('readln(std::OUT);'),  RC_READLN_NOT_READ_MODE), &
			diag_has_code(get_diags('writeln(std::IN, "x");'), RC_WRITELN_NOT_WRITE_MODE), &
			diag_has_code(get_diags('std::IN = open("f", "r");'), EC_IMMUTABLE_VAR), &

			! std::getenv/std::hasenv
			eval('std::hasenv("SYNTRAN_NONEXISTENT_VAR_XYZ");') == 'false', &
			eval('std::hasenv("PATH");') == 'true', &
			eval('len(std::getenv("PATH")) > 0;') == 'true', &
			diag_has_code(get_diags('std::getenv("SYNTRAN_NONEXISTENT_VAR_XYZ");'), RC_GETENV_UNSET), &
			diag_has_code(get_diags('getenv("PATH");'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('hasenv("PATH");'), EC_STD_ONLY_FN), &

			! std::exists / std::try_open / file handle members
			eval('std::exists("src/tests/test-src/io/test-01.syntran");') == 'true', &
			eval('std::exists("no/such/path/syntran_xyz");') == 'false', &
			eval('std::exists("");') == 'false', &
			diag_has_code(get_diags('exists("x");'), EC_STD_ONLY_FN), &

			! std::read_file.  The exact bytes are in io/test-20.syntran
			eval('len(std::read_file("src/tests/test-src/io/test-01.syntran")) > 0;') == 'true', &
			eval('std::read_file("src/tests/test-src/io/test-01.syntran")[0: 3];') == char(10)//'fn', &
			diag_has_code(get_diags('std::read_file("no/such/path/syntran_xyz");'), RC_OPEN_FILE), &
			diag_has_code(get_diags('std::read_file("src/tests/test-src/io");'), RC_OPEN_FILE), &
			diag_has_code(get_diags('read_file("x");'), EC_STD_ONLY_FN), &

			eval('let f = std::try_open("no/such/path/xyz", "r"); f.is_open;') == 'false', &
			eval('let f = std::try_open("no/such/path/xyz", "r"); f.name;') == 'no/such/path/xyz', &
			diag_has_code(get_diags('std::try_open("x", "q");'), RC_BAD_FILE_MODE), &
			diag_has_code(get_diags('std::try_open("x", "rw");'), RC_FILE_RW_MODE), &
			diag_has_code(get_diags('std::try_open("x", "ra");'), RC_FILE_RW_MODE), &
			diag_has_code(get_diags( &
				'let f = std::try_open("no/such/xyz","r"); readln(f);'), RC_READLN_NOT_OPEN), &
			diag_has_code(get_diags( &
				'let f = std::try_open("no/such/xyz","r"); close(f);'), RC_CLOSE_NOT_OPEN), &
			diag_has_code(get_diags('try_open("x","r");'), EC_STD_ONLY_FN), &

			eval('std::IN.is_open;')  == 'true', &
			eval('std::IN.name;')     == 'stdin', &
			eval('std::IN.eof;')      == 'false', &
			eval('std::OUT.name;')    == 'stdout', &
			eval('std::ERR.is_open;') == 'true', &
			eval('std::IN.name[0];')  == 's', &

			! std::print_trace / std::stack_trace / std::caller: see
			! unit_test_runtime_traces() for the full call-chain coverage
			! (interpret_file() on stacktrace/on-demand.syntran and
			! stacktrace/caller.syntran); just the basics here
			eval('std::print_trace(); 0;') == '0', &
			eval('std::print_trace("x"); 0;') == '0', &
			index(eval('std::stack_trace();'), 'Stack trace:') == 1, &
			index(eval('std::stack_trace();'), 'at <main>') > 0, &
			! At top level there are 0 call frames (only <main>), so even
			! skip=1 already exceeds everything -- header only, no <main>
			! line either; see unit_test_runtime_traces()'s caller.syntran
			! block for skip dropping just the innermost frame
			eval('std::stack_trace(1);') == 'Stack trace:', &
			eval('std::caller();') == '', &
			index(eval('std::caller(0);'), '<main>') == 1, &
			! A negative depth/skip is treated as 0 (rt_skip_frames(),
			! vm_exec.f90), not as out-of-range
			eval('std::caller(-1);') == eval('std::caller(0);'), &
			eval('std::stack_trace(-1);') == eval('std::stack_trace();'), &
			! A call through a fn pointer (OP_CALL_PTR) must show the
			! pointed-to fn's own name ("g"), not the pointer variable's
			! ("f") -- see stacktrace/fnptr.syntran for the R*-error case
			eval('fn g(): str { return std::caller(0); } let f = g; f();') &
				== 'g (<stdin>:1)', &
			diag_has_code(get_diags('print_trace();'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('stack_trace();'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('caller();'), EC_STD_ONLY_FN), &
			! print(), write(), format(), printf(), and writef() are std::-only too
			diag_has_code(get_diags('print("x");'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('let f = open("build/x.txt", "w"); write(f, 1);'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('let s = format("{}", 1);'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('printf("{}", 1);'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('let f = open("build/x.txt", "w"); writef(f, "{}", 1);'), EC_STD_ONLY_FN), &
			! ... so a user can define fns with those names
			eval('fn print(s: str): str { return s + "!"; } print("hi");') == 'hi!', &
			eval('fn write(a: i32): i32 { return a + 1; } write(1);') == '2', &
			eval('fn format(a: i32): i32 { return a * 2; } format(4);') == '8', &
			diag_has_code(get_diags('std::print_trace(1);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let x = std::stack_trace("a");'), EC_BAD_ARG_TYPE), &
			! f32() and f64() only cast numeric types, unlike i32()
			diag_has_code(get_diags('let x = f32("1.5");'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let x = f64(true);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('enum C{A,B} let x = f64(C.B);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let x = f32([true, false]);'), EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags("let x = f32(1'i64);"), EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags('let x = f64([1, 2]);'), EC_BAD_ARG_TYPE), &
			! ... and i32() and i64() reject bool, file, and struct, but not str or enum
			diag_has_code(get_diags('let x = i32(true);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let x = i64(true);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let x = i32([true, false]);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let x = i64([true, false]);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let x = i64(std::OUT);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('struct P{x: i32} let x = i32(P{x = 1});'), EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags('let x = i32("A");'), EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags('let x = i64(["a", "b"]);'), EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags('enum C{A,B} let x = i32(C.B);'), EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags('enum C{A,B} let x = i64([C.A, C.B]);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let x = std::stack_trace(1, 2);'), EC_TOO_MANY_ARGS), &

			! std::type_of() and std::name_of() are strs that the parser makes
			eval('std::type_of(1);') == 'i32', &
			eval('std::type_of([1.0f; 2, 3, 4]);') == '[f32; :, :, :]', &
			eval('struct P{x: f64} let p = P{x = 1.0}; std::type_of(p);') == 'P', &
			eval("fn f(a: str, b: bool): i64 {return 0'i64;} std::type_of(f);") == &
				'fn(str, bool): i64', &
			eval('let n = 0; fn g(): i32 {n += 1; return n;} std::type_of(g()); n;') == &
				'0', &
			eval('let abc = 1; std::name_of(abc);') == 'abc', &
			eval('struct P{x: f64} let p = P{x = 1.0}; std::name_of(p.x);') == 'x', &
			eval('fn f(a: &i32) {} std::name_of(f);') == 'f', &
			eval('struct P{x: f64} std::name_of(P);') == 'P', &
			eval('enum E{A, B} std::name_of(E) + std::name_of(E.B);') == 'EB', &
			eval('use std::*; let y = 2; type_of(y) + name_of(y);') == 'i32y', &
			! ... they're std-only, and type_of() takes a value, not a type
			diag_has_code(get_diags('let y = 2; type_of(y);'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('let y = 2; name_of(y);'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('enum E{A} std::type_of(E);'), EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags('struct P{x: i32} std::type_of(P);'), EC_UNDECLARE_VAR), &
			diag_has_code(get_diags('std::type_of(1, 2);'), EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags('std::name_of();'), EC_BAD_ARG_COUNT), &
			! std::debug() is std-only too, and it takes at least one value
			diag_has_code(get_diags('let y = 2; debug(y);'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('std::debug();'), EC_TOO_FEW_ARGS), &
			diag_has_code(get_diags('fn f() {} std::debug(f());'), EC_VOID_ARG), &
			diag_has_code(get_diags('let y = std::debug(1);'), EC_VOID_ASSIGN), &

			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests1 = tests1(1: size(tests1) - 1)
	tests2 = tests2(1: size(tests2) - 1)
	!print *, "number of "//label//" tests = ", size(tests)

	! Cat sub arrays
	tests = [tests1, tests2]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_intr_fns

!===============================================================================

subroutine unit_test_intr_id_coverage(npass, nfail)

	! Guards against a mangled intrinsic name being registered by
	! declare_intr_fns (intr_fns.f90) without a matching case in
	! intr_id_from_name (bytecode.f90).  A miss there compiles fine and only
	! fails at runtime as `OP_CALL_INTR a=0` (vm_intr.f90's case default);
	! this walks every registered name so the gap shows up as a test
	! failure instead.  This replaces the coverage the AST walker's
	! name-keyed `select case` in eval_fn_call_intr used to provide
	! implicitly, before the walker was removed

	use syntran__types_m,    only: fns_t
	use syntran__intr_fns_m, only: declare_intr_fns
	use syntran__bytecode_m, only: intr_id_from_name

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'intrinsic fn id coverage'

	integer :: i
	type(fns_t) :: fns
	logical, allocatable :: tests(:)
	character(len = :), allocatable :: key

	write(*,*) 'Unit testing '//label//' ...'

	call declare_intr_fns(fns)

	allocate(tests(0))
	do i = 1, fns%capacity
		if (.not. allocated(fns%table(i)%key)) cycle
		key = fns%table(i)%key
		! "std::"-only fns (e.g. "std::args") are registered with the
		! prefix as part of the hash-table key (parse_fn.f90's std::-first
		! lookup), but node%identifier%text -- what intr_id_from_name is
		! actually called with at compile_ctrl.f90:1296 -- never carries
		! the prefix, so strip it here too to match real dispatch
		if (len(key) > 5) then
			if (key(1:5) == "std::") key = key(6:)
		end if
		! The parser replaces a call of these with a str literal, or with
		! println() for debug(), so they never reach the VM and have no id
		if (any(key == [character(len = 7) :: "type_of", "name_of", "debug"])) cycle
		tests = [tests, intr_id_from_name(key) /= 0]
	end do

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_intr_id_coverage

!===============================================================================

subroutine unit_test_comments(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'comments'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret('//;') == '', &
			interpret('// ;')  == '', &
			interpret(' //   ;')  == '', &
			eval('{'//line_feed// &
				'let a = 2;'//line_feed// &
				'a     = 3;'//line_feed// &
				'//a   = 4;'//line_feed// &
				' // a = 5;'//line_feed// &
				'let b = a;}') == '3',     &
			eval('let x = 1337; // set x to thirteen thirty seven')  == '1337' &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_comments

!===============================================================================

subroutine unit_test_blocks(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'block statements'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret('{ let a = 0 ; (a = 10) * a ;}') == '100', &
			!
			eval('{ let a = 0 ; (a = 10) * a; }') == '100', &
			!  eval works the same as interpret for blocks
			!
			eval( &
				'{'// &
				'	let a = 0;'// &
				'	(a = 10) * a;'// &
				'}') == '100', &
			!  since we don't need statement delimiters in blocks, we can
			!  now eval multi-line strings
			!
			interpret('{ let a = 1 ; (a =  9) * a;}') == '81'  &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_blocks

!===============================================================================

subroutine unit_test_if_else(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'if/else statements'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: &
		path = 'src/tests/test-src/if-else-statements/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! TODO: more tests, and some bad syntax tests for interpret_file().
	!
	! Eventually, do something like Immo's AssertDiagnostic() for bad syntax.
	! However, I don't like the idea of having to update tests whenever I decide
	! to edit an error's wording, especially if there are multiple tests that
	! cover each error message.  It could be manageable if there is only 1 test
	! per message, but that limits how thorough the tests can be

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == '2' , &
			interpret_file(path//'test-03.syntran', quiet) == '14', &
			interpret_file(path//'test-04.syntran', quiet) == '12', &
			interpret_file(path//'test-05.syntran', quiet) == '14', &
			interpret_file(path//'test-06.syntran', quiet) == '16', &
			interpret_file(path//'test-07.syntran', quiet) == '16', &
			interpret_file(path//'test-08.syntran', quiet) == '15', &
			interpret_file(path//'test-09.syntran', quiet) == '20', &
			interpret_file(path//'test-10.syntran', quiet) == '18', &
			interpret_file(path//'test-11.syntran', quiet) == '16', &
			interpret_file(path//'test-12.syntran', quiet) == '14', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_if_else

!===============================================================================

subroutine unit_test_if_expr(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'if expressions'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/if-expr/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			eval('let a = if true {1} else {2}; a;') == '1', &
			eval('let a = if false {1} else {2}; a;') == '2', &
			eval('(if 1 > 2 {"a"} else {"b"});') == 'b', &
			eval('let x = 3; let a = if x == 1 {10} else if x == 3 {30} else {0}; a;') == '30', &
			eval('(if true {[1, 2]} else {[3]}) + 1;') == '[2, 3]', &
			! The branch that isn't taken is not evaluated
			eval('let a = [1]; let i = 9; let b = if i < 1 {a[i]} else {-1}; b;') == '-1', &
			eval('let n = 0; let b = if true {0} else {n = 1}; n;') == '0', &
			eval('let n = 0; let b = if false {0} else {n = 1}; n;') == '1', &
			! A struct and a null make an optional
			eval('struct S{v:i32,} let s = S{v=1}; let m = if true {null} else {s}; m == null;') == 'true', &
			eval('struct S{v:i32,} let s = S{v=1}; let m = if true {s} else {null}; m.v;') == '1', &
			! A str is copied out of its variable
			eval('let s = "a"; let t = if true {s} else {"b"}; t += "c"; s + t;') == 'aac', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_if_expr

!===============================================================================

subroutine unit_test_for_1(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'short for loops'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('let sum_ = 0; for x in [0:5] sum_ += x; sum_;', quiet) == '10', &
			eval('let sum_ = 0; for x in [0:6] sum_ += x; sum_;', quiet) == '15', &
			eval('let sum_ = 0; for x in [10:16] sum_ += x; sum_;', quiet) == '75', &
			eval('let sum_ = 0; for x in [5:-1:0] sum_ += x; sum_;', quiet) == '15', &
			eval('let sum_ = 0; for x in [5:-1:-2] sum_ += x; sum_;', quiet) == '14', &
			eval('let sum_ = 0; for x in [0:2:6] sum_ += x; sum_;', quiet) == '6', &
			eval('let sum_ = 0; for x in [0:2:7] sum_ += x; sum_;', quiet) == '12', &
			eval('let sum_ = 0; for x in [0:2:8] sum_ += x; sum_;', quiet) == '12', &
			eval('let sum_ = 0; for x in [0:2:9] sum_ += x; sum_;', quiet) == '20', &
			eval('let sum_ = 0; for x in [5:-2:0] sum_ += x; sum_;', quiet) == '9', &
			eval('let sum_ = 0; for x in [6:-2:0] sum_ += x; sum_;', quiet) == '12', &
			eval('let sum_ = 0; for x in [7:-2:0] sum_ += x; sum_;', quiet) == '16', &
			eval('let sum_ = 0; for x in [8:-2:0] sum_ += x; sum_;', quiet) == '20', &
			eval('let sum_ = 0; for x in [5:-2:-1] sum_ += x; sum_;', quiet) == '9', &
			eval('let sum_ = 0; for x in [6:-2:-1] sum_ += x; sum_;', quiet) == '12', &
			eval('let sum_ = 0; for x in [7:-2:-1] sum_ += x; sum_;', quiet) == '16', &
			eval('let sum_ = 0; for x in [8:-2:-1] sum_ += x; sum_;', quiet) == '20', &
			eval('let sum_ = 0; for x in [5:-2:-2] sum_ += x; sum_;', quiet) == '8', &
			eval('let sum_ = 0; for x in [6:-2:-2] sum_ += x; sum_;', quiet) == '12', &
			eval('let sum_ = 0; for x in [7:-2:-2] sum_ += x; sum_;', quiet) == '15', &
			eval('let sum_ = 0; for x in [8:-2:-2] sum_ += x; sum_;', quiet) == '20', &
			eval('let sum_ = 0; for x in [5:-2:-3] sum_ += x; sum_;', quiet) == '8', &
			eval('let sum_ = 0; for x in [6:-2:-3] sum_ += x; sum_;', quiet) == '10', &
			eval('let sum_ = 0; for x in [7:-2:-3] sum_ += x; sum_;', quiet) == '15', &
			eval('let sum_ = 0; for x in [8:-2:-3] sum_ += x; sum_;', quiet) == '18', &
			eval('let sum_ = i64(0); for x in [0:5] sum_ += x; sum_;', quiet) == '10', &
			eval('let sum_ = i64(0); for x in [0:6] sum_ += x; sum_;', quiet) == '15', &
			eval('let sum_ = i64(0); for x in [10:16] sum_ += x; sum_;', quiet) == '75', &
			eval('let sum_ = i64(0); for x in [5:-1:0] sum_ += x; sum_;', quiet) == '15', &
			eval('let sum_ = i64(0); for x in [5:-1:-2] sum_ += x; sum_;', quiet) == '14', &
			eval('let sum_ = i64(0); for x in [0:2:6] sum_ += x; sum_;', quiet) == '6', &
			eval('let sum_ = i64(0); for x in [i64(0):5] sum_ += x; sum_;', quiet) == '10', &
			eval('let sum_ = i64(0); for x in [i64(0):6] sum_ += x; sum_;', quiet) == '15', &
			eval('let sum_ = i64(0); for x in [i64(10):16] sum_ += x; sum_;', quiet) == '75', &
			eval('let sum_ = i64(0); for x in [i64(5):-1:0] sum_ += x; sum_;', quiet) == '15', &
			eval('let sum_ = i64(0); for x in [i64(5):-1:-2] sum_ += x; sum_;', quiet) == '14', &
			eval('let sum_ = i64(0); for x in [i64(0):2:6] sum_ += x; sum_;', quiet) == '6', &
			eval('let sum_ = 0.0f; for x in [0.0f: 1.0f: 5.0f] sum_ += x; [sum_];', quiet) == '[1.000000E+01]', &  ! [] is poor man's trim()
			eval('let sum_ = 0.0f; for x in [0.0f:1.0f:6.0f] sum_ += x; [sum_];', quiet)   == '[1.500000E+01]', &
			eval('let sum_ = 0.0f; for x in [10.0f:1.0f:16.0f] sum_ += x; [sum_];', quiet) == '[7.500000E+01]', &
			eval('let sum_ = 0.0f; for x in [5.0f:-1.0f:0.0f] sum_ += x; [sum_];', quiet)  == '[1.500000E+01]', &
			eval('let sum_ = 0.0f; for x in [5.0f:-1.0f:-2.0f] sum_ += x; [sum_];', quiet) == '[1.400000E+01]', &
			eval('let sum_ = 0.0f; for x in [0.0f:2.0f:6.0f] sum_ += x; [sum_];', quiet)   == '[6.000000E+00]', &
			eval('let vec = [0:6]; let sum_ = 0; for x in vec sum_ += x; sum_;', quiet) == '15', &
			eval('let vec = [0.0f:1.0f:6.0f]; let sum_ = 0.0f; for x in vec sum_ += x; [sum_];', quiet) == '[1.500000E+01]', &
			eval('let mat = [1,2,3, 4,5,6; 3,2]; let sum_ = 0; for x in mat sum_ += x; sum_;', quiet) == '21', &
			eval('let sum_ = 0.0f; for x in [0.0f: 4.0f; 5] sum_ += x; [sum_];', quiet) == '[1.000000E+01]', &  ! [] is poor man's trim()
			eval('let sum_ = 0.0f; for x in [0.0f: 5.0f; 6] sum_ += x; [sum_];', quiet)   == '[1.500000E+01]', &
			eval('let sum_ = 0.0f; for x in [10.0f: 15.0f; 6] sum_ += x; [sum_];', quiet) == '[7.500000E+01]', &
			eval('let sum_ = 0.0f; for x in [5.0f: 1.0f; 5] sum_ += x; [sum_];', quiet)  == '[1.500000E+01]', &
			eval('let sum_ = 0.0f; for x in [5.0f: -1.0f; 7] sum_ += x; [sum_];', quiet) == '[1.400000E+01]', &
			eval('let sum_ = 0.0f; for x in [0.0f: 4.0f; 3] sum_ += x; [sum_];', quiet)   == '[6.000000E+00]', &
			eval('let sum_ = 0.0f; for x in [0.0f, 4.0f, 2.0f] sum_ += x; [sum_];', quiet)   == '[6.000000E+00]', &
			eval('let sum_ = 0; for x in [4, 0, 2] sum_ += x; sum_;', quiet)   == '6', &
			eval('let sum_ = 0; for x in i32([4, 0, 2]) sum_ += x; sum_;', quiet)   == '6', &
			eval('let sum_ = i64(0); for x in [i64(4), i64(0), i64(2)] sum_ += x; sum_;', quiet)   == '6', &
			eval('let sum_ = 0; for x in [4, 0, 3, 2; 2, 2] sum_ += x; sum_;', quiet)   == '9', &
			eval('let sum_ = i64(0); for x in [i64(4), i64(0), i64(3), i64(2); 2, 2] sum_ += x; sum_;', quiet)   == '9', &
			eval('let sum_ = 0.0f; for x in [4.0f, 0.0f, 3.0f, 2.0f; 2, 2] sum_ += x; [sum_];', quiet)   == '[9.000000E+00]', &
			eval('let sum_ = 0; for x in [42; 5] sum_ += x; sum_;', quiet)   == '210', &
			eval('let sum_ = i64(0); for x in [i64(42); 5] sum_ += x; sum_;', quiet)   == '210', &
			eval('let sum_ = 0.0f; for x in [42.0f; 5] sum_ += x; [sum_];', quiet)   == '[2.100000E+02]', &
			eval('let sum_ = 0; for x in [42; 2, 3] sum_ += x; sum_;', quiet)   == '252', &
			eval('let sum_ = 0; for x in [42; 2, 10, 3] sum_ += x; sum_;', quiet)   == '2520', &
			! P6: native FOR_SETUP with dynamic bounds (size() as ubound, variable lb/ub)
			eval('let v=[0:5]; let s=0; for i in [0:size(v,0)] s+=i; s;', quiet) == '10', &
			eval('let v=[0:5]; let s=0; let n=size(v,0); for i in [0:n] s+=i; s;', quiet) == '10', &
			eval('let mat=[0;3,3]; for i in [0:size(mat,0)] for j in [0:size(mat,1)] mat[i,j]=i+j; mat[2,2];', quiet) == '4', &
			eval('let n=5; let s=0; for i in [0:2:n] s+=i; s;', quiet) == '6', &
			! P5: native expl_array with variable elements
			eval('let a=1; let b=2; let c=3; let v=[a,b,c]; sum(v);', quiet) == '6', &
			eval('let a=1'//achar(39)//'i64; let b=2'//achar(39)//'i64; let v=[a,b]; v[0]+v[1];', quiet) == '3', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_for_1

!===============================================================================

subroutine unit_test_for(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'for loops'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/for-loops/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '0', &
			interpret_file(path//'test-02.syntran', quiet) == '5050', &
			interpret_file(path//'test-03.syntran', quiet) == '1836311903', &
			interpret_file(path//'test-04.syntran', quiet) == '97', &
			interpret_file(path//'test-05.syntran', quiet) == '25', &
			interpret_file(path//'test-06.syntran', quiet) == '25', &
			interpret_file(path//'test-07.syntran', quiet) == '1836311903', &
			interpret_file(path//'test-08.syntran', quiet) == '0', &
			interpret_file(path//'test-09.syntran', quiet) == 'true', &

			! Regression test for a double-free crash: two sequential
			! top-level `for` loops directly over array literals with
			! allocatable-component elements (str here) both land on
			! for_iters(1) in vm_exec.f90's OP_FOR_SETUP (nfor returns to 0
			! between the loops), so the second loop's setup must deep-copy
			! its elem_vals(:) instead of shallow-copying stack slots the
			! first loop's (still-live, dead-but-not-empty) elem_vals
			! aliased -- see value_array_copy() call sites in vm_exec.f90.
			! expl_array kind (plain `[...]` literal):
			eval('let t="";' &
				//'for s in ["ab","cd"] {t=t+s;}' &
				//'for s in ["ef","gh"] {t=t+s;}' &
				//'return t;' &
				, quiet) == 'abcdefgh', &
			! size_array kind (`[..., ...; size]` literal):
			eval('let t="";' &
				//'for s in ["ab","cd"; 2] {t=t+s;}' &
				//'for s in ["ef","gh"; 2] {t=t+s;}' &
				//'return t;' &
				, quiet) == 'abcdefgh', &

			! Pin intentional semantics: array-literal `for` headers now
			! evaluate every element eagerly at loop setup (OP_FOR_SETUP
			! pre-compiles compile_array_expr_slots), not lazily per
			! iteration like the deleted AST walker.  x is read for BOTH
			! elements before the loop body ever runs, so mutating x inside
			! the body no longer affects element 2's value.
			eval('let x=0; let t="";' &
				//'for i in [x, x] { t = t + str(i); x = 9; }' &
				//'return t;' &
				, quiet) == '00', &
			! Corollary: a later element with a side effect is evaluated even
			! if the loop body breaks before reaching that iteration.
			eval('let n=0; fn f():i32 { n += 1; return 1; }' &
				//'for i in [0, f()] { break; }' &
				//'return n;' &
				, quiet) == '1', &

			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_for

!===============================================================================

subroutine unit_test_while(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'while loops'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/while-loops/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '0', &
			interpret_file(path//'test-02.syntran', quiet) == '1', &
			interpret_file(path//'test-03.syntran', quiet) == '5050', &
			interpret_file(path//'test-04.syntran', quiet) == '9973', &
			interpret_file(path//'test-05.syntran', quiet) == '5050', &
			interpret_file(path//'test-06.syntran', quiet) == '0', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_while

!===============================================================================

subroutine unit_test_var_scopes(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'variable scoping'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/var-scopes/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! TODO: more tests

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_var_scopes

!===============================================================================

subroutine unit_test_f32_1(npass, nfail)

	! Simple f32 float tests of arithmetic and comparisons with single-line
	! evaluations

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f32 arithmetic'

	logical, allocatable :: tests(:)

	real, parameter :: tol = 1.e-9

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			abs(eval_f32('1.0f;') - 1) < tol, &
			abs(eval_f32('6.9e1f;') - 6.9e1) < tol, &
			abs(eval_f32('+6.9e1f;') - +6.9e1) < tol, &
			abs(eval_f32('-6.9e1f;') - -6.9e1) < tol, &
			abs(eval_f32('0.333333333f;') - 0.333333333) < tol, &
			abs(eval_f32('1.1f +  2  ;') - (1.1 +  2  )) < tol, &
			abs(eval_f32('1   +  2.1f;') - (1   +  2.1)) < tol, &
			abs(eval_f32('1.1f +  2.1f;') - (1.1 +  2.1)) < tol, &
			abs(eval_f32('1.1f -  2  ;') - (1.1 -  2  )) < tol, &
			abs(eval_f32('1   -  2.1f;') - (1   -  2.1)) < tol, &
			abs(eval_f32('1.1f -  2.1f;') - (1.1 -  2.1)) < tol, &
			abs(eval_f32('1.1f *  2  ;') - (1.1 *  2  )) < tol, &
			abs(eval_f32('1   *  2.1f;') - (1   *  2.1)) < tol, &
			abs(eval_f32('1.1f *  2.1f;') - (1.1 *  2.1)) < tol, &
			abs(eval_f32('1.1f /  2  ;') - (1.1 /  2  )) < tol, &
			abs(eval_f32('1   /  2.1f;') - (1   /  2.1)) < tol, &
			abs(eval_f32('1.1f /  2.1f;') - (1.1 /  2.1)) < tol, &
			abs(eval_f32('1.1f ** 2  ;') - (1.1 ** 2  )) < tol, &
			abs(eval_f32('1   ** 2.1f;') - (1   ** 2.1)) < tol, &
			abs(eval_f32('1.1f ** 2.1f;') - (1.1 ** 2.1)) < tol, &
			abs(eval_f32('1.2e-3f + 4.5e-3f;') - (1.2e-3 + 4.5e-3)) < tol, &
			abs(eval_f32('1.2e-3f+4.5e-3f;') - (1.2e-3+4.5e-3)) < tol, &
			abs(eval_f32('1.2e-3f-4.5e-3f;') - (1.2e-3-4.5e-3)) < tol, &
			abs(eval_f32('1.2e+3f-4.5e+3f;') - (1.2e+3-4.5e+3)) < tol, &
			abs(eval_f32('1.1f + 2.2f + 34;') - (1.1 + 2.2 + 34)) < tol, &
			abs(eval_f32('1 + 2 * 3.3f;') - (1 + 2 * 3.3)) < tol, &
			abs(eval_f32('1 * 2 * 3.6f * 4;') - (1 * 2 * 3.6 * 4)) < tol, &
			abs(eval_f32('73 - 48.0f;') - (73 - 48.0)) < tol, &
			abs(eval_f32('73.1f - 48 - 21;') - (73.1 - 48 - 21)) < tol, &
			abs(eval_f32('24 / 6.3f;') - (24 / 6.3)) < tol, &
			abs(eval_f32('24 / 6 / 2.1f;') - (24 / 6 / 2.1)) < tol, &
			abs(eval_f32('2.0f ** 5;') - (2.0 ** 5)) < tol, &
			abs(eval_f32('3 ** 4.1f;') - (3 ** 4.1)) < tol, &
			abs(eval_f32('1.1f + i64(2);') - (3.1)) < tol, &
			abs(eval_f32('i64(2) + 1.1f;') - (3.1)) < tol, &
			abs(eval_f32('3.43f - 87654345 / 27 + 76 * 234 - 65432 / 63;') &
			       - (3.43 - 87654345 / 27 + 76 * 234 - 65432 / 63)) < tol &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_f32_1

!===============================================================================

subroutine unit_test_f64_1(npass, nfail)

	! Simple f64 float tests of arithmetic and comparisons with single-line
	! evaluations

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f64 arithmetic'

	logical, allocatable :: tests(:)

	real, parameter :: tol = 1.e-12

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			abs(eval_f64('1.0;') - 1) < tol, &
			abs(eval_f64('6.9e1;') - 6.9d1) < tol, &
			abs(eval_f64('+6.9e1;') - +6.9d1) < tol, &
			abs(eval_f64('-6.9e1;') - -6.9d1) < tol, &
			abs(eval_f64('0.333333333;') - 0.333333333d0) < tol, &
			abs(eval_f64('1.1 +  2  ;') - (1.1d0 +  2  )) < tol, &
			abs(eval_f64('1   +  2.1;') - (1   +  2.1d0)) < tol, &
			abs(eval_f64('1.1 +  2.1;') - (1.1d0 +  2.1d0)) < tol, &
			abs(eval_f64('1.1 -  2  ;') - (1.1d0 -  2  )) < tol, &
			abs(eval_f64('1   -  2.1;') - (1   -  2.1d0)) < tol, &
			abs(eval_f64('1.1 -  2.1;') - (1.1d0 -  2.1d0)) < tol, &
			abs(eval_f64('1.1 *  2  ;') - (1.1d0 *  2  )) < tol, &
			abs(eval_f64('1   *  2.1;') - (1   *  2.1d0)) < tol, &
			abs(eval_f64('1.1 *  2.1;') - (1.1d0 *  2.1d0)) < tol, &
			abs(eval_f64('1.1 /  2  ;') - (1.1d0 /  2  )) < tol, &
			abs(eval_f64('1   /  2.1;') - (1   /  2.1d0)) < tol, &
			abs(eval_f64('1.1 /  2.1;') - (1.1d0 /  2.1d0)) < tol, &
			abs(eval_f64('1.1 ** 2  ;') - (1.1d0 ** 2  )) < tol, &
			abs(eval_f64('1   ** 2.1;') - (1   ** 2.1d0)) < tol, &
			abs(eval_f64('1.1 ** 2.1;') - (1.1d0 ** 2.1d0)) < tol, &
			abs(eval_f64('1.2e-3 + 4.5e-3;') - (1.2d-3 + 4.5d-3)) < tol, &
			abs(eval_f64('1.2e-3+4.5e-3;') - (1.2d-3+4.5d-3)) < tol, &
			abs(eval_f64('1.2e-3-4.5e-3;') - (1.2d-3-4.5d-3)) < tol, &
			abs(eval_f64('1.2e+3-4.5e+3;') - (1.2d+3-4.5d+3)) < tol, &
			abs(eval_f64('1.1 + 2.2 + 34;') - (1.1d0 + 2.2d0 + 34)) < tol, &
			abs(eval_f64('1 + 2 * 3.3;') - (1 + 2 * 3.3d0)) < tol, &
			abs(eval_f64('1 * 2 * 3.6 * 4;') - (1 * 2 * 3.6d0 * 4)) < tol, &
			abs(eval_f64('73 - 48.0;') - (73 - 48.0d0)) < tol, &
			abs(eval_f64('73.1 - 48 - 21;') - (73.1d0 - 48 - 21)) < tol, &
			abs(eval_f64('24 / 6.3;') - (24 / 6.3d0)) < tol, &
			abs(eval_f64('24 / 6 / 2.1;') - (24 / 6 / 2.1d0)) < tol, &
			abs(eval_f64('2.0 ** 5;') - (2.0d0 ** 5)) < tol, &
			abs(eval_f64('3 ** 4.1;') - (3 ** 4.1d0)) < tol, &
			abs(eval_f64('1.1 + i64(2);') - (3.1d0)) < tol, &
			abs(eval_f64('i64(2) + 1.1;') - (3.1d0)) < tol, &
			abs(eval_f64('3.43 - 87654345 / 27 + 76 * 234 - 65432 / 63;') &
			       - (3.43d0 - 87654345 / 27 + 76 * 234 - 65432 / 63)) < tol, &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_f64_1

!===============================================================================

subroutine unit_test_f64_mix(npass, nfail)

	! Simple f64 float tests of arithmetic and comparisons with single-line
	! evaluations

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f64 mixed arithmetic'

	logical, allocatable :: tests(:)

	real(kind = 8), parameter :: tol = 1.e-12, ftol = 1.e-9

	write(*,*) 'Unit testing '//label//' ...'

	! There's not much need to test other operators besides `+` because of the
	! way `-`, `*`, `/`, and `**` are generated from templates
	!
	! mod (%) and unary negation are still independent

	tests = &
		[   &
			abs(eval_f64('1.1 + 2.0;') - (3.1d0)) < tol, &
			abs(eval_f64('1.1 + 2  ;') - (3.1d0)) < tol, &
			abs(eval_f64('1.1 + i64(2);') - (3.1d0)) < tol, &
			abs(eval_f64('1   + 2.1;') - (3.1d0)) < tol, &
			abs(eval_f64('i64(1) + 2.1;') - (3.1d0)) < tol, &
			abs(eval_f64('1.2e-3 + 4.5e-3;') - (1.2d-3 + 4.5d-3)) < tol, &
			abs(eval_f64('1.2e-3f + 4.5e-3;') - (1.2e-3 + 4.5d-3)) < tol, &
			abs(eval_f64('1.2e-3 + 4.5e-3f;') - (1.2d-3 + 4.5e-3)) < tol, &
			abs(eval_f64('1.1 + 2.0f;') - (1.1d0 + 2.0e0)) < tol, &
			abs(eval_f64('1.1f + 2.0;') - (1.1e0 + 2.0d0)) < tol, &
			abs(eval_f64('sum([1.1] + [2.0]);') - (3.1d0)) < ftol, &
			abs(eval_f64('sum([1.1f] + [2.0]);') - (1.1e0 + 2.0d0)) < ftol, &
			abs(eval_f64('sum([1.1] + [2.0f]);') - (1.1d0 + 2.0e0)) < ftol, &
			abs(eval_f64('sum([1.1] + [2]);') - (3.1d0)) < ftol, &
			abs(eval_f64('sum([2] + [1.1]);') - (3.1d0)) < ftol, &
			abs(eval_f64('sum(1.1 + [2.0]);') - (3.1d0)) < ftol, &
			abs(eval_f64('sum([1.1] + 2.0);') - (3.1d0)) < ftol, &
			abs(eval_f64('sum(1.1f + [2.0]);') - (1.1e0 + 2.0d0)) < ftol, &
			abs(eval_f64('sum([1.1f] + 2.0);') - (1.1e0 + 2.0d0)) < ftol, &
			abs(eval_f64('sum(1.1 + [2.0f]);') - (1.1d0 + 2.0e0)) < ftol, &
			abs(eval_f64('sum([1.1] + 2.0f);') - (1.1d0 + 2.0e0)) < ftol, &
			abs(eval_f64('sum([1.1] + 2);') - (3.1d0)) < ftol, &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_f64_mix

!===============================================================================

subroutine unit_test_literals(npass, nfail)

	! Hex, octal, and binary literals, use of "_" as numeric separators,
	! explicit type "'" suffixes, ...

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = "literals"

	logical, allocatable :: tests(:)

	double precision, parameter :: tol = 1.e-9

	write(*,*) "Unit testing "//label//" ..."

	tests = &
		[   &
			eval_i32("0x0;") == 0, &
			eval_i32("0x1;") == 1, &
			eval_i32(  "10;") == 5*2, &
			eval_i32("0x10;") == 16, &
			eval_i32("0x1'i32;") == 1, &
			eval_i64("0x1'i64;") == 1, &
			eval_i32("1'i32;") == 1, &
			eval_i64("1'i64;") == 1, &
			abs(eval_f32("1'f32;") - 1.0) < tol, &
			abs(eval_f64("1'f64;") - 1.0d0) < tol, &
			eval_i32("0o0;") == 0, &
			eval_i32("0o1;") == 1, &
			eval_i32("0o10;") == 8, &
			eval_i32("0o10'i32;") == 8, &
			eval_i64("0o10'i64;") == 8, &
			eval_i32("0o377_7777_7777;") == -1, &
			eval_i32("0o377_7777_7776;") == -2, &
			eval    ("0o377_7777_7777'i64;") == "4294967295", &
			eval_i32("0o1234_5670;") == 2739128, &
			eval_i32("0b0;") == 0, &
			eval_i32("0b1;") == 1, &
			eval_i32("0b10;") == 2, &
			eval_i32("0b10'i32;") == 2, &
			eval_i64("0b10'i64;") == 2, &
			eval_i32("0b11111111111111111111111111111111;") == -1, &
			eval_i32("0b11111111111111111111111111111110;") == -2, &
			eval    ("0b11111111111111111111111111111111'i64;") == "4294967295", &
			eval_i32("0b1010_1010;") == 170, &
			eval_i32("0b1111_1111;") == 255, &
			eval_i32("0x_1_;") == 1, &
			eval_i32("0x__1___;") == 1, &
			eval_i32("0xff;") == 255, &
			eval_i32("0xffffffff;")     == -1, &  ! "overflow" is an intended feature
			eval_i32("0xffff_ffff'i32;") == -1, &
			eval_i64("0xffff_ffff'i64;") == int(2, 8) ** 32 - 1, &
			eval    ("0xffff_ffff'i64;") == "4294967295", &
			eval_i32("0xffff_fffe;") == -2, &
			eval_i32("0x10000;") == 65536, &
			eval_i32("0x1_0000;") == 65536, &
			eval_i32("0x1__0000;") == 65536, &
			eval_i32("0x1___0000;") == 65536, &
			eval_i32("0x1____0_0__0___0;") == 65536, &
			! Leading zeros beyond a fixed-width Z/O/B edit descriptor's
			! field used to truncate the value to 0 silently.  c.f.
			! rm_leading_zeros() in utils.f90
			eval_i32("0x0000_0000_0000_0001;") == 1, &
			eval_i32("0o0000_0000_0000_0000_0000_1;") == 1, &
			eval_i32("0b0000_0000_0000_0000_0000_0000_0000_0000_0000_0001;") == 1, &
			eval_i64("0x0000_0000_ffff_ffff'i64;") == int(2, 8) ** 32 - 1, &
			eval_i32("1_000_000;") == 1000000, &
			eval_i32("1_234_567;") == 1234567, &
			abs(eval_f64("1.234_567;") - 1.234567d0) < tol, &
			abs(eval_f64("1._234_567_e3;") - 1234.567d0) < tol, &
			eval_i64("0x1_0000_0000;") == int(2, 8) ** 32, &
			eval_i64("0x1_0000_0001;") == int(2, 8) ** 32 + 1, &
			eval_i32("0x0123;") ==   291, &
			eval_i32("0x4567;") == 17767, &
			eval_i32("0x89ab;") == 35243, &
			eval_i32("0xcdef;") == 52719, &
			eval_i32("0x89AB;") == 35243, &
			eval_i32("0xCDEF;") == 52719, &
			eval_i64("0x0123456789abcdef;") == int(z"0123456789abcdef", 8), &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_literals

!===============================================================================

subroutine unit_test_bitwise(npass, nfail)

	! Bitwise operators: shift, and, xor, etc.

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = "bitwise operators"

	logical, allocatable :: tests(:)

	write(*,*) "Unit testing "//label//" ..."

	tests = &
		[   &
			eval_i32("1 << 0;") == 1, &
			eval_i32("1 << 1;") == 2, &
			eval_i32("1 << 3;") == 8, &
			eval_i32("0x0f << 4;") == 15*16, &
			eval_i32("0x0f << 4;") == eval_i32("0xf0;"), &
			eval_i32("0x00ff << 8;") == eval_i32("0xff00;"), &
			eval_i32("0x00ff00 << 8;") == eval_i32("0xff0000;"), &
			eval_i32("0xff00_0000 << 1;") == eval_i32("0xfe00_0000;"), &
			eval_i32("0xff00_0000 << 4;") == eval_i32("0xf000_0000;"), &
			eval_i32("0xff00_0000 << 8;") == eval_i32("0x0000_0000;"), &
			eval_i32("0b00001011 << 0;") == eval_i32("0b00001011;"), &
			eval_i32("0b00001011 << 1;") == eval_i32("0b00010110;"), &
			eval_i32("0b00001011 << 2;") == eval_i32("0b00101100;"), &
			eval_i32("0b00001011 << 3;") == eval_i32("0b01011000;"), &
			eval_i32("0b00001011 << 4;") == eval_i32("0b10110000;"), &
			eval("1 << [0: 4];") == "[1, 2, 4, 8]", &
			eval("1'i64 << [1: 5];") == "[2, 4, 8, 16]", &
			eval("[0: 4] << 0;") == "[0, 1, 2, 3]", &
			eval("[0: 4] << 2;") == "[0, 4, 8, 12]", &
			eval("[0b1111, 0b0111, 0b0011, 0b0001] << [0: 4];") == "[15, 14, 12, 8]", &
			eval("i64([0b1111, 0b0111, 0b0011, 0b0001]) << [0: 4];") == "[15, 14, 12, 8]", &
			eval("[0b1111, 0b0111, 0b0011, 0b0001] << i64([0: 4]);") == "[15, 14, 12, 8]", &
			eval("i64([0b1111, 0b0111, 0b0011, 0b0001]) << i64([0: 4]);") == "[15, 14, 12, 8]", &
			eval("[1, 2] << 3'i64 == [8, 16];") == "[true, true]", &
			eval("1 << [3'i64, 4'i64] == [8, 16];") == "[true, true]", &
			eval("[1, 2] << [3'i64, 4'i64] == [8, 32];") == "[true, true]", &
			eval("[1] << 31'i64 == [-2147483648];") == "[true]", &
			eval_i32("1024 >> 0;") == 1024, &
			eval_i32("1024 >> 1;") == 512, &
			eval_i32("1024 >> 2;") == 256, &
			eval_i32("1024 >> 3;") == 128, &
			eval_i32("1 >> 1;") == 0, &
			eval_i32("0x00ff00 >> 8;") == eval_i32("0x0000ff;"), &
			eval_i32("0b10110000 >> 0;") == eval_i32("0b10110000;"), &
			eval_i32("0b10110000 >> 1;") == eval_i32("0b01011000;"), &
			eval_i32("0b10110000 >> 2;") == eval_i32("0b00101100;"), &
			eval_i32("0b10110000 >> 3;") == eval_i32("0b00010110;"), &
			eval_i32("0b10110000 >> 4;") == eval_i32("0b00001011;"), &
			eval("1024 >> [0: 4];") == "[1024, 512, 256, 128]", &
			eval("1024'i64 >> [0: 4];") == "[1024, 512, 256, 128]", &
			eval("[2, 4] >> 1'i64 == [1, 2];") == "[true, true]", &
			eval("16 >> [1'i64, 2'i64] == [8, 4];") == "[true, true]", &
			eval("[16, 16] >> [1'i64, 2'i64] == [8, 4];") == "[true, true]", &
			eval_i32("0 ^ 0;") == 0, &
			eval_i32("1 ^ 1;") == 0, &
			eval_i32("255 ^ 255;") == 0, &
			eval_i32("0xff00 ^ 0x00ff;") == eval_i32("0xffff;"), &
			eval("(0xff00 ^ 0x00ff) == 0xffff;") == "true", &
			eval("0xff00 ^ 0x00ff == 0xffff;") == "true", &  ! ^ vs == precedence matches rust, not c
			eval("(0xf00f ^ 0x0ff0) == 0xffff;") == "true", &
			eval("(0b1010 ^ 0b0101) == 0b1111;") == "true", &
			eval("(0b1011 ^ 0b0101) == 0b1110;") == "true", &
			eval("(0b1011'i64 ^ 0b0101'i64) == 0b1110;") == "true", &
			eval("(0b1010 ^ 0b0001) == 0b1011;") == "true", &
			eval("all(([0b1010] ^ 0b0001) == [0b1011]);") == "true", &
			eval("all(([0b1110, 0b1101] ^ 0b1111) == [0b0001, 0b0010]);") == "true", &
			eval("all((i64([0b1110, 0b1101]) ^ 0b1111'i64) == [0b0001, 0b0010]);") == "true", &
			eval("all(([0b1110, 0b1101, 0b1011, 0b0111] ^ 0b1111) == [0b0001, 0b0010, 0b0100, 0b1000]);") == "true", &
			eval("all((0b0000 ^ [0b1110, 0b1101, 0b1011, 0b0111]) == [0b1110, 0b1101, 0b1011, 0b0111]);") == "true", &
			eval("all(([0b1110, 0b1101] ^ [0b1111, 0b0000]) == [0b0001, 0b1101]);") == "true", &
			eval("0xff00 | 0x00ff == 0xffff;") == "true", &
			eval("0xffff | 0x00ff == 0xffff;") == "true", &
			eval("0xffed | 0x00ff == 0xffff;") == "true", &
			eval("0b0110 | 0b1011 == 0b1111;") == "true", &
			eval("0b0110 | 0b1010 == 0b1110;") == "true", &
			eval("0b0110'i64 | 0b1010'i64 == 0b1110;") == "true", &
			eval("all([0b0110] | 0b1010 == [0b1110]);") == "true", &
			eval("all(0b0110 | [0b1010, 0b0101] == [0b1110, 0b0111]);") == "true", &
			eval("all(0b0110'i64 | i64([0b1010, 0b0101]) == [0b1110, 0b0111]);") == "true", &
			eval("0xff00 & 0x00ff == 0x0000;") == "true", &
			eval("0xffff & 0x00ff == 0x00ff;") == "true", &
			eval("0xffed & 0x00ff == 0x00ed;") == "true", &
			eval("0b0110 & 0b1011 == 0b0010;") == "true", &
			eval("0b1110 & 0b1010 == 0b1010;") == "true", &
			eval("0b0110'i64 & 0b1010'i64 == 0b0010;") == "true", &
			eval("all([0b0110] & 0b1010 == [0b0010]);") == "true", &
			eval("all(0b0110 & [0b1010, 0b0101] == [0b0010, 0b0100]);") == "true", &
			eval("all(0b0110'i64 & i64([0b1010, 0b0101]) == [0b0010, 0b0100]);") == "true", &
			eval("!0x0000_f00f == 0xffff_0ff0;") == "true", &
			eval("!0x0f0f_000f_fff0_0fff == 0xf0f0_fff0_000f_f000;") == "true", &
			eval("!-2 ==  1;") == "true", &
			eval("!-1 ==  0;") == "true", &
			eval("!0  == -1;") == "true", &
			eval("!1  == -2;") == "true", &
			eval("!-2'i64 ==  1;") == "true", &
			eval("!-1'i64 ==  0;") == "true", &
			eval("!0'i64  == -1;") == "true", &
			eval("!1'i64  == -2;") == "true", &
			eval("all(![0: 4] == [-1, -2, -3, -4]);") == "true", &
			eval("all(!i64([0: 4]) == [-1, -2, -3, -4]);") == "true", &

			! A shift is in the width of the left operand, whatever the width of
			! the count.  A count of that width or more is 0, and a negative count
			! is masked, which used to abort with -fcheck=all.  An i64 count is
			! truncated to the left operand's width first, like the native backend
			eval("let one = 1; one << 31 == -2147483648;") == "true", &
			eval("let one = 1; one << 32 == 0;") == "true", &
			eval("let one = 1; one << -1 == -2147483648;") == "true", &
			eval("let one = 1; one << -6 == 67108864;") == "true", &
			eval("let one = 1; one << 33'i64 == 0;") == "true", &
			eval("let one = 1; one << 4294967297'i64 == 2;") == "true", &
			eval("let m = -8; m >> 40 == 0;") == "true", &
			eval("let m = -8; m >> 1'i64 == 2147483644;") == "true", &
			eval("let one = 1'i64; one << 64 == 0;") == "true", &
			eval("let one = 1'i64; one << 100'i64 == 0;") == "true", &
			eval("let one = 1'i64; one << -1 == one << 63;") == "true", &
			eval("let one = 1'i64; one >> 64 == 0;") == "true", &
			eval("all([1, 2, 4] << 33 == [0, 0, 0]);") == "true", &
			eval("all([1, 2, 4] << [1, 2, 33] == [2, 8, 0]);") == "true", &
			eval("all(1 << [1, 33, -1] == [2, 0, -2147483647 - 1]);") == "true", &
			eval("let a = 1; a <<= 40; a == 0;") == "true", &
			eval("let a = 16; a >>= 33; a == 0;") == "true", &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_bitwise

!===============================================================================

subroutine unit_test_bit_ass(npass, nfail)

	! Compound assignment with bitwise operators: shift, and, xor, etc.

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = "compound bitwise assignment"

	logical, allocatable :: tests(:)

	write(*,*) "Unit testing "//label//" ..."

	! TODO: test arrays too
	tests = &
		[   &
			eval_i32('let x = 0xff00; x |= 0x00ff; return x;') == 65535, &
			eval_i32('let x = 0xff00; x |= 0x00fe; return x;') == 65534, &
			eval('let x = 0xff00; x |= 0x00fe; return x;') == eval('0xfffe;'), &
			eval('let x = 0x00AD; x |= 0xDE00; return x;') == eval('0xDEAD;'), &
			eval('let x = 0xff00; x &= 0x00ff; return x;') == eval('0x0000;'), &
			eval('let x = 0xBABE; x &= 0xffff; return x;') == eval('0xbabe;'), &
			eval('let x = 0xFFFF; x &= 0xbeaf; return x;') == eval('0xBEAF;'), &
			eval('let x = 0xaaff; x &= 0xffaa; return x;') == eval('0xaaaa;'), &
			eval('let x = 0xff00; x ^= 0x00fe; return x;') == eval('0xfffe;'), &
			eval('let x = 0xff00; x ^= 0xfffe; return x;') == eval('0x00fe;'), &
			eval('let x = 0xffff; x >>= 4; return x;') == eval('0x0fff;'), &
			eval('let x = 0xffff; x <<= 4; return x;') == eval('0xffff0;'), &
			eval('let x = 0xffff; x >>= 8; return x;') == eval('0x00ff;'), &
			eval('let x = 0xffff; x <<= 8; return x;') == eval('0xffff00;'), &
			eval('let x = 0xCAFE; x <<= 16; x |= 0xBABE; return x;') == eval('0xCAFE_BABE;'), &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_bit_ass

!===============================================================================

subroutine unit_test_i64(npass, nfail)

	! Simple i64 integer tests of arithmetic with single-line

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'i64 arithmetic'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	real, parameter :: tol = 1.e-9

	write(*,*) 'Unit testing '//label//' ...'

	! TODO: add tests covering conversion of floats to ints using i32() and
	! i64()

	tests = &
		[   &
			eval('8123123123;') == '8123123123', &
			eval('8123123123 + 7123123123;') == '15246246246', &
			eval('7123123123 + 8123123123;') == '15246246246', &
			eval('8123123123 + 1;')          ==  '8123123124', &
			eval('1 + 8123123123;')          ==  '8123123124', &
			eval('8123123123 - 7123123123;') ==  '1000000000', &
			eval('7123123123 - 8123123123;') == '-1000000000', &
			eval('8123123123 - 1;')          ==  '8123123122', &
			eval('1 - 8123123123;')          == '-8123123122', &
			eval('3000000000 * 3000000000;') == '9000000000000000000', &  ! close to i64 limit. 4 billion squared will overflow
			eval('-3000000000 * 3000000000;') == '-9000000000000000000', &
			eval('3000000000 * -3000000000;') == '-9000000000000000000', &
			eval('3000000000 * 2;') == '6000000000', &
			eval('2 * 3000000000;') == '6000000000', &
			eval('9000000000 / 3000000000;') == '3', &
			eval('6000000000 / 3000000000;') == '2', &
			eval('9000000000 / 3;') == '3000000000', &
			eval('6000000000 / 3;') == '2000000000', &
			eval('3000000000 ** 2;') == '9000000000000000000', &  ! close to i64 limit. 4 billion squared will overflow
			eval('i64(200000) ** 2;') == '40000000000', &
			eval('i64(200001) ** 2;') == '40000400001', &
			eval('i64(200002) ** 2;') == '40000800004', &  ! verified in python
			eval('i64(200000) ** 3;') == '8000000000000000', &
			eval('i64(200001) ** 3;') == '8000120000600001', &
			eval('i64(200002) ** 3;') == '8000240002400008', &
			eval('9000000000 % 2000000000;') == '1000000000', &
			eval('20000000000 % 7000000000;') == '6000000000', &
			eval('20000000001 % 7000000000;') == '6000000001', &
			eval('20000000002 % 7000000000;') == '6000000002', &
			eval('20000000003 % 7000000000;') == '6000000003', &
			eval('20000000000 % 10;') == '0', &
			eval('20000000001 % 10;') == '1', &
			eval('20000000002 % 10;') == '2', &
			eval('20000000003 % 10;') == '3', &
			eval('8123123123 == 8123123123;') == 'true', &
			eval('8123123123 == 8123123124;') == 'false', &
			eval('8123123124 == 8123123123;') == 'false', &
			eval('8123123123 <  8123123124;') == 'true', &
			eval('8123123124 <  8123123123;') == 'false', &
			eval('8123123123 <  8123123123;') == 'false', &
			eval('8123123123 >  8123123124;') == 'false', &
			eval('8123123124 >  8123123123;') == 'true', &
			eval('8123123123 >  8123123123;') == 'false', &
			eval('8123123123 <= 8123123124;') == 'true', &
			eval('8123123124 <= 8123123123;') == 'false', &
			eval('8123123123 <= 8123123123;') == 'true', &
			eval('8123123123 >= 8123123124;') == 'false', &
			eval('8123123124 >= 8123123123;') == 'true', &
			eval('8123123123 >= 8123123123;') == 'true', &
			eval('i64(42   )  == 1337 ;')  == 'false',  &
			eval('i64(31415)  == 31415;')  == 'true' ,  &
			eval('i64(36+7 )  == 43   ;')  == 'true' ,  &
			eval('i64(12   )  == 36/3 ;')  == 'true' ,  &
			eval('i64(12   )  == 36*3 ;')  == 'false',  &
			eval('i64(12   )  != 36*3 ;')  == 'true' ,  &
			eval('i64(12   )  != 36/3 ;')  == 'false',  &
			eval('i64(1337 )  < 1338  ;')  == 'true' ,  &
			eval('i64(1337 )  < 1337  ;')  == 'false',  &
			eval('i64(1337 )  < 1336  ;')  == 'false',  &
			eval('i64(1337 ) <= 1338  ;')  == 'true' ,  &
			eval('i64(1337 ) <= 1337  ;')  == 'true' ,  &
			eval('i64(1337 ) <= 1336  ;')  == 'false',  &
			eval('i64(1337 )  > 1338  ;')  == 'false',  &
			eval('i64(1337 )  > 1337  ;')  == 'false',  &
			eval('i64(1337 )  > 1336  ;')  == 'true' ,  &
			eval('i64(1337 ) >= 1338  ;')  == 'false',  &
			eval('i64(1337 ) >= 1337  ;')  == 'true' ,  &
			eval('i64(1337 ) >= 1336  ;')  == 'true' ,  &
			eval('42    == i64( 1337 );')  == 'false',  &
			eval('31415 == i64( 31415);')  == 'true' ,  &
			eval('36+7  == i64( 43   );')  == 'true' ,  &
			eval('12    == i64( 36/3 );')  == 'true' ,  &
			eval('12    == i64( 36*3 );')  == 'false',  &
			eval('12    != i64( 36*3 );')  == 'true' ,  &
			eval('12    != i64( 36/3 );')  == 'false',  &
			eval('1337  <  i64(1338  );')  == 'true' ,  &
			eval('1337  <  i64(1337  );')  == 'false',  &
			eval('1337  <  i64(1336  );')  == 'false',  &
			eval('1337 <=  i64(1338  );')  == 'true' ,  &
			eval('1337 <=  i64(1337  );')  == 'true' ,  &
			eval('1337 <=  i64(1336  );')  == 'false',  &
			eval('1337  >  i64(1338  );')  == 'false',  &
			eval('1337  >  i64(1337  );')  == 'false',  &
			eval('1337  >  i64(1336  );')  == 'true' ,  &
			eval('1337 >=  i64(1338  );')  == 'false',  &
			eval('1337 >=  i64(1337  );')  == 'true' ,  &
			eval('1337 >=  i64(1336  );')  == 'true' ,  &
			abs(eval_f32('i64(2) * 3.0f;', quiet) - 6.0) < tol, &
			abs(eval_f32('3.0f * i64(2);', quiet) - 6.0) < tol, &
			abs(eval_f32('i64(2) + 3.0f;', quiet) - 5.0) < tol, &
			abs(eval_f32('3.0f + i64(2);', quiet) - 5.0) < tol, &
			abs(eval_f64('i64(2) * 3.0;', quiet) - 6.0d0) < tol, &
			abs(eval_f64('3.0 * i64(2);', quiet) - 6.0d0) < tol, &
			abs(eval_f64('i64(2) + 3.0;', quiet) - 5.0d0) < tol, &
			abs(eval_f64('3.0 + i64(2);', quiet) - 5.0d0) < tol, &
			eval('[8000000000; 3];') == '[8000000000, 8000000000, 8000000000]', &
			eval('[8000000000: 8000000003];') == '[8000000000, 8000000001, 8000000002]', &
			eval('[8000000000: 2: 8000000006];') == '[8000000000, 8000000002, 8000000004]', &
			eval('[1: 1000000000: 4000000000];') == '[1, 1000000001, 2000000001, 3000000001]', & ! span accross i32 limit
			eval('[2147483640: 2147483660];') == &
				'[2147483640, 2147483641, 2147483642, 2147483643, ' &
				//'2147483644, 2147483645, 2147483646, 2147483647, ' &
				//'2147483648, 2147483649, 2147483650, 2147483651, ' &
				//'2147483652, 2147483653, 2147483654, 2147483655, ' &
				//'2147483656, 2147483657, 2147483658, 2147483659]', &
			! Regression: array `=` assignment must preserve the LHS's
			! element type (i32 here) instead of adopting the RHS's (i64),
			! otherwise the value is later read through the wrong (zeroed)
			! type slot.  Was `[0, 0, 0]`
			eval("let aa = [0, 0]; aa = [9'i64, 1'i64]; [[0], aa];") == '[0, 9, 1]', &
			eval("let a = [1.0f, 2.0f]; a = [3.0, 4.0]; a;") == &
				'[3.000000E+00, 4.000000E+00]', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_i64

!===============================================================================

subroutine unit_test_str(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'strings'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! Fortran allows either ' or " for strings.  Syntran requires ".  Both have
	! the same rule that doubling a quote produces a single quote literal

	!print *, 'apostrophe: '''
	!print *, "apostrophe: '"
	!print *, 'quote: "'
	!print *, "quote: """

	! TODO: test array to str conversion, after deciding whether to include brackets or not
	!
	! Note that printing strings does not include quotes, so that's inconsistent
	! with the way that printed arrays currently have brackets

	tests = &
		[   &
			eval('"hello";') == 'hello', &
			eval('"hello ""name""";') == 'hello "name"', &
			eval('"""name"", hello";') == '"name", hello', &
			eval('"hello ""firstname"" ""lastname""";') == 'hello "firstname" "lastname"', &
			eval('"hello ""firstname"" lastname";') == 'hello "firstname" lastname', &
			eval('"two """"quotes""""";') == 'two ""quotes""', &
			eval('"apostrophe: ''";') == 'apostrophe: ''', &
			eval('"hello " + "world";') == 'hello world', &
			eval('"hello " + ("planet " + "earth");') == 'hello planet earth', &
			eval('"testing " + str(1);') == 'testing 1', &
			eval('"testing " + str(true) ;') == 'testing true', &
			eval('"testing " + str(false);') == 'testing false', &
			eval('"testing " + str(1.0f);') == 'testing     1.000000E+00', &
			eval('"testing testing " + str(1) + " " + str(2);') == 'testing testing 1 2', &
			eval('"testing " + str(1, " ", 2, " ", 1, " ", 2);') == 'testing 1 2 1 2', &
			trimw(eval('str(1.0);')) == '1.000000000000000E+00', &
			eval('" " == " "  ;') == 'true', &
			eval('"  " == "  ";') == 'true', &
			eval('"" != " "   ;') == 'true', &
			eval('" " != "	" ;') == 'true', &  ! space .ne. tab
			eval('" " != ""   ;') == 'true', &
			eval('" " != "  " ;') == 'true', &
			eval('"  " != " " ;') == 'true', &
			eval('" a " == " a ";')  == 'true', &
			eval('"a " != " a ";')  == 'true', &
			eval('" a" != " a ";')  == 'true', &
			eval('" a " != "a ";')  == 'true', &
			eval('" a " != " a";')  == 'true', &
			eval('" " == ["", " ", "  "];')  == '[false, true, false]', &
			eval('["", " ", "  "] == " ";')  == '[false, true, false]', &
			eval('["", " ", "  "] == [" ", " ", " "];')  == '[false, true, false]', &

			! String ordering (<, <=, >, >=): lexicographic and length-aware,
			! unlike raw Fortran `<` which blank-pads the shorter operand
			eval('"abc" < "abd";')  == 'true', &
			eval('"abd" < "abc";')  == 'false', &
			eval('"abc" < "abc";')  == 'false', &
			eval('"abc" <= "abc";') == 'true', &
			eval('"abd" > "abc";')  == 'true', &
			eval('"abc" > "abd";')  == 'false', &
			eval('"abc" >= "abc";') == 'true', &
			eval('"ab" < "abc";')   == 'true', &
			eval('"abc" > "ab";')   == 'true', &

			! Padding edge case: shorter string sorts first, unlike raw
			! Fortran `<` which blank-pads and would treat these as equal
			eval('"a" < "a ";')  == 'true', &
			eval('"a " > "a";')  == 'true', &
			eval('"a" <= "a ";') == 'true', &
			eval('"a " >= "a";') == 'true', &
			eval('"a" == "a ";') == 'false', &

			! String array ordering, both directions and array-array
			eval('["a", "b", "c"] < ["b", "b", "a"];') == '[true, false, false]', &
			eval('["a", "b", "c"] < "b";') == '[true, false, false]', &
			eval('"b" > ["a", "b", "c"];') == '[true, false, false]', &
			eval('["a", "b", "c"] <= ["a", "a", "d"];') == '[true, false, true]', &

			eval('"hello world";') == 'hello world', &

			! Raw string literals: r"...", r#"..."#, r##"..."##, etc.
			! Content is taken verbatim -- no doubled-quote escape processing.
			eval('r#"abc"#;') == 'abc', &
			eval('r#" "quotes" "#;') == ' "quotes" ', &
			eval('r##" "#quotes"# "##;') == ' "#quotes"# ', &
			eval('r"raw str";') == 'raw str', &
			eval('r#""#;') == '', &
			eval('r#"a"b"# == "a""b";') == 'true', &
			eval('r#"x"# + "y";') == 'xy', &
			eval('r#"a""b"# == "a""""b";') == 'true'  & ! "" is verbatim in raw strs
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_str

!===============================================================================

subroutine unit_test_raw_str(npass, nfail)

	! File-based tests for raw string literals, covering multi-line content

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'raw str scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/str/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_raw_str

!===============================================================================

subroutine unit_test_substr(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'substrings'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('let s = "hello world"; s[0];', quiet) == 'h', &
			eval('let s = "hello world"; s[1];', quiet) == 'e', &
			eval('let s = "hello world"; s[2];', quiet) == 'l', &
			eval('let s = "hall*"; s[4] = "o"; s;', quiet) == 'hallo', &
			eval('let s = "h*lp"; s[1] = "e"; s;', quiet) == 'help', &
			eval('let s = "hello world"; s[0:2];', quiet) == 'he', &
			eval('let s = "hello world"; s[0:3];', quiet) == 'hel', &
			eval('let s = "hello world"; s[1:3];', quiet) == 'el', &
			eval('let s = "hello world"; s[1:4];', quiet) == 'ell', &
			eval('let s = "hello world"; s[1:5];', quiet) == 'ello', &
			eval('let s = "hello world"; s[1:6];', quiet) == 'ello ', &
			eval('let s = "hello world"; s[6:11];', quiet) == 'world', &
			eval('let s = "hello world"; s[3];', quiet) == 'l', &

			! An index array gathers characters, like `v[[0, 3]]` does for
			! arrays: a literal index array, a variable, i64 elements, a range
			! literal, a repeated index and an empty selection
			eval('let s = "01234567"; s[[0, 3, 5]];', quiet) == '035', &
			eval('let s = "01234567"; let a = [7, 0, 3]; s[a];', quiet) == '703', &
			eval('let s = "01234567"; let a = [1''i64, 6''i64]; s[a];', quiet) == '16', &
			eval('let s = "01234567"; s[[2: 5]];', quiet) == '234', &
			eval('let s = "abcd"; s[[0, 0, 3]];', quiet) == 'aad', &
			eval('let s = "abcd"; let k = 1; s[[k, k + 1]];', quiet) == 'bc', &
			eval('let s = "abcd"; s[[1: 1]];', quiet) == '', &
			eval('fn f(): str { return "abcdef"; } f()[[5, 0]];', quiet) == 'fa', &

			! ... on the char subscript of a str array element, of a slice of
			! one, and on a str struct member
			eval('let v = ["abcd", "efgh"]; v[1, [0, 2]];', quiet) == 'eg', &
			eval('let v = ["abcd", "efgh"]; v[:, [0, 2]];', quiet) == '[ac, eg]', &
			eval('let v = ["abcd", "efgh"]; v[[1, 0], [3, 0]];', quiet) == '[he, da]', &
			eval('struct S{s: str} let x = S{s = "hello"}; x.s[[4, 0]];', quiet) == 'oh', &
			eval('struct S{n: [str; :]} let x = S{n = ["abcd", "efgh"]}; ' &
				//'x.n[:, [0, 2]];', quiet) == '[ac, eg]', &

			! ... and scatters on assignment.  The last write of a repeated
			! index wins
			eval('let s = "abcd"; s[[0, 2]] = "xy"; s;', quiet) == 'xbyd', &
			eval('let s = "abcd"; s[[3, 0]] = "xy"; s;', quiet) == 'ybcx', &
			eval('let s = "abcd"; s[[1, 1]] = "xy"; s;', quiet) == 'aycd', &
			eval('let v = ["abcd", "efgh"]; v[1, [0, 2]] = "xy"; v;', quiet) == '[abcd, xfyh]', &
			eval('let v = ["abcd", "efgh"]; v[:, [0, 2]] = "xy"; v;', quiet) == '[xbyd, xfyh]', &
			eval('struct S{s: str} let x = S{s = "hello"}; x.s[[0, 1]] = "HE"; x.s;', quiet) &
				== 'HEllo', &

			! Index arrays on the element dimension of a str array still select
			! elements, with and without a substring
			eval('let v = ["abcd", "efgh", "ijkl"]; v[[0, 2]];', quiet) == '[abcd, ijkl]', &
			eval('let v = ["abcd", "efgh", "ijkl"]; v[[0, 2], 1:3];', quiet) == '[bc, jk]' &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_substr

!===============================================================================

subroutine unit_test_array_i32_1(npass, nfail)

	! Simple i32 array tests

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'i32 arrays'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! Because test evaluation results are tested by comparing strings, output
	! white space is significant!  Ints are formatted in min width, and array
	! elements are separated by a comma and a single space

	! TODO: test empty arrays.  As of 0.0.13, empty literal arrays cannot be
	! assigned, but this can be worked around with ubound < lbound, e.g.:
	!
	!     let v = [0: -1];
	!     // []

	tests = &
		[   &
			eval('[42];') == '[42]', &
			eval('[-42,1337];') == '[-42, 1337]', &
			eval('[3, 2, 1];') == '[3, 2, 1]', &
			eval('[1: 4];') == '[1, 2, 3]', &
			eval('[1: 2: 5];') == '[1, 3]', &
			eval('[1: 2: 6];') == '[1, 3, 5]', &
			eval('[1: 2: 7];') == '[1, 3, 5]', &
			eval('[1: 2: 8];') == '[1, 3, 5, 7]', &
			eval('[4: 2: 8];') == '[4, 6]', &
			eval('[4: 2: 9];') == '[4, 6, 8]', &
			eval('[4: 2: 10];') == '[4, 6, 8]', &
			eval('[4: 2: 11];') == '[4, 6, 8, 10]', &
			eval('[11: -2: 4];') == '[11, 9, 7, 5]', &
			eval('[10: -2: 4];') == '[10, 8, 6]', &
			eval('[ 9: -2: 4];') == '[9, 7, 5]', &
			eval('[2-3: 6/3 + 3];') == '[-1, 0, 1, 2, 3, 4]', &
			eval('let myArray = [2-3: 6/3 + 3];') == '[-1, 0, 1, 2, 3, 4]', &
			eval('[42; 3];') == '[42, 42, 42]', &
			eval('[1337; 4];') == '[1337, 1337, 1337, 1337]', &
			eval('[[0:3], [10:12]];') == '[0, 1, 2, 10, 11]', &
			eval('[[10:13], [0:2]];') == '[10, 11, 12, 0, 1]', &
			eval('[[10:12], [0:3]];') == '[10, 11, 0, 1, 2]', &
			eval('[[0:3], [10]];') == '[0, 1, 2, 10]', &
			eval('[[5; 2], [0:3], [10]];') == '[5, 5, 0, 1, 2, 10]', &
			eval('[[5; 2], [0:2:6], [10]];') == '[5, 5, 0, 2, 4, 10]', &
			eval('[48-6, 13*100 + 37];') == '[42, 1337]', &

			! Trailing commas in explicit array literals
			eval('[3, 2, 1, ];') == '[3, 2, 1]', &
			eval('[42, ];') == '[42]', &
			eval('[48-6, 13*100 + 37, ];') == '[42, 1337]', &
			eval('sum([1, 2, 3, 4, ; 2, 2]);') == '10', &
			eval('[42; 3, ];') == '[42, 42, 42]'  &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_array_i32_1

!===============================================================================

subroutine unit_test_arr_comp(npass, nfail)

	! Maybe rename this to unit_test_array_cmp?  It's long enough without +, *,
	! etc.

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'array comparisons'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('[0, 0] == 0;') == '[true, true]', &
			eval('[0, 1] == 0;') == '[true, false]', &
			eval('[1, 0] == 0;') == '[false, true]', &
			eval('[1, 1] == 0;') == '[false, false]', &
			eval('0 == [0, 0];') == '[true, true]', &
			eval('0 == [0, 1];') == '[true, false]', &
			eval('0 == [1, 0];') == '[false, true]', &
			eval('0 == [1, 1];') == '[false, false]', &
			eval('[3, 3] == [3, 3];') == '[true, true]', &
			eval('[7, 8] == [7, 8];') == '[true, true]', &
			eval('[7, 8] == [8, 7];') == '[false, false]', &
			eval('[3, 2] == [3, 1];') == '[true, false]', &
			eval('[4, 3] == [1, 3];') == '[false, true]', &
			eval('[5, 6] == [1, 1];') == '[false, false]', &
			eval('"b" == ["a", "b", "c"];') == '[false, true, false]', &
			eval('["a", "b", "c"] == "c";') == '[false, false, true]', &
			eval('["a", "b", "c"] == ["d", "b", "c"];') == '[false, true, true]', &
			eval('[false, false] == false;') == '[true, true]', &
			eval('[false, true]  == false;') == '[true, false]', &
			eval('true == [false, false];') == '[false, false]', &
			eval('true == [false, true] ;') == '[false, true]', &
			eval('[false, false] == [false, true];') == '[true, false]', &
			eval('i64(2) == [i64(0), i64(2), i64(3)];') == '[false, true, false]', &
			eval('[i64(0), i64(2), i64(3)] == i64(3);') == '[false, false, true]', &
			eval('[i64(0), i64(2), i64(3)] == [i64(4), i64(2), i64(3)];') == '[false, true, true]', &
			eval('2.0 == [0.0, 2.0, 3.0];') == '[false, true, false]', &
			eval('[0.0, 2.0, 3.0] == 3.0;') == '[false, false, true]', &
			eval('[0.0, 2.0, 3.0] == [4.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('2.0f == [0.0f, 2.0f, 3.0f];') == '[false, true, false]', &
			eval('[0.0f, 2.0f, 3.0f] == 3.0f;') == '[false, false, true]', &
			eval('[0.0f, 2.0f, 3.0f] == [4.0f, 2.0f, 3.0f];') == '[false, true, true]', &
			eval('2 == [i64(0), i64(2), i64(3)];') == '[false, true, false]', &
			eval('[0, 2, 3] == i64(3);') == '[false, false, true]', &
			eval('[0, 2, 3] == [i64(4), i64(2), i64(3)];') == '[false, true, true]', &
			eval('i64(2) == [0, 2, 3];') == '[false, true, false]', &
			eval('[i64(0), i64(2), i64(3)] == 3;') == '[false, false, true]', &
			eval('[i64(0), i64(2), i64(3)] == [4, 2, 3];') == '[false, true, true]', &
			eval('[0, 0] != 0;') == '[false, false]', &
			eval('[0, 1] != 0;') == '[false, true]', &
			eval('[1, 0] != 0;') == '[true, false]', &
			eval('[1, 1] != 0;') == '[true, true]', &
			eval('0 != [0, 0];') == '[false, false]', &
			eval('0 != [0, 1];') == '[false, true]', &
			eval('0 != [1, 0];') == '[true, false]', &
			eval('0 != [1, 1];') == '[true, true]', &
			eval('[3, 3] != [3, 3];') == '[false, false]', &
			eval('[7, 8] != [7, 8];') == '[false, false]', &
			eval('[7, 8] != [8, 7];') == '[true, true]', &
			eval('[3, 2] != [3, 1];') == '[false, true]', &
			eval('[4, 3] != [1, 3];') == '[true, false]', &
			eval('[5, 6] != [1, 1];') == '[true, true]', &
			eval('"b" != ["a", "b", "c"];') == '[true, false, true]', &
			eval('["a", "b", "c"] != "c";') == '[true, true, false]', &
			eval('["a", "b", "c"] != ["d", "b", "c"];') == '[true, false, false]', &
			eval('[false, false] != false;') == '[false, false]', &
			eval('[false, true]  != false;') == '[false, true]', &
			eval('true != [false, false];') == '[true, true]', &
			eval('true != [false, true] ;') == '[true, false]', &
			eval('[false, false] != [false, true];') == '[false, true]', &
			eval('i64(2) != [i64(0), i64(2), i64(3)];') == '[true, false, true]', &
			eval('[i64(0), i64(2), i64(3)] != i64(3);') == '[true, true, false]', &
			eval('[i64(0), i64(2), i64(3)] != [i64(4), i64(2), i64(3)];') == '[true, false, false]', &
			eval('2.0 != [0.0, 2.0, 3.0];') == '[true, false, true]', &
			eval('[0.0, 2.0, 3.0] != 3.0;') == '[true, true, false]', &
			eval('[0.0, 2.0, 3.0] != [4.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('2 != [i64(0), i64(2), i64(3)];') == '[true, false, true]', &
			eval('[0, 2, 3] != i64(3);') == '[true, true, false]', &
			eval('[0, 2, 3] != [i64(4), i64(2), i64(3)];') == '[true, false, false]', &
			eval('i64(2) != [0, 2, 3];') == '[true, false, true]', &
			eval('[i64(0), i64(2), i64(3)] != 3;') == '[true, true, false]', &
			eval('[i64(0), i64(2), i64(3)] != [4, 2, 3];') == '[true, false, false]', &
			eval('any([0: 5] ==  0);') == 'true', &
			eval('any([0: 5] == -0);') == 'true', &
			eval('any([0: 5] ==  4);') == 'true', &
			eval('any([0: 5] == -1);') == 'false', &
			eval('any([0: 5] ==  5);') == 'false', &
			eval('all([0: 5] ==  0);') == 'false', &
			eval('all([0: 5] ==  4);') == 'false', &
			eval('all([0; 5] ==  0);') == 'true', &
			eval('all([42;5] == 42);') == 'true', &
			eval('all([7, 7, 7] ==  7);') == 'true', &
			eval('all([8, 7, 7] ==  7);') == 'false', &
			eval('all([7, 8, 7] ==  7);') == 'false', &
			eval('all([7, 7, 8] ==  7);') == 'false', &
			eval('[0, 0] > 0;') == '[false, false]', &
			eval('[0, 1] > 0;') == '[false, true]', &
			eval('[1, 0] > 0;') == '[true, false]', &
			eval('[1, 1] > 0;') == '[true, true]', &
			eval('0 > [0, 0];') == '[false, false]', &
			eval('0 > [0, 1];') == '[false, false]', &
			eval('1 > [1, 0];') == '[false, true]', &
			eval('1 > [0, 0];') == '[true, true]', &
			eval('[7, 8] > [8, 7];') == '[false, true]', &
			eval('[3, 2] > [3, 1];') == '[false, true]', &
			eval('[4, 3] > [1, 3];') == '[true, false]', &
			eval('[5, 6] > [1, 1];') == '[true, true]', &
			eval('i64(2) > [i64(0), i64(2), i64(3)];') == '[true, false, false]', &
			eval('[i64(0), i64(2), i64(3)] > i64(0);') == '[false, true, true]', &
			eval('[i64(4), i64(2), i64(3)] > [i64(0), i64(2), i64(3)];') == '[true, false, false]', &
			eval('2.0 > [0.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('[0.0, 2.0, 3.0] > 2.0;') == '[false, false, true]', &
			eval('[4.0, 2.0, 3.0] > [0.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('2.0f > [0.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('[0.0f, 2.0f, 3.0f] > 2.0;') == '[false, false, true]', &
			eval('[4.0f, 2.0f, 3.0f] > [0.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('2.0 > [0.0f, 2.0f, 3.0f];') == '[true, false, false]', &
			eval('[0.0, 2.0, 3.0] > 2.0f;') == '[false, false, true]', &
			eval('[4.0, 2.0, 3.0] > [0.0f, 2.0f, 3.0f];') == '[true, false, false]', &
			eval('2 > [i64(0), i64(2), i64(3)];') == '[true, false, false]', &
			eval('[0, 2, 3] > i64(2);') == '[false, false, true]', &
			eval('[4, 2, 3] > [i64(0), i64(2), i64(3)];') == '[true, false, false]', &
			eval('i64(2) > [0, 2, 3];') == '[true, false, false]', &
			eval('[i64(0), i64(2), i64(3)] > 2;') == '[false, false, true]', &
			eval('[i64(4), i64(2), i64(3)] > [0, 2, 3];') == '[true, false, false]', &
			eval('2 > [0.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('[0, 2, 3] > 2.0;') == '[false, false, true]', &
			eval('[4, 2, 3] > [0.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('2.0 > [0, 2, 3];') == '[true, false, false]', &
			eval('[0.0, 2.0, 3.0] > 2;') == '[false, false, true]', &
			eval('[4.0, 2.0, 3.0] > [0, 2, 3];') == '[true, false, false]', &
			eval('i64(2) > [0.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('[i64(0), i64(2), i64(3)] > 2.0;') == '[false, false, true]', &
			eval('[i64(4), i64(2), i64(3)] > [0.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('2.0 > [i64(0), i64(2), i64(3)];') == '[true, false, false]', &
			eval('[0.0, 2.0, 3.0] > i64(2);') == '[false, false, true]', &
			eval('[4.0, 2.0, 3.0] > [i64(0), i64(2), i64(3)];') == '[true, false, false]', &
			eval('[0, 0] < 1;') == '[true, true]', &
			eval('[0, 1] < 1;') == '[true, false]', &
			eval('[1, 0] < 1;') == '[false, true]', &
			eval('[1, 1] < 1;') == '[false, false]', &
			eval('0 < [0, 0];') == '[false, false]', &
			eval('0 < [0, 1];') == '[false, true]', &
			eval('0 < [1, 0];') == '[true, false]', &
			eval('0 < [1, 1];') == '[true, true]', &
			eval('[7, 8] < [8, 7];') == '[true, false]', &
			eval('[3, 2] < [4, 2];') == '[true, false]', &
			eval('[4, 2] < [1, 3];') == '[false, true]', &
			eval('[5, 6] < [1, 1];') == '[false, false]', &
			eval('i64(2) < [i64(0), i64(2), i64(3)];') == '[false, false, true]', &
			eval('[i64(0), i64(2), i64(3)] < i64(2);') == '[true, false, false]', &
			eval('[i64(4), i64(1), i64(3)] < [i64(0), i64(2), i64(3)];') == '[false, true, false]', &
			eval('2.0 < [0.0, 2.0, 3.0];') == '[false, false, true]', &
			eval('[0.0, 2.0, 3.0] < 2.0;') == '[true, false, false]', &
			eval('[0.0, 2.0, 3.0] < [0.0, 2.1, 3.1];') == '[false, true, true]', &
			eval('2 < [i64(0), i64(2), i64(3)];') == '[false, false, true]', &
			eval('[0, 2, 3] < i64(2);') == '[true, false, false]', &
			eval('[0, 2, 3] < [i64(4), i64(2), i64(3)];') == '[true, false, false]', &
			eval('i64(2) < [0, 2, 3];') == '[false, false, true]', &
			eval('[i64(0), i64(2), i64(3)] < 2;') == '[true, false, false]', &
			eval('[i64(0), i64(2), i64(3)] < [4, 2, 3];') == '[true, false, false]', &
			eval('2 < [0.0, 2.0, 3.0];') == '[false, false, true]', &
			eval('[0, 2, 3] < 2.0;') == '[true, false, false]', &
			eval('[0, 2, 3] < [4.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('2.0 < [0, 2, 3];') == '[false, false, true]', &
			eval('[0.0, 2.0, 3.0] < 2;') == '[true, false, false]', &
			eval('[0.0, 2.0, 3.0] < [4, 2, 3];') == '[true, false, false]', &
			eval('i64(2) < [0.0, 2.0, 3.0];') == '[false, false, true]', &
			eval('[i64(0), i64(2), i64(3)] < 2.0;') == '[true, false, false]', &
			eval('[i64(0), i64(2), i64(3)] < [4.0, 2.0, 3.0];') == '[true, false, false]', &
			eval('2.0 < [i64(0), i64(2), i64(3)];') == '[false, false, true]', &
			eval('[0.0, 2.0, 3.0] < i64(2);') == '[true, false, false]', &
			eval('[0.0, 2.0, 3.0] < [i64(4), i64(2), i64(3)];') == '[true, false, false]', &
			eval('[0, 0] >= 1;') == '[false, false]', &
			eval('[0, 1] >= 1;') == '[false, true]', &
			eval('[1, 0] >= 1;') == '[true, false]', &
			eval('[1, 1] >= 1;') == '[true, true]', &
			eval('0 >= [0, 0];') == '[true, true]', &
			eval('0 >= [0, 1];') == '[true, false]', &
			eval('0 >= [1, 0];') == '[false, true]', &
			eval('0 >= [1, 1];') == '[false, false]', &
			eval('[7, 8] >= [8, 7];') == '[false, true]', &
			eval('[3, 2] >= [4, 2];') == '[false, true]', &
			eval('[4, 2] >= [1, 3];') == '[true, false]', &
			eval('[5, 6] >= [1, 1];') == '[true, true]', &
			eval('i64(2) >= [i64(0), i64(2), i64(3)];') == '[true, true, false]', &
			eval('[i64(0), i64(2), i64(3)] >= i64(2);') == '[false, true, true]', &
			eval('[i64(4), i64(1), i64(3)] >= [i64(0), i64(2), i64(3)];') == '[true, false, true]', &
			eval('2.0 >= [0.0, 2.0, 3.0];') == '[true, true, false]', &
			eval('[0.0, 2.0, 3.0] >= 2.0;') == '[false, true, true]', &
			eval('[0.0, 2.0, 3.0] >= [0.0, 2.1, 3.1];') == '[true, false, false]', &
			eval('2 >= [i64(0), i64(2), i64(3)];') == '[true, true, false]', &
			eval('[0, 2, 3] >= i64(2);') == '[false, true, true]', &
			eval('[0, 2, 3] >= [i64(4), i64(2), i64(3)];') == '[false, true, true]', &
			eval('i64(2) >= [0, 2, 3];') == '[true, true, false]', &
			eval('[i64(0), i64(2), i64(3)] >= 2;') == '[false, true, true]', &
			eval('[i64(0), i64(2), i64(3)] >= [4, 2, 3];') == '[false, true, true]', &
			eval('2 >= [0.0, 2.0, 3.0];') == '[true, true, false]', &
			eval('[0, 2, 3] >= 2.0;') == '[false, true, true]', &
			eval('[0, 2, 3] >= [4.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('2.0 >= [0, 2, 3];') == '[true, true, false]', &
			eval('[0.0, 2.0, 3.0] >= 2;') == '[false, true, true]', &
			eval('[0.0, 2.0, 3.0] >= [4, 2, 3];') == '[false, true, true]', &
			eval('i64(2) >= [0.0, 2.0, 3.0];') == '[true, true, false]', &
			eval('[i64(0), i64(2), i64(3)] >= 2.0;') == '[false, true, true]', &
			eval('[i64(0), i64(2), i64(3)] >= [4.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('2.0 >= [i64(0), i64(2), i64(3)];') == '[true, true, false]', &
			eval('[0.0, 2.0, 3.0] >= i64(2);') == '[false, true, true]', &
			eval('[0.0, 2.0, 3.0] >= [i64(4), i64(2), i64(3)];') == '[false, true, true]', &
			eval('[0, 0] <= 0;') == '[true, true]', &
			eval('[0, 1] <= 0;') == '[true, false]', &
			eval('[1, 0] <= 0;') == '[false, true]', &
			eval('[1, 1] <= 0;') == '[false, false]', &
			eval('0 <= [0, 0];') == '[true, true]', &
			eval('0 <= [0, 1];') == '[true, true]', &
			eval('1 <= [1, 0];') == '[true, false]', &
			eval('1 <= [0, 0];') == '[false, false]', &
			eval('[7, 8] <= [8, 7];') == '[true, false]', &
			eval('[3, 2] <= [3, 1];') == '[true, false]', &
			eval('[4, 3] <= [1, 3];') == '[false, true]', &
			eval('[5, 6] <= [1, 1];') == '[false, false]', &
			eval('i64(2) <= [i64(0), i64(2), i64(3)];') == '[false, true, true]', &
			eval('[i64(0), i64(2), i64(3)] <= i64(0);') == '[true, false, false]', &
			eval('[i64(4), i64(2), i64(3)] <= [i64(0), i64(2), i64(3)];') == '[false, true, true]', &
			eval('2.0 <= [0.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('[0.0, 2.0, 3.0] <= 2.0;') == '[true, true, false]', &
			eval('[4.0, 2.0, 3.0] <= [0.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('2 <= [i64(0), i64(2), i64(3)];') == '[false, true, true]', &
			eval('[0, 2, 3] <= i64(2);') == '[true, true, false]', &
			eval('[4, 2, 3] <= [i64(0), i64(2), i64(3)];') == '[false, true, true]', &
			eval('i64(2) <= [0, 2, 3];') == '[false, true, true]', &
			eval('[i64(0), i64(2), i64(3)] <= 2;') == '[true, true, false]', &
			eval('[i64(4), i64(2), i64(3)] <= [0, 2, 3];') == '[false, true, true]', &
			eval('2 <= [0.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('[0, 2, 3] <= 2.0;') == '[true, true, false]', &
			eval('[4, 2, 3] <= [0.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('2.0 <= [0, 2, 3];') == '[false, true, true]', &
			eval('[0.0, 2.0, 3.0] <= 2;') == '[true, true, false]', &
			eval('[4.0, 2.0, 3.0] <= [0, 2, 3];') == '[false, true, true]', &
			eval('i64(2) <= [0.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('[i64(0), i64(2), i64(3)] <= 2.0;') == '[true, true, false]', &
			eval('[i64(4), i64(2), i64(3)] <= [0.0, 2.0, 3.0];') == '[false, true, true]', &
			eval('2.0 <= [i64(0), i64(2), i64(3)];') == '[false, true, true]', &
			eval('[0.0, 2.0, 3.0] <= i64(2);') == '[true, true, false]', &
			eval('[4.0, 2.0, 3.0] <= [i64(0), i64(2), i64(3)];') == '[false, true, true]', &
			.false. &
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_arr_comp

!===============================================================================

subroutine unit_test_arr_op(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'array arithmetic'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('[0, 1] + 2;') == '[2, 3]', &
			eval('[0, 1, 2] + 3;') == '[3, 4, 5]', &
			eval('[0, 1, 2] + -1;') == '[-1, 0, 1]', &
			eval('[3: 9] + -2;') == '[1, 2, 3, 4, 5, 6]', &
			eval('[3: 2: 9] + -2;') == '[1, 3, 5]', &
			eval('2 + [0, 1];') == '[2, 3]', &
			eval('3 + [0, 1, 2];') == '[3, 4, 5]', &
			eval('-1 + [0, 1, 2];') == '[-1, 0, 1]', &
			eval('-2 + [3: 9];') == '[1, 2, 3, 4, 5, 6]', &
			eval('-2 + [3: 2: 9];') == '[1, 3, 5]', &
			eval('[0, 1] + [1, 2];') == '[1, 3]', &
			eval('[0, 1, 2] + [3, 4, 5];') == '[3, 5, 7]', &
			eval('[0, 1, 2] + [-1, 5, -3];') == '[-1, 6, -1]', &
			eval('[3: 9] + [-3: -1: -9];') == '[0, 0, 0, 0, 0, 0]', &
			eval('[3: 2: 9] + [-2, -3, -4];') == '[1, 2, 3]', &
			eval('all([0: 99] + [99: -1: 0] == 99);') == 'true', &
			eval('i32([0.0f, 1.0f] + 2.0);') == '[2, 3]', &
			eval('i32([0.0, 1.0] + 2.0f);') == '[2, 3]', &
			eval('[0.0f, 1.0f] + 2.0f;') == '[2.000000E+00, 3.000000E+00]', &
			eval('[0.0f, 1.0f, 2.0f] + 3.0f;') == '[3.000000E+00, 4.000000E+00, 5.000000E+00]', &
			eval('[0.0f, 1.0f, 2.0f] + -1.0f;') == '[-1.000000E+00, 0.000000E+00, 1.000000E+00]', &
			eval('[3.0f: 1.0f: 5.1f] + -2.0f;') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('[3.0f: 2.0f: 7.1f] + -2.0f;') == '[1.000000E+00, 3.000000E+00, 5.000000E+00]', &
			eval('2.0f + [0.0f, 1.0f];') == '[2.000000E+00, 3.000000E+00]', &
			eval('3.0f + [0.0f, 1.0f, 2.0f];') == '[3.000000E+00, 4.000000E+00, 5.000000E+00]', &
			eval('-1.0f + [0.0f, 1.0f, 2.0f];') == '[-1.000000E+00, 0.000000E+00, 1.000000E+00]', &
			eval('-2.0f + [3.0f: 1.0f: 5.1f];') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('-2.0f + [3.0f: 2.0f: 7.1f];') == '[1.000000E+00, 3.000000E+00, 5.000000E+00]', &
			eval('[0.0f, 1.0f] + [1.0f, 2.0f];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[0.0f, 1.0f, 2.0f] + [3.0f, 4.0f, 5.0f];') == '[3.000000E+00, 5.000000E+00, 7.000000E+00]', &
			eval('[0.0f, 1.0f, 2.0f] + [-1.0f, 5.0f, -3.0f];') == '[-1.000000E+00, 6.000000E+00, -1.000000E+00]', &
			eval('[3.0f: 1.0f: 5.1f] + [-3.0f: -1.0f: -5.1f];') == '[0.000000E+00, 0.000000E+00, 0.000000E+00]', &
			eval('[3.0f: 2.0f: 7.1f] + [-2.0f, -3.0f, -4.0f];') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('all([0.0: 1.0: 99.1] + [99.0: -1.0: -0.1] == 9.900000E+01);') == 'true', &
			eval('all([0.0f: 1.0f: 99.1f] + [99.0f: -1.0f: -0.1f] == 9.900000E+01f);') == 'true', &
			eval('[0, 1] + 2.0f;') == '[2.000000E+00, 3.000000E+00]', &
			eval('[0, 1, 2] + 3.0f;') == '[3.000000E+00, 4.000000E+00, 5.000000E+00]', &
			eval('[0, 1, 2] + -1.0f;') == '[-1.000000E+00, 0.000000E+00, 1.000000E+00]', &
			eval('[3: 1: 6] + -2.0f;') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('[3: 2: 8] + -2.0f;') == '[1.000000E+00, 3.000000E+00, 5.000000E+00]', &
			eval('2 + [0.0f, 1.0f];') == '[2.000000E+00, 3.000000E+00]', &
			eval('3 + [0.0f, 1.0f, 2.0f];') == '[3.000000E+00, 4.000000E+00, 5.000000E+00]', &
			eval('-1 + [0.0f, 1.0f, 2.0f];') == '[-1.000000E+00, 0.000000E+00, 1.000000E+00]', &
			eval('-2 + [3.0f: 1.0f: 5.1f];') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('-2 + [3.0f: 2.0f: 7.1f];') == '[1.000000E+00, 3.000000E+00, 5.000000E+00]', &
			eval('[0, 1] + [1.0f, 2.0f];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[0, 1, 2] + [3.0f, 4.0f, 5.0f];') == '[3.000000E+00, 5.000000E+00, 7.000000E+00]', &
			eval('[0, 1, 2] + [-1.0f, 5.0f, -3.0f];') == '[-1.000000E+00, 6.000000E+00, -1.000000E+00]', &
			eval('[3: 1: 6] + [-3.0f: -1.0f: -5.1f];') == '[0.000000E+00, 0.000000E+00, 0.000000E+00]', &
			eval('[3: 2: 8] + [-2.0f, -3.0f, -4.0f];') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('all([0: 1: 100] + [99.0f: -1.0f: -0.1f] == 9.900000E+01f);') == 'true', &
			eval('[0.0f, 1.0f] + 2;') == '[2.000000E+00, 3.000000E+00]', &
			eval('[0.0f, 1.0f, 2.0f] + 3;') == '[3.000000E+00, 4.000000E+00, 5.000000E+00]', &
			eval('[0.0f, 1.0f, 2.0f] + -1;') == '[-1.000000E+00, 0.000000E+00, 1.000000E+00]', &
			eval('[3.0f: 1.0f: 5.1f] + -2;') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('[3.0f: 2.0f: 7.1f] + -2;') == '[1.000000E+00, 3.000000E+00, 5.000000E+00]', &
			eval('2.0f + [0, 1];') == '[2.000000E+00, 3.000000E+00]', &
			eval('3.0f + [0, 1, 2];') == '[3.000000E+00, 4.000000E+00, 5.000000E+00]', &
			eval('-1.0f + [0, 1, 2];') == '[-1.000000E+00, 0.000000E+00, 1.000000E+00]', &
			eval('-2.0f + [3: 1: 6];') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('-2.0f + [3: 2: 8];') == '[1.000000E+00, 3.000000E+00, 5.000000E+00]', &
			eval('[0.0f, 1.0f] + [1, 2];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[0.0f, 1.0f, 2.0f] + [3, 4, 5];') == '[3.000000E+00, 5.000000E+00, 7.000000E+00]', &
			eval('[0.0f, 1.0f, 2.0f] + [-1, 5, -3];') == '[-1.000000E+00, 6.000000E+00, -1.000000E+00]', &
			eval('[3.0f: 1.0f: 5.1f] + [-3: -1: -6];') == '[0.000000E+00, 0.000000E+00, 0.000000E+00]', &
			eval('[3.0f: 2.0f: 7.1f] + [-2, -3, -4];') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('all([0.0f: 1.0f: 99.1f] + [99: -1: -1] == 9.900000E+01f);') == 'true', &
			eval('[i64(0), i64(1)] + i64(2);') == '[2, 3]', &
			eval('i64(2) + [i64(0), i64(1)];') == '[2, 3]', &
			eval('[i64(0), i64(1)] + 2;') == '[2, 3]', &
			eval('i64(2) + [0, 1];') == '[2, 3]', &
			eval('[0, 1] + i64(2);') == '[2, 3]', &
			eval('2 + [i64(0), i64(1)];') == '[2, 3]', &
			eval('[i64(0), i64(1)] + 2.0f;') == '[2.000000E+00, 3.000000E+00]', &
			eval('i64(2) + [0.0f, 1.0f];') == '[2.000000E+00, 3.000000E+00]', &
			eval('[0.0f, 1.0f] + i64(2);') == '[2.000000E+00, 3.000000E+00]', &
			eval('2.0f + [i64(0), i64(1)];') == '[2.000000E+00, 3.000000E+00]', &
			eval('[i64(0), i64(1)] + [i64(1), i64(2)];') == '[1, 3]', &
			eval('[0, 1] + [i64(1), i64(2)];') == '[1, 3]', &
			eval('[i64(0), i64(1)] + [1, 2];') == '[1, 3]', &
			eval('[0.0f, 1.0f] + [i64(1), i64(2)];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[i64(0), i64(1)] + [1.0f, 2.0f];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[0, 1] - [-1, -2];') == '[1, 3]', &
			eval('[0, 1] - -2;') == '[2, 3]', &
			eval('2 - [-0, -1];') == '[2, 3]', &
			eval('[0, 1] - -2.0f;') == '[2.000000E+00, 3.000000E+00]', &
			eval('2 - [-0.0f, -1.0f];') == '[2.000000E+00, 3.000000E+00]', &
			eval('[0.0f, 1.0f] - -2;') == '[2.000000E+00, 3.000000E+00]', &
			eval('2.0f - [-0, -1];') == '[2.000000E+00, 3.000000E+00]', &
			eval('[0.0f, 1.0f] - [-1, -2];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[0, 1] - [-1.0f, -2.0f];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[i64(0), i64(1)] - i64(-2);') == '[2, 3]', &
			eval('i64(2) - [i64(-0), i64(-1)];') == '[2, 3]', &
			eval('[i64(0), i64(1)] - -2;') == '[2, 3]', &
			eval('i64(2) - [-0, -1];') == '[2, 3]', &
			eval('[0, 1] - i64(-2);') == '[2, 3]', &
			eval('2 - [i64(-0), i64(-1)];') == '[2, 3]', &
			eval('[i64(0), i64(1)] - -2.0f;') == '[2.000000E+00, 3.000000E+00]', &
			eval('i64(2) - [-0.0f, -1.0f];') == '[2.000000E+00, 3.000000E+00]', &
			eval('[0.0f, 1.0f] - i64(-2);') == '[2.000000E+00, 3.000000E+00]', &
			eval('2.0f - [i64(0), i64(-1)];') == '[2.000000E+00, 3.000000E+00]', &
			eval('[i64(0), i64(1)] - [i64(-1), i64(-2)];') == '[1, 3]', &
			eval('[0, 1] - [i64(-1), i64(-2)];') == '[1, 3]', &
			eval('[i64(0), i64(1)] - [-1, -2];') == '[1, 3]', &
			eval('[0.0f, 1.0f] - [i64(-1), i64(-2)];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[i64(0), i64(1)] - [-1.0f, -2.0f];') == '[1.000000E+00, 3.000000E+00]', &
			eval('[2, 3] * [1, 2];') == '[2, 6]', &
			eval('[2, 3] * 2;') == '[4, 6]', &
			eval('2 * [1, 2];') == '[2, 4]', &
			eval('[1, 2] * 2.0f;') == '[2.000000E+00, 4.000000E+00]', &
			eval('2 * [1.0f, 2.0f];') == '[2.000000E+00, 4.000000E+00]', &
			eval('[1.0f, 2.0f] * 2;') == '[2.000000E+00, 4.000000E+00]', &
			eval('2.0f * [1, 2];') == '[2.000000E+00, 4.000000E+00]', &
			eval('[1.0f, 2.0f] * [1, 2];') == '[1.000000E+00, 4.000000E+00]', &
			eval('[2, 3] * [1.0f, 2.0f];') == '[2.000000E+00, 6.000000E+00]', &
			eval('[i64(2), i64(3)] * i64(2);') == '[4, 6]', &
			eval('i64(2) * [i64(2), i64(3)];') == '[4, 6]', &
			eval('[i64(2), i64(3)] * 2;') == '[4, 6]', &
			eval('i64(2) * [2, 3];') == '[4, 6]', &
			eval('[2, 4] * i64(2);') == '[4, 8]', &
			eval('2 * [i64(3), i64(4)];') == '[6, 8]', &
			eval('[i64(2), i64(3)] * 2.0f;') == '[4.000000E+00, 6.000000E+00]', &
			eval('i64(2) * [2.0f, 3.0f];') == '[4.000000E+00, 6.000000E+00]', &
			eval('[2.0f, 3.0f] * i64(2);') == '[4.000000E+00, 6.000000E+00]', &
			eval('2.0f * [i64(2), i64(3)];') == '[4.000000E+00, 6.000000E+00]', &
			eval('[i64(3), i64(4)] * [i64(1), i64(2)];') == '[3, 8]', &
			eval('[3, 4] * [i64(1), i64(2)];') == '[3, 8]', &
			eval('[i64(3), i64(4)] * [1, 2];') == '[3, 8]', &
			eval('[5.0f, 4.0f] * [i64(1), i64(2)];') == '[5.000000E+00, 8.000000E+00]', &
			eval('[i64(5), i64(4)] * [1.0f, 2.0f];') == '[5.000000E+00, 8.000000E+00]', &
			eval('[2, 3] ** [1, 2];') == '[2, 9]', &
			eval('[2, 3] ** 2;') == '[4, 9]', &
			eval('2 ** [1, 2];') == '[2, 4]', &
			eval('[1, 2] ** 2.0f;') == '[1.000000E+00, 4.000000E+00]', &
			eval('2 ** [1.0f, 2.0f];') == '[2.000000E+00, 4.000000E+00]', &
			eval('[1.0f, 2.0f] ** 2;') == '[1.000000E+00, 4.000000E+00]', &
			eval('2.0f ** [1, 2];') == '[2.000000E+00, 4.000000E+00]', &
			eval('[1.0f, 2.0f] ** [1, 2];') == '[1.000000E+00, 4.000000E+00]', &
			eval('[2, 3] ** [1.0f, 2.0f];') == '[2.000000E+00, 9.000000E+00]', &
			eval('[i64(2), i64(3)] ** i64(2);') == '[4, 9]', &
			eval('i64(2) ** [i64(2), i64(3)];') == '[4, 8]', &
			eval('[i64(2), i64(3)] ** 2;') == '[4, 9]', &
			eval('i64(2) ** [2, 3];') == '[4, 8]', &
			eval('[2, 4] ** i64(2);') == '[4, 16]', &
			eval('2 ** [i64(3), i64(4)];') == '[8, 16]', &
			eval('[i64(2), i64(3)] ** 2.0f;') == '[4.000000E+00, 9.000000E+00]', &
			eval('i64(2) ** [2.0f, 3.0f];') == '[4.000000E+00, 8.000000E+00]', &
			eval('[2.0f, 3.0f] ** i64(2);') == '[4.000000E+00, 9.000000E+00]', &
			eval('2.0f ** [i64(2), i64(3)];') == '[4.000000E+00, 8.000000E+00]', &
			eval('[i64(3), i64(4)] ** [i64(1), i64(2)];') == '[3, 16]', &
			eval('[3, 4] ** [i64(1), i64(2)];') == '[3, 16]', &
			eval('[i64(3), i64(4)] ** [1, 2];') == '[3, 16]', &
			eval('[5.0f, 4.0f] ** [i64(1), i64(2)];') == '[5.000000E+00, 1.600000E+01]', &
			eval('[i64(5), i64(4)] ** [1.0f, 2.0f];') == '[5.000000E+00, 1.600000E+01]', &
			eval('[2, 4] / [1, 2];') == '[2, 2]', &
			eval('[2, 4] / 2;') == '[1, 2]', &
			eval('4 / [1, 2];') == '[4, 2]', &
			eval('[1, 2] / 2.0f;') == '[5.000000E-01, 1.000000E+00]', &
			eval('2 / [1.0f, 2.0f];') == '[2.000000E+00, 1.000000E+00]', &
			eval('[1.0f, 2.0f] / 2;') == '[5.000000E-01, 1.000000E+00]', &
			eval('2.0f / [1, 2];') == '[2.000000E+00, 1.000000E+00]', &
			eval('[1.0f, 2.0f] / [1, 2];') == '[1.000000E+00, 1.000000E+00]', &
			eval('[2, 3] / [1.0f, 2.0f];') == '[2.000000E+00, 1.500000E+00]', &
			eval('[i64(2), i64(4)] / i64(2);') == '[1, 2]', &
			eval('i64(6) / [i64(2), i64(3)];') == '[3, 2]', &
			eval('[i64(2), i64(4)] / 2;') == '[1, 2]', &
			eval('i64(6) / [2, 3];') == '[3, 2]', &
			eval('[2, 4] / i64(2);') == '[1, 2]', &
			eval('2 / [i64(1), i64(2)];') == '[2, 1]', &
			eval('[i64(2), i64(3)] / 2.0f;') == '[1.000000E+00, 1.500000E+00]', &
			eval('i64(3) / [2.0f, 3.0f];') == '[1.500000E+00, 1.000000E+00]', &
			eval('[2.0f, 3.0f] / i64(2);') == '[1.000000E+00, 1.500000E+00]', &
			eval('3.0f / [i64(2), i64(3)];') == '[1.500000E+00, 1.000000E+00]', &
			eval('[i64(3), i64(4)] / [i64(1), i64(2)];') == '[3, 2]', &
			eval('[3, 4] / [i64(1), i64(2)];') == '[3, 2]', &
			eval('[i64(3), i64(4)] / [1, 2];') == '[3, 2]', &
			eval('[5.0f, 4.0f] / [i64(1), i64(2)];') == '[5.000000E+00, 2.000000E+00]', &
			eval('[i64(5), i64(4)] / [1.0f, 2.0f];') == '[5.000000E+00, 2.000000E+00]', &
			eval('[2, 4] % [1, 2];') == '[0, 0]', &
			eval('[2, 4] % 3;') == '[2, 1]', &
			eval('4 % [2, 3];') == '[0, 1]', &
			eval('[1, 2] % 2.0f;') == '[1.000000E+00, 0.000000E+00]', &
			eval('2 % [3.0f, 2.0f];') == '[2.000000E+00, 0.000000E+00]', &
			eval('[4.0f, 5.0f] % 3;') == '[1.000000E+00, 2.000000E+00]', &
			eval('[4.0f, 5.0f] % 3.0f;') == '[1.000000E+00, 2.000000E+00]', &
			eval('i32([4.0f, 5.0f] % 3.0f);') == '[1, 2]', &
			eval('i32([4.0f, 5.0f] % 3.0);') == '[1, 2]', &
			eval('i32([4.0, 5.0] % 3.0f);') == '[1, 2]', &
			eval('i32([3.0f, 4.0f] % [2.0, 3.0]);') == '[1, 1]', &
			eval('i32([3.0, 4.0] % [2.0f, 3.0f]);') == '[1, 1]', &
			eval('i32(3.0 % [2.0f, 3.0f]);') == '[1, 0]', &
			eval('i32(3.0f % [2.0, 3.0]);') == '[1, 0]', &
			eval('2.0f % [2, 3];') == '[0.000000E+00, 2.000000E+00]', &
			eval('[3.0f, 4.0f] % [2, 3];') == '[1.000000E+00, 1.000000E+00]', &
			eval('[2, 3] % [1.0f, 2.0f];') == '[0.000000E+00, 1.000000E+00]', &
			eval('[i64(3), i64(4)] % i64(2);') == '[1, 0]', &
			eval('i64(5) % [i64(2), i64(3)];') == '[1, 2]', &
			eval('[i64(3), i64(4)] % 2;') == '[1, 0]', &
			eval('i64(5) % [2, 3];') == '[1, 2]', &
			eval('[3, 4] % i64(2);') == '[1, 0]', &
			eval('3 % [i64(2), i64(3)];') == '[1, 0]', &
			eval('[i64(2), i64(3)] % 2.0f;') == '[0.000000E+00, 1.000000E+00]', &
			eval('i64(3) % [2.0f, 3.0f];') == '[1.000000E+00, 0.000000E+00]', &
			eval('[2.0f, 3.0f] % i64(2);') == '[0.000000E+00, 1.000000E+00]', &
			eval('3.0f % [i64(2), i64(3)];') == '[1.000000E+00, 0.000000E+00]', &
			eval('[i64(3), i64(5)] % [i64(2), i64(3)];') == '[1, 2]', &
			eval('[3, 5] % [i64(2), i64(3)];') == '[1, 2]', &
			eval('[i64(3), i64(5)] % [2, 3];') == '[1, 2]', &
			eval('[3.0f, 5.0f] % [i64(2), i64(3)];') == '[1.000000E+00, 2.000000E+00]', &
			eval('[i64(3), i64(5)] % [2.0f, 3.0f];') == '[1.000000E+00, 2.000000E+00]', &
			eval('[true, false] and [true, true];') == '[true, false]', &
			eval('[true, false] and true;') == '[true, false]', &
			eval('true and [false, true];') == '[false, true]', &
			eval('[true, false] or [true, false];') == '[true, false]', &
			eval('[true, false] or true;') == '[true, true]', &
			eval('false or [false, true];') == '[false, true]', &
			eval('not [true, false];') == '[false, true]', &
			eval('not [false, true];') == '[true, false]', &
			eval('-[1.0f, 2.0f];') == '[-1.000000E+00, -2.000000E+00]', &
			eval('-[0, 1];') == '[0, -1]', &
			eval('-[i64(0), i64(1)];') == '[0, -1]', &
			eval('[0.0f, 1.0f];') == '[0.000000E+00, 1.000000E+00]', &
			eval('[0, 1];') == '[0, 1]', &
			eval('[i64(0), i64(1)];') == '[0, 1]', &
			.false. &
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_arr_op

!===============================================================================

subroutine unit_test_rhs_slc_1(npass, nfail)

	! Simple array slicing tests

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'rhs array slicing'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('let v = [0: 10]; v[0: 4];', quiet) == '[0, 1, 2, 3]', &
			eval('let v = [0: 10]; v[2: 5];', quiet) == '[2, 3, 4]', &
			eval('let v = [0: 10]; let u = v[2: 5]; u[0];', quiet) == '2', &
			eval('let v = [0: 10]; let u = v[2: 5]; u;', quiet) == '[2, 3, 4]', &
			eval('let v = [0: 10]; let u = v[0:2:10]; u;', quiet) == '[0, 2, 4, 6, 8]', &
			eval('let v = [0: 10]; let u = v[1:2:10]; u;', quiet) == '[1, 3, 5, 7, 9]', &
			eval('let v = [0: 10]; let u = v[2:2:10]; u;', quiet) == '[2, 4, 6, 8]', &
			eval('let v = [0: 10]; let u = v[0:3:10]; u;', quiet) == '[0, 3, 6, 9]', &
			eval('let v = [0: 10]; let u = v[1:3:10]; u;', quiet) == '[1, 4, 7]', &
			eval('let v = [0: 10]; let u = v[2:3:10]; u;', quiet) == '[2, 5, 8]', &
			eval('let v = [0: 10]; let u = v[3:3:10]; u;', quiet) == '[3, 6, 9]', &
			eval('let v = [0: 10]; let u = v[4:3:10]; u;', quiet) == '[4, 7]', &
			eval('let v = [0: 5]; let u = v[4: -1: -1]; u;', quiet) == '[4, 3, 2, 1, 0]', &
			eval('let v = [0: 10]; let u = v[9:-2:-1]; u;', quiet) == '[9, 7, 5, 3, 1]', &
			eval('let v = [0: 10]; let u = v[8:-2:-1]; u;', quiet) == '[8, 6, 4, 2, 0]', &
			eval('let v = [0: 10]; let u = v[9:-3:-1]; u;', quiet) == '[9, 6, 3, 0]', &
			eval('let v = [0: 10]; let u = v[8:-3:-1]; u;', quiet) == '[8, 5, 2]', &
			eval('let v = [0: 10]; let u = v[7:-3:-1]; u;', quiet) == '[7, 4, 1]', &
			eval('let v = [0: 10]; let u = v[6:-3:-1]; u;', quiet) == '[6, 3, 0]', &
			eval('let v = [10: 20]; let u = v[[0, 1, 3, 6]]; u;', quiet) == '[10, 11, 13, 16]', &
			eval('let v = [10: 20]; let u = v[[0, 8, 4, 2]]; u;', quiet) == '[10, 18, 14, 12]', &
			eval('let v = [10: 20]; let u = v[[0, 0, 4, 2]]; u;', quiet) == '[10, 10, 14, 12]', &
			eval('let v = [10: 20]; let u = v[[0, 8, 4, 4]]; u;', quiet) == '[10, 18, 14, 14]', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; size(n,0);', quiet) == '3', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; size(n,1);', quiet) == '2', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; sum(n);', quiet) == '20', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; n[0,0];', quiet) == '0', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; n[1,0];', quiet) == '1', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; n[2,0];', quiet) == '3', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; n[0,1];', quiet) == '4', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; n[1,1];', quiet) == '5', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2]; n[2,1];', quiet) == '7', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], 0:2:3]; sum(n);', quiet) == '32', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,1,3], [0,2]]; sum(n);', quiet) == '32', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11; 4,3]; let n = m[[0,2,3], [0,2]]; sum(n);', quiet) == '34', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11;  3,4]; let n = m[0:2, [0,1,3]]; sum(n);', quiet) == '27', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11;  3,4]; let n = m[0:2, [0,3,1]]; sum(n);', quiet) == '27', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11;  3,4]; let n = m[0:2, [0,2,1]]; sum(n);', quiet) == '21', &
			eval('let m = [0,1,2,3,4,5,6,7,8,9,10,11;  3,4]; let n = m[0:2, [2,2,0]]; sum(n);', quiet) == '27', &
			eval('let m = [0, 1, 2, 3; 2, 2]; m[0, 0:2];', quiet) == '[0, 2]', &
			eval('let m = [0, 1, 2, 3; 2, 2]; m[1, 0:2];', quiet) == '[1, 3]', &
			eval('let m = [0, 1, 2, 3; 2, 2]; m[0:2, 0];', quiet) == '[0, 1]', &
			eval('let m = [0, 1, 2, 3; 2, 2]; m[0:2, 1];', quiet) == '[2, 3]', &
			eval('let m = [0, 1, 2, 3, 4, 5; 2, 3]; m[0, 0:3];', quiet) == '[0, 2, 4]', &
			eval('let m = [0, 1, 2, 3, 4, 5; 2, 3]; m[1, 0:3];', quiet) == '[1, 3, 5]', &
			eval('let m = [0, 1, 2, 3, 4, 5; 2, 3]; m[0:2, 1];', quiet) == '[2, 3]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[0, 0:3];', quiet) == '[0, 3, 6]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[2, 0:3];', quiet) == '[2, 5, 8]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[0:3, 0];', quiet) == '[0, 1, 2]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[0:3, 2];', quiet) == '[6, 7, 8]', &
			eval('let v = ["a", "b", "c", "d", "e", "f"]; v[0: 4];', quiet) == '[a, b, c, d]', &
			eval('let v = ["a", "b", "c", "d", "e", "f"]; v[1: 5];', quiet) == '[b, c, d, e]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[0:2, 0, 0];', quiet) == '[0, 1]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[0, 0:2, 0];', quiet) == '[0, 2]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[0, 0, 0:2];', quiet) == '[0, 4]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[0:2, 1, 1];', quiet) == '[6, 7]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[1, 0:2, 1];', quiet) == '[5, 7]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[1, 1, 0:2];', quiet) == '[3, 7]', &
			eval('let m = ["a", "b", "c", "d", "e", "f"; 3, 2]; m[0:3, 0];', quiet) == '[a, b, c]', &
			eval('let m = ["a", "b", "c", "d", "e", "f"; 3, 2]; m[0:3, 1];', quiet) == '[d, e, f]', &
			eval('let m = ["a", "b", "c", "d", "e", "f"; 3, 2]; m[0, 0:2];', quiet) == '[a, d]', &
			eval('let m = ["a", "b", "c", "d", "e", "f"; 3, 2]; m[2, 0:2];', quiet) == '[c, f]', &
			eval('let m = [true; 2, 2]; m[0, 0:2];', quiet) == '[true, true]', &
			eval('let m = [i64(42); 2, 2]; m[0:2, 1];', quiet) == '[42, 42]', &
			eval('let m = [1.0f; 2, 2]; m[0:2, 1];', quiet) == '[1.000000E+00, 1.000000E+00]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[0, :];', quiet) == '[0, 3, 6]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[2, :];', quiet) == '[2, 5, 8]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[:, 0];', quiet) == '[0, 1, 2]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[:, 2];', quiet) == '[6, 7, 8]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; sum(m[0:2, 0:2]);', quiet) == '8', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; sum(m[0:3, 0:2]);', quiet) == '15', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; sum(m[0:2, 0:3]);', quiet) == '21', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; sum(m[1:3, 1:3]);', quiet) == '24', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; sum(m[0:3, 1:3]);', quiet) == '33', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; sum(m[1:3, 0:3]);', quiet) == '27', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11; 3, 4]; sum(m[1:3, 0:3]);', quiet) == '27', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11; 3, 4]; sum(m[1:3, 0:4]);', quiet) == '48', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; sum(m[:,:,0]);', quiet) == '6', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; sum(m[:,:,1]);', quiet) == '22', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; sum(m[:,:,:]);', quiet) == '28', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; sum(m[0,:,:]);', quiet) == '12', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; sum(m[:,0,:]);', quiet) == '10', &
			! Regression: a stepped or reversed range on a non-last dimension
			! used to never wrap in get_next_subscript(), which assumed step 1
			eval('let m = [0,1,2,3,4,5,6,7,8; 3,3]; let s = m[0:3:2, :];' &
				//'return [s[0,0], s[0,1], s[0,2]];', quiet) == '[0, 3, 6]', &
			eval('let m = [0,1,2,3,4,5,6,7,8; 3,3]; std::shape(m[0:3:2, :]);', quiet) == '[1, 3]', &
			eval('let m = [0,1,2,3,4,5,6,7,8; 3,3]; sum(m[0:3:2, :]);', quiet) == '9', &
			eval('let m = [0,1,2,3,4,5,6,7,8; 3,3]; let s = m[2:-1:0, :];' &
				//'return [s[0,0], s[1,0], s[0,2], s[1,2]];', quiet) == '[2, 1, 8, 7]', &
			eval('let m = [0,1,2,3,4,5,6,7,8; 3,3]; sum(m[0:3:3, 0:3:3]);', quiet) == '0', &
			eval('let m = [0,1,2,3,4,5,6,7; 2,2,2]; let s = m[:, 1:-1:-1, :];' &
				//'return [s[0,0,0], s[0,1,0], s[0,0,1], s[1,1,1]];', quiet) == '[2, 0, 6, 5]', &
			eval('let m = [0,1,2,3,4,5,6,7; 2,2,2]; let s = m[1:-1:-1, :, 0:2:2];' &
				//'return [s[0,0,0], s[1,0,0], s[0,1,0], s[1,1,0]];', quiet) == '[1, 0, 3, 2]', &
			! Omitted lower/upper bounds
			eval('let v = [0: 10]; v[3:];',         quiet) == '[3, 4, 5, 6, 7, 8, 9]',  &
			eval('let v = [0: 10]; v[:4];',         quiet) == '[0, 1, 2, 3]',            &
			eval('let v = [0: 10]; v[3:2:];',       quiet) == '[3, 5, 7, 9]',            &
			eval('let v = [0: 10]; v[:2:6];',       quiet) == '[0, 2, 4]',               &
			eval('let v = [0: 5];  v[:-1:];',       quiet) == '[4, 3, 2, 1, 0]',        &
			eval('let v = [0: 5];  v[:-1:-1];',     quiet) == '[4, 3, 2, 1, 0]',        &
			eval('let v = [0: 5];  v[3:-1:];',      quiet) == '[3, 2, 1, 0]',           &
			eval('let v = [0: 6];  v[:2:];',        quiet) == '[0, 2, 4]',              &
			! Omitted bounds: string (range form)
			eval('let s = "hello"; s[3:];',         quiet) == 'lo',                     &
			eval('let s = "hello"; s[:3];',         quiet) == 'hel',                    &
			! String step/reverse slices (read).  Same [lower:step:upper] forms
			! as arrays, e.g. s[:-1:] reverses a string
			eval('let s = "hello"; s[:-1:];',       quiet) == 'olleh',                  &
			eval('let s = "hello"; s[:];',          quiet) == 'hello',                  &
			eval('let s = "hello"; s[3:-1:];',      quiet) == 'lleh',                   &
			eval('let s = "hello world"; s[:2:];',  quiet) == 'hlowrd',                 &
			eval('let s = "hello world"; s[1:2:];', quiet) == 'el ol',                  &
			! String step/reverse slices (write)
			eval('let s = "hello"; s[:-1:] = "olleh"; s;',       quiet) == 'hello',     &
			eval('let s = "hello"; s[1:3] = "XY"; s;',           quiet) == 'hXYlo',     &
			eval('let s = "hello world"; s[:2:] = "HLOWRD"; s;', quiet) == 'HeLlO WoRlD', &
			! String-array element char step/reverse slices (read/write)
			eval('let v = ["hello", "world", "wassup"]; v[0, :-1:];', quiet) == 'olleh', &
			eval('let v = ["hello", "world", "wassup"]; v[1, :2:] = "WRD"; v[1];', &
				quiet) == 'WoRlD', &
			! Multi-dim with omitted upper alongside bare colon
			eval('let m = [0,1,2,3,4,5,6,7,8; 3,3]; m[0, 1:];', quiet) == '[3, 6]',   &
			! Rank above OP_SLICE_NAT's native buffer size (MAX_NAT_SLICE_RANK)
			! must fall back to OP_SLICE instead of overflowing the native
			! handler's fixed-size local lb_/ub_/lens_ buffers
			eval('let a = [0; 2,2,2,2,2]; a[0,0,0,0,0] = 42;'// &
				' sum(a[0:1,0:1,0:1,0:1,0:1]);', quiet) == '42', &
			! Regression: a rank-2+ read slice with an empty reversed-stepped
			! dimension used to store a negative extent into the result's
			! %size (an unclamped divceil()), which happened to still work
			! out to an empty result via allocate()'s handling of a negative
			! extent, but is now computed correctly and explicitly via
			! slice_len() instead
			eval('' &
				//'let m = [0,1,2,3,4,5,6,7,8,9,10,11; 3,4];' &
				//'return std::shape(m[0:2, 4:2:3]);' &
				, quiet) == '[2, 0]', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	!     [
	!     0, 1,
	!     2, 3,
	!
	!     4, 5,
	!     6, 7
	!     ]

	!     0,  1,  2,
	!     3,  4,  5,
	!     6,  7,  8,
	!     9, 10, 11,

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_rhs_slc_1

!===============================================================================

subroutine unit_test_lhs_slc_1(npass, nfail)

	! Simple array slicing tests

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'lhs array slicing'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! TODO: test i64, bool, and str lhs slicing

	tests = &
		[   &
			eval('let v = [0: 5]; v[1: 4] = [3:-1:0]; v;', quiet) == '[0, 3, 2, 1, 4]', &
			eval('let m = [0; 3,3]; m[0:3:2, :] = [7,8,9; 1,3]; [m[0,0], m[0,1], m[0,2], m[1,0], m[2,2]];', &
				quiet) == '[7, 8, 9, 0, 0]', &
			eval('let m = [0; 3,3]; m[2:-1:0, :] = [1,2,3,4,5,6; 2,3]; [m[0,0], m[1,0], m[2,0], m[1,2], m[2,2]];', &
				quiet) == '[0, 2, 1, 6, 5]', &
			eval('let v = [0: 5]; v[1: 4] += [10; 3]; v;', quiet) == '[0, 11, 12, 13, 4]', &
			eval('let v = [0: 5]; v[1: 4] += [10; 3]; sum(v);', quiet) == '40', &
			eval('let v = [0: 5]; v[1: 4] += 10; v;', quiet) == '[0, 11, 12, 13, 4]', &
			eval('let v = [0: 5]; v[1: 4] = 10; v;', quiet) == '[0, 10, 10, 10, 4]', &
			eval('let v = [0.0f: 4.0f; 5]; v[1: 4]  = 10.0f; [sum(v)];', quiet) == '[3.400000E+01]', &
			eval('let v = [0.0f: 4.0f; 5]; v[1: 4] += 10.0f; [sum(v)];', quiet) == '[4.000000E+01]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[0,:] += 1; m[0,:];', quiet) == '[1, 4, 7]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[0,:] += [1,2,3]; m[0,:];', quiet) == '[1, 5, 9]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[0,:] += 1; m[:,0];', quiet) == '[1, 1, 2]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8; 3, 3]; m[1,:] += 1; m[1,:];', quiet) == '[2, 5, 8]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11; 3, 4]; m[2,:] += 1; m[2,:];', quiet) == '[3, 6, 9, 12]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11; 3, 4]; m[:,2] += 1; m[:,2];', quiet) == '[7, 8, 9]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[:,:,0] += 1; m[:,0,0];', quiet) == '[1, 2]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[:,:,0] += 1; m[:,1,0];', quiet) == '[3, 4]', &
			eval('let m = [0, 1, 2, 3, 4, 5, 6, 7; 2, 2, 2]; m[:,:,0] += 1; m[0,0,:];', quiet) == '[1, 4]', &

			!! This used to behave differently wrt the walrus operator
			!eval('let v = [0: 5]; v[1: 4] += [10; 3];', quiet) == '[0, 11, 12, 13, 4]', &
			!eval('let v = [0: 5]; v[1: 4] += [10; 3];', quiet) == '[10, 10, 10]', &
			eval('let v = [0: 5]; v[1: 4] += [10; 3];', quiet) == '[11, 12, 13]', &  ! this option makes the most sense
			eval('let v = [0: 5]; return (v[1: 4] += [10; 3]);', quiet) == '[11, 12, 13]', &  ! this option makes the most sense

			! Documented in README.md "LHS and RHS slicing": a subscripted
			! assignment expression evaluates to just the assigned portion,
			! not the whole array, whether or not it's nested in another `let`
			eval('let v = [0: 5]; let w = v[1: 4] = 7; w;', quiet) == '[7, 7, 7]', &
			eval('let v = [0: 5]; let w = v[1: 4] = 7; v;', quiet) == '[0, 7, 7, 7, 4]', &
			eval('let v = [0: 5]; v[2] = 9;', quiet) == '9', &
			eval('let m = [0; 3, 3]; m[:, 1] = 99;', quiet) == '[99, 99, 99]', &

			eval('let v = [0: 4]; v[0:2:4]   = 9; v;', quiet) == '[9, 1, 9, 3]', &
			eval('let v = [0: 4]; v[1:2:4]   = 9; v;', quiet) == '[0, 9, 2, 9]', &
			eval('let v = [0: 4]; v[3:-1:1]  = 9; v;', quiet) == '[0, 1, 9, 9]', &
			eval('let v = [0: 4]; v[3:-2:-1] = 9; v;', quiet) == '[0, 9, 2, 9]', &
			eval('let v = [0: 4]; v[2:-2:-1] = 9; v;', quiet) == '[9, 1, 9, 3]', &
			eval('let v = [0: 4]; v[[0,1]]   = 9; v;', quiet) == '[9, 9, 2, 3]', &
			eval('let v = [0: 4]; v[[0,3]]   = 9; v;', quiet) == '[9, 1, 2, 9]', &
			eval('let v = [0: 4]; v[[1,3]]   = 9; v;', quiet) == '[0, 9, 2, 9]', &
			eval('let v = [0: 4]; v[[0,1,3]]   = 9; v;', quiet) == '[9, 9, 2, 9]', &
			! Omitted lower/upper bounds on LHS
			eval('let v = [0: 5]; v[2:] = 9; v;',       quiet) == '[0, 1, 9, 9, 9]',   &
			eval('let v = [0: 5]; v[:3] += 10; v;',     quiet) == '[10, 11, 12, 3, 4]', &
			! Rank above OP_STORE_SLICE_NAT's native buffer size
			! (MAX_NAT_SLICE_RANK) must fall back to OP_STORE_SLICE instead of
			! overflowing the native handler's fixed-size local buffers
			eval('let a = [0; 2,2,2,2,2];'// &
				' a[0:1,0:1,0:1,0:1,0:1] = [7; 1,1,1,1,1]; a[0,0,0,0,0];', quiet) == '7', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	!     [
	!     0, 1,
	!     2, 3,
	!
	!     4, 5,
	!     6, 7
	!     ]
	!
	!     0,  1,  2,
	!     3,  4,  5,
	!     6,  7,  8,
	!     9, 10, 11,

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_lhs_slc_1

!===============================================================================

subroutine unit_test_array_f32_1(npass, nfail)

	! Simple f32 array tests

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f32 arrays'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! Because test evaluation results are tested by comparing strings, output
	! white space is significant!  Ints are formatted in min width, and array
	! elements are separated by a comma and a single space

	! TODO: how portable is this string comparison with f32 rounding?  It will
	! at least be a pain to update if I change number of sig figs or something

	tests = &
		[   &
			eval('[42.0f];') == '[4.200000E+01]',  &
			eval('[-42.f,1337.f];') == '[-4.200000E+01, 1.337000E+03]', &
			eval('[3.f, 2.f, 1.f];') == '[3.000000E+00, 2.000000E+00, 1.000000E+00]', &
			eval('[3.f: 1.f; 3];') == '[3.000000E+00, 2.000000E+00, 1.000000E+00]', &
			eval('[3.f: 1.f; 5];') == '[3.000000E+00, 2.500000E+00, 2.000000E+00, 1.500000E+00, 1.000000E+00]', &
			eval('[1.f: 3.f; 3];') == '[1.000000E+00, 2.000000E+00, 3.000000E+00]', &
			eval('[1.f: 3.f; 5];') == '[1.000000E+00, 1.500000E+00, 2.000000E+00, 2.500000E+00, 3.000000E+00]', &
			eval('[1.f: 0.5f: 2.9f];') == '[1.000000E+00, 1.500000E+00, 2.000000E+00, 2.500000E+00]', &
			eval('[1.f: 0.5f: 3.4f];') == '[1.000000E+00, 1.500000E+00, 2.000000E+00, 2.500000E+00, 3.000000E+00]', &
			eval('[1.f: 0.5f: 3.9f];') == '[1.000000E+00, 1.500000E+00, 2.000000E+00, 2.500000E+00, 3.000000E+00, 3.500000E+00]', &
			eval('[4.f: 0.5f: 5.4f];') == '[4.000000E+00, 4.500000E+00, 5.000000E+00]', &
			eval('[5.4f: -0.5f: 4.0f];') == '[5.400000E+00, 4.900000E+00, 4.400000E+00]', &
			eval('[2.f-3.f: 1.1f: 6.f/3.f + 3.f];') &
				== '[-1.000000E+00, 1.000000E-01, 1.200000E+00, 2.300000E+00, 3.400000E+00, 4.500000E+00]', &
			eval('[42.0f; 3];') == '[4.200000E+01, 4.200000E+01, 4.200000E+01]',  &
			eval('[42.0f; 4];') == '[4.200000E+01, 4.200000E+01, 4.200000E+01, 4.200000E+01]',  &
			eval('let myArray = [2.f-3.f: 1.1f: 6.f/3.f + 3.f];') &
				== '[-1.000000E+00, 1.000000E-01, 1.200000E+00, 2.300000E+00, 3.400000E+00, 4.500000E+00]', &
			eval('[48.f-6.f, 13.f*100.f + 37.f];') == '[4.200000E+01, 1.337000E+03]'  &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_array_f32_1

!===============================================================================

subroutine unit_test_array_i32_2(npass, nfail)

	! More advanced tests on longer scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'i32 array scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/array-i32/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '0', &
			interpret_file(path//'test-02.syntran', quiet) == '0', &
			interpret_file(path//'test-03.syntran', quiet) == '13', &
			interpret_file(path//'test-04.syntran', quiet) == '-3', &
			interpret_file(path//'test-05.syntran', quiet) == '16', &
			interpret_file(path//'test-06.syntran', quiet) == '16', &
			interpret_file(path//'test-07.syntran', quiet) == '13', &
			interpret_file(path//'test-08.syntran', quiet) == 'true', &
			interpret_file(path//'test-09.syntran', quiet) == '0', &
			interpret_file(path//'test-10.syntran', quiet) == '58', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_array_i32_2

!===============================================================================

subroutine unit_test_nd_i32(npass, nfail)

	! More advanced tests on longer scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'rank-2+ i32 arrays'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/nd-i32/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			! Low-res port of samples/logo.syntran: exercises the
			! rank-preserving overload path (has_rank in parse_fn.f90) for
			! i32() applied to a 2-D array-slice assignment, which the
			! smaller test-0*.syntran files above don't cover
			interpret_file(path//'logo-lowres.syntran', quiet) == 'true', &

			! Reductions along a dim, and sum() with a mask
			interpret_file(path//'reduce-dim.syntran', quiet) == 'true', &
			interpret_file(path//'reduce-mask.syntran', quiet) == 'true', &

			! Slices that are copied in runs of consecutive elements, and the
			! ones that aren't (steps, vectors, strs)
			interpret_file(path//'slices.syntran', quiet) == 'true', &

			! Elementwise expressions of arrays, which the native backend makes in
			! one loop that reads the slices in place
			interpret_file(path//'fusion.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_nd_i32

!===============================================================================

subroutine unit_test_fns(npass, nfail)

	! More advanced tests on longer scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'user-defined functions'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/fns/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '3', &
			interpret_file(path//'test-02.syntran', quiet) == '2', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == '7', &
			interpret_file(path//'test-05.syntran', quiet) == '10', &
			interpret_file(path//'test-06.syntran', quiet) == '0', &
			interpret_file(path//'test-07.syntran', quiet) == '0', &
			interpret_file(path//'test-08.syntran', quiet) == 'true', &
			interpret_file(path//'test-09.syntran', quiet) == '15', &
			interpret_file(path//'test-10.syntran', quiet) == '1.500000E+01', &
			interpret_file(path//'test-11.syntran', quiet) == '300', &
			interpret_file(path//'test-12.syntran', quiet) == '[4, 4, 4]', &
			interpret_file(path//'test-13.syntran', quiet) == '[2, 3, 4]', &
			interpret_file(path//'test-14.syntran', quiet) == '[4.000000E+00, 4.000000E+00, 4.000000E+00]', &
			interpret_file(path//'test-15.syntran', quiet) == '1.300000E+01', &
			interpret_file(path//'test-16.syntran', quiet) == '0.000000E+00', &
			interpret_file(path//'test-17.syntran', quiet) == '0', &
			interpret_file(path//'test-18.syntran', quiet) == '0', &
			interpret_file(path//'test-19.syntran', quiet) == '0', &
			interpret_file(path//'test-20.syntran', quiet) == '0', &
			interpret_file(path//'test-21.syntran', quiet) == '0', &
			interpret_file(path//'test-22.syntran', quiet) == '0', &
			interpret_file(path//'test-23.syntran', quiet) == 'true', &
			! fn pointers / callbacks
			interpret_file(path//'test-24.syntran', quiet) == '42', &
			interpret_file(path//'test-25.syntran', quiet) == '85', &
			interpret_file(path//'test-26.syntran', quiet) == '50', &
			interpret_file(path//'test-27.syntran', quiet) == '3', &
			interpret_file(path//'test-28.syntran', quiet) == '15', &
			interpret_file(path//'test-29.syntran', quiet) == '720', &
			interpret_file(path//'test-30.syntran', quiet) == '36', &
			interpret_file(path//'test-31.syntran', quiet) == '0', &
			interpret_file(path//'test-33.syntran', quiet) == &
				'fn(i32): i32|fn()|fn([i32; :]): i32', &
			! Callbacks taking a struct arg and/or returning a struct: already
			! worked, just untested (no special-case for struct types in
			! parse_type()'s fn(...) branch)
			interpret_file(path//'test-37.syntran', quiet) == '27', &
			! A fn returning a fn pointer, including doubly-nested and
			! higher-order-typed forms: already worked, just untested
			! (parse_type() is recursive and handles fn(...) before every
			! other branch)
			interpret_file(path//'test-38.syntran', quiet) == '72', &
			! Fn-pointer reassignment (plain var, param, global) used to abort
			! fatally with I2 -- assign_value_t() (math.f90) had no fn_type
			! case, and only let-initialization bypassed that path
			interpret_file(path//'test-39.syntran', quiet) == '40', &
			! == / != on fn pointers used to abort fatally with I2 --
			! is_eq_value_t() (bool.f90) had no fn_type case
			interpret_file(path//'test-40.syntran', quiet) == &
				'true,false,false,true,true,false', &
			! E90 lift: a fn pointer stored in a struct member, including
			! struct copy/reassignment carrying the field and dot-chain
			! extraction (restored from the deleted test-32.syntran)
			interpret_file(path//'test-41.syntran', quiet) == '10', &
			! Acceptance test for the E90 lift: a Newton-Raphson solver
			! holding its target fn and derivative as fn-pointer struct
			! members (the numa.syntran use case core.f90's TODO named)
			interpret_file(path//'test-42.syntran', quiet) == 'true', &
			! Calling a fn-typed struct member directly (`args.f(x)`),
			! without first binding it to a local (test-42's workaround) --
			! parse_dot() previously had no fn-typed-member call branch, so
			! this was a syntax error.  Covers single/nested/subscripted
			! receivers, reassigned members, chained/nested call results,
			! and a by-ref array-valued member called in a loop (the
			! numa.syntran shape)
			interpret_file(path//'test-43.syntran', quiet) == 'true', &
			! A method referencing a fn-typed member (array/rank-2 return) --
			! used to abort on a double free -- and calling one via implicit
			! self (`f(x)` == `self.f(x)`), which used to be E29
			interpret_file(path//'test-44.syntran', quiet) == 'true', &
			! A by-value array/string parameter is a copy, even when the original
			! is assigned through a global or by-ref parameter during the call
			! (the Fortran transpiler only skips the copy when it can prove
			! there's no such aliasing)
			interpret_file(path//'test-45.syntran', quiet) == '0', &
			! A method or member named like a std-only fn (print, write, transpose)
			! is an implicit-self call, with or without `use std::*;`
			interpret_file(path//'test-46.syntran', quiet) == 'true', &
			! Printing a struct with a fn-pointer member renders the
			! member's signature via value_to_str()'s fn_type case, same as
			! a bare fn-pointer value (test-33 above)
			eval('fn dbl(n: i32): i32 { return 2 * n; } ' // &
			     'struct S { f: fn(i32): i32 } ' // &
			     'let s = S{f = dbl}; str(s);', quiet) == &
				'S{f = fn(i32): i32}', &
			! Regression: fwd-referenced fn result feeding an array-range
			! bound used to falsely trip E56/E58 in parse pass 0
			interpret_file(path//'test-34.syntran', quiet) == '3', &
			interpret_file(path//'test-35.syntran', quiet) == '3', &
			! Regression: a fwd-referenced fn's array result got a bogus rank
			! in parse pass 0, wrongly tripping E36/E48 that the old
			! pass-0-fallback then resurrected even though pass 1 (with the
			! correct rank) was clean
			interpret_file(path//'test-36.syntran', quiet) == '12', &
			! Regression: a member of a fwd-referenced fn's struct result was
			! left unparsed in pass 0, giving a bogus E28 for the member name
			eval('fn g(): i32 { return f(0).x + f(1).a.b; } ' // &
			     'struct A { b: i32 } struct S { x: i32, a: A } ' // &
			     'fn f(i: i32): S { return S{x = 3, a = A{b = 4}}; } g();', &
			     quiet) == '7', &
			! The same from a file, with a method call on the result and a chain
			! of members, which the eval() above doesn't have
			interpret_file(path//'test-47.syntran', quiet) == 'true', &
			! std::type_of() and std::name_of()
			interpret_file(path//'test-48.syntran', quiet) == 'true', &
			! std::debug(), which prints, so its output is checked by the parse_dump
			! tests and diffed against the backends' by utils/test-transpile.sh
			interpret_file(path//'test-49.syntran', quiet) == 'true', &
			! Regression: a void fn with no explicit `return` used to leave
			! its implicit-void-return sentinel on top of the fn body's own
			! stranded block result (block_statement compilation always
			! leaves exactly one value on the stack), so the *caller* read
			! the wrong operand-stack slot after the call returned.
			eval('fn h() { }  fn g(): i32 { h(); return 5; }  1 + g();', &
				quiet) == '6', &
			! Same bug via a struct method with no explicit return, called
			! from a recursive fn -- confirms the fix holds across OP_CALL's
			! by-ref-receiver bookkeeping too.
			eval('struct C{n:i32, fn nop(){}}' // &
			     'fn f(d:i32):i32 { let c=C{n=0}; c.nop(); let t=d;' // &
			     'if (d>0) { t += f(d-1); } return t; } f(3);', quiet) == '6', &
			! A void fn WITH an explicit `return;` already worked (OP_RET's
			! early jump skips the epilogue entirely) -- pin it so the fix
			! above doesn't regress the already-correct path.
			eval('fn h() { return; }  fn g(): i32 { h(); return 5; }  1 + g();', &
				quiet) == '6', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_fns

!===============================================================================

subroutine unit_test_repl_fns(npass, nfail)

	! User-defined fns declared interactively, one REPL line at a time via
	! interpret() (c.f. unit_test_var_scopes/unit_test_assignment above for
	! the same interpret() idiom).  Unlike unit_test_fns, which parses whole
	! files/strings in one shot via interpret_file(), interpret() drives the
	! real REPL loop in syntran.f90 one line at a time, so this is the only
	! place that exercises the REPL's cross-line fn state (parser%fns
	! round-tripping in core.f90's syntax_parse, and the bytecode backend's
	! per-line program_t backfill in compile_ctrl.f90)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'REPL user-defined functions'

	logical, parameter :: quiet = .true.

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Declare then call on a later line
			interpret('fn f(): i32 { return 42; }'//line_feed// &
				'f();', quiet) == '42', &
			! `use std::*;` on one line applies to the lines after it
			interpret('use std::*;'//line_feed// &
				'let m = reshape([1, 2, 3, 4], [2, 2]);'//line_feed// &
				'm[1, 0];', quiet) == '2', &
			! Likewise for `use std::name;`, and only for that name
			interpret('use std::reshape;'//line_feed// &
				'let m = reshape([1, 2, 3, 4], [2, 2]);'//line_feed// &
				'm[1, 0];', quiet) == '2', &
			interpret('use std::reshape;'//line_feed// &
				'transpose(reshape([1, 2, 3, 4], [2, 2]));', quiet) == '', &
			! Two fns declared on separate lines: the 2nd declaration must not
			! clobber the 1st's slot in the flat fn array
			interpret('fn f(): i32 { return 42; }'//line_feed// &
				'fn g(): i32 { return 7; }'//line_feed// &
				'f();', quiet) == '42', &
			interpret('fn f(): i32 { return 42; }'//line_feed// &
				'fn g(): i32 { return 7; }'//line_feed// &
				'f();'//line_feed// &
				'g();', quiet) == '7', &
			! Declare then several unrelated statements that touch no fn --
			! this used to segfault on both backends
			interpret('fn f(): i32 { return 42; }'//line_feed// &
				'1;'//line_feed// &
				'2;', quiet) == '2', &
			! Multi-line fn declaration via REPL continuation, then call
			interpret('fn f(): i32'//line_feed// &
				'{'//line_feed// &
				'return 42;'//line_feed// &
				'}'//line_feed// &
				'f();', quiet) == '42', &
			! Fn with params
			interpret('fn add(a: i32, b: i32): i32 { return a + b; }'//line_feed// &
				'add(3, 4);', quiet) == '7', &
			! A fn calling another fn declared on an earlier REPL line
			interpret('fn sq(x: i32): i32 { return x * x; }'//line_feed// &
				'fn sum_sq(a: i32, b: i32): i32 { return sq(a) + sq(b); }'//line_feed// &
				'sum_sq(3, 4);', quiet) == '25', &
			! str params and return.  The all-i32 cases above leave fn%params
			! full of value_t with nothing allocated inside them; str is the
			! cheapest param type that makes fn%params carry real nested
			! allocatables (value_t%str) through the cross-line copy/teardown
			! that fn_copy()/fn_destroy() (types_copy.f90) perform
			interpret('fn greet(name: str): str { return "hi " + name; }'//line_feed// &
				'greet("bob");', quiet) == 'hi bob', &
			! Same, one level deeper: an array param/return puts an array_t
			! (with its own nested allocatables) inside fn%params
			interpret('fn first(a: [i32; :]): i32 { return a[0]; }'//line_feed// &
				'first([5, 6, 7]);', quiet) == '5', &
			interpret('fn dbl(a: [i32; :]): [i32; :] { return 2 * a; }'//line_feed// &
				'dbl([1, 2, 3]);', quiet) == '[2, 4, 6]', &
			! Two heap-owning fns declared on *separate* REPL lines, then
			! composed.  Declaring the second one is what drives
			! fns_grow_flat() (types_dict.f90) down its old_size > 0 path,
			! fn_move()-ing the first fn -- params, body AST and all -- into a
			! newly allocated flat array.  That only ever happens in the REPL,
			! and only when the earlier fn's params actually own heap is it
			! moving anything but empty value_t
			interpret('fn greet(name: str): str { return "hi " + name; }'//line_feed// &
				'fn shout(s: str): str { return s + "!"; }'//line_feed// &
				'shout(greet("bob"));', quiet) == 'hi bob!', &
			interpret('fn first(a: [i32; :]): i32 { return a[0]; }'//line_feed// &
				'fn dbl(a: [i32; :]): [i32; :] { return 2 * a; }'//line_feed// &
				'first(dbl([1, 2, 3]));', quiet) == '2', &
			! Redeclaring a fn on a later REPL line is an error, and stays one
			! (c.f. the equivalent struct case in unit_test_repl_structs).
			! quiet suppresses the diagnostic; this pins the behavior so the
			! cross-line fns table can't silently start allowing overwrites
			interpret('fn f(): i32 { return 42; }'//line_feed// &
				'fn f(): i32 { return 7; }', quiet) == '', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_repl_fns

!===============================================================================

subroutine unit_test_repl_directives(npass, nfail)

	! The REPL-only `#`-directives added in src/repl.f90: #clear and #cancel
	! semantics driven through the real REPL loop via interpret() (c.f.
	! unit_test_repl_fns above for the same idiom), plus a direct check that
	! intr_fn_names() (src/intr_fns.f90), which backs `#help fns`, actually
	! sees the fn registry instead of some stale/empty copy of it.
	!
	! #tree, #hint and `#help` itself aren't pinned here: they only affect
	! printed text (tree dump / hint prompt / help text), not interpret()'s
	! return value, so they're covered by the pty test instead
	! (src/tests/repl/help.exp)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'REPL directives'

	logical, parameter :: quiet = .true.

	logical, allocatable :: tests(:)

	type(fns_t) :: fns
	type(string_vector_t) :: fn_names

	write(*,*) 'Unit testing '//label//' ...'

	call declare_intr_fns(fns)
	fn_names = intr_fn_names(fns)

	tests = &
		[   &
			! #clear undeclares a previously-declared variable
			interpret('let x = 5;'//line_feed// &
				'#clear'//line_feed// &
				'x;', quiet) == '', &
			! #clear undeclares a previously-declared fn too
			interpret('fn f(): i32 { return 1; }'//line_feed// &
				'#clear'//line_feed// &
				'f();', quiet) == '', &
			! #clear doesn't wedge the REPL: a fresh declare-then-use after
			! it works normally
			interpret('let x = 5;'//line_feed// &
				'#clear'//line_feed// &
				'let y = 9;'//line_feed// &
				'y;', quiet) == '9', &
			! #cancel abandons a stuck multi-line statement (missing the fn
			! body/closing brace) instead of requiring Ctrl+D.  The next
			! statement parses as if the abandoned one was never typed
			interpret('fn f(): i32 {'//line_feed// &
				'#cancel'//line_feed// &
				'42;', quiet) == '42', &
			! #cancel doesn't corrupt the parser's fn-continuation state: a
			! *different*, complete multi-line fn declared right after still
			! works
			interpret('fn f(): i32 {'//line_feed// &
				'#cancel'//line_feed// &
				'fn g(): i32'//line_feed// &
				'{'//line_feed// &
				'return 5;'//line_feed// &
				'}'//line_feed// &
				'g();', quiet) == '5', &
			! chdir_ resolves relative paths against the startup file's
			! directory.  test-01.syntran is a sibling of the startup file, not
			! of the working directory
			interpret('std::exists("test-01.syntran");', quiet, &
				startup_file = 'src/tests/test-src/io/startup-cd.syntran', &
				chdir_ = .true.) == 'true', &
			! ... and without chdir_ it's still relative to the working directory
			interpret('std::exists("test-01.syntran");', quiet, &
				startup_file = 'src/tests/test-src/io/startup-cd.syntran') == 'false', &
			! #clear keeps the startup file's directory, like it keeps quiet
			interpret('#clear'//line_feed// &
				'std::exists("test-01.syntran");', quiet, &
				startup_file = 'src/tests/test-src/io/startup-cd.syntran', &
				chdir_ = .true.) == 'true', &
			! intr_fn_names() sees the real registry (not empty, and not
			! silently missing a plain name or an overloaded one)
			fn_names%len_ > 0, &
			has_name(fn_names, 'println'), &
			has_name(fn_names, 'abs'), &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

contains

	logical function has_name(vec, s) result(found)

		! any(vec%v(1:n)%s == s) doesn't compile: an array section through
		! an allocatable character component ("part reference with nonzero
		! rank" and an ALLOCATABLE component to its right) isn't allowed, so
		! this just loops instead

		type(string_vector_t), intent(in) :: vec
		character(len = *), intent(in) :: s

		integer :: i

		found = .false.
		do i = 1, vec%len_
			if (vec%v(i)%s == s) then
				found = .true.
				return
			end if
		end do

	end function has_name

end subroutine unit_test_repl_directives

!===============================================================================

subroutine unit_test_repl_structs(npass, nfail)

	! User-defined structs and enums declared interactively, one REPL line at
	! a time via interpret(), c.f. unit_test_repl_fns above.  Structs and
	! enums have never worked in the REPL: parser%structs/parser%enums
	! (parse.f90) were parser-local and discarded at the end of every
	! syntax_parse() call (core.f90), so a struct declared on one REPL line
	! was invisible (or worse, hit internal_error() via a dangling
	! struct_type variable) on the next.  This is the only place that
	! exercises the REPL's cross-line struct/enum state, including the
	! continuation rollback (structs_rollback/enums_rollback in
	! types_dict.f90) that must undo a partial declaration left behind by a
	! multi-line struct/enum entered across several REPL lines

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'REPL structs and enums'

	logical, parameter :: quiet = .true.

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Single-line struct declaration, then instantiate and read a
			! member on later lines
			interpret('struct S { i: i32 }'//line_feed// &
				'let s = S{i = 42};'//line_feed// &
				's.i;', quiet) == '42', &
			! Dot access on a line later than the `let`
			interpret('struct S { i: i32 }'//line_feed// &
				'let s = S{i = 1};'//line_feed// &
				'1;'//line_feed// &
				's.i;', quiet) == '1', &
			! Member write on a later line
			interpret('struct S { i: i32 }'//line_feed// &
				'let s = S{i = 1};'//line_feed// &
				's.i = 7;'//line_feed// &
				's.i;', quiet) == '7', &
			! Multi-line struct declaration via REPL continuation, then use.
			! This is the case that requires structs_rollback(): a partial
			! `struct S` / `{` reaches parser%structs%insert() before the
			! continuation is detected, and without rollback the re-parse of
			! the completed line would trip err_redeclare_struct
			interpret('struct S'//line_feed// &
				'{'//line_feed// &
				'i: i32'//line_feed// &
				'}'//line_feed// &
				'let s = S{i = 7};'//line_feed// &
				's.i;', quiet) == '7', &
			! Struct with a method declared on line 1, instantiated and
			! called on a later line (exercises the a5afc18 fns backfill
			! through a struct receiver, once the struct type itself
			! resolves)
			interpret('struct S { i: i32, fn get(): i32 { return i; } }'//line_feed// &
				'let s = S{i = 9};'//line_feed// &
				's.get();', quiet) == '9', &
			! Nested struct across lines
			interpret('struct Inner { j: i32 }'//line_feed// &
				'struct Outer { inn: Inner }'//line_feed// &
				'let o = Outer{inn = Inner{j = 3}};'//line_feed// &
				'o.inn.j;', quiet) == '3', &
			! Array of structs
			interpret('struct P { x: i32 }'//line_feed// &
				'let a = [P{x = 1}, P{x = 2}];'//line_feed// &
				'a[1].x;', quiet) == '2', &
			! Enum declared on one line, used on a later line
			interpret('enum Color { red, green, blue }'//line_feed// &
				'let c = Color.green;'//line_feed// &
				'str(c);', quiet) == 'Color.green', &
			! Repeated declare-and-discard: several structs, each declared,
			! instantiated, and dropped on its own REPL line.  This stresses
			! the per-line vars0 backup/teardown in syntax_parse()
			! (core.f90), which runs on every single line -- not just ones
			! with a struct redeclaration or continuation -- and is the
			! hottest of the REPL struct/enum teardown paths
			interpret('struct A { i: i32 }'//line_feed// &
				'let a = A{i = 1};'//line_feed// &
				'struct B { i: i32 }'//line_feed// &
				'let b = B{i = 2};'//line_feed// &
				'struct C { i: i32 }'//line_feed// &
				'let c = C{i = 3};'//line_feed// &
				'a.i + b.i + c.i;', quiet) == '6', &
			! Struct with a str member, so the double-nested str(:)/string_t
			! teardown (c.f. value_destroy()) is exercised across REPL lines,
			! not just within a single parse/eval
			interpret('struct S { name: str }'//line_feed// &
				'let s = S{name = "hello"};'//line_feed// &
				's.name;', quiet) == 'hello', &
			! Struct with an array member, so array_t's own nested
			! allocatables (c.f. array_destroy()) get the same cross-line
			! exercise
			interpret('struct S { x: [i32; :] }'//line_feed// &
				'let s = S{x = [1, 2, 3]};'//line_feed// &
				's.x[1];', quiet) == '2', &
			! Multi-line enum declaration via REPL continuation.  Mirrors the
			! multi-line struct test above, but exercises enums_rollback()
			! instead of structs_rollback() -- no other test covers that path
			interpret('enum Color'//line_feed// &
				'{'//line_feed// &
				'red, green, blue'//line_feed// &
				'}'//line_feed// &
				'let c = Color.blue;'//line_feed// &
				'str(c);', quiet) == 'Color.blue', &
			! Two multi-line struct continuations back to back, so the
			! second structs_rollback() call runs against a table that
			! already has a surviving entry (struct A) from the first
			interpret('struct A'//line_feed// &
				'{'//line_feed// &
				'i: i32'//line_feed// &
				'}'//line_feed// &
				'struct B'//line_feed// &
				'{'//line_feed// &
				'j: i32'//line_feed// &
				'}'//line_feed// &
				'let a = A{i = 1};'//line_feed// &
				'let b = B{j = 2};'//line_feed// &
				'a.i + b.j;', quiet) == '3', &
			! Redeclaring the same struct on a later line still errors (a
			! diagnostic is logged and no result is printed, c.f. how
			! unit_test_repl_fns has no equivalent -- fn redeclaration
			! across REPL lines already worked this way post-a5afc18).
			! quiet suppresses the E26 diagnostic here; its exact text is
			! asserted separately in unit_test_error_codes via
			! test-src/errors/E26-redeclare-struct.syntran
			interpret('struct S { i: i32 }'//line_feed// &
				'struct S { j: i32 }', quiet) == '', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_repl_structs

!===============================================================================

subroutine unit_test_linalg_fns(npass, nfail)

	! More advanced tests on longer scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'user-defined linear algebra functions'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/linear-algebra/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '0.000000E+00', &
			interpret_file(path//'test-02.syntran', quiet) == '[-3.844404E+01, 2.821099E+01, -9.842391E+01]', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &
			interpret_file(path//'test-05.syntran', quiet) == '[1.000000E+00, -3.000000E+00, 2.000000E+00]', &
			interpret_file(path//'test-06.syntran', quiet) == '[-1.000000E+00, -2.000000E+00, 3.000000E+00]', &
			interpret_file(path//'test-07.syntran', quiet) == 'true', &
			interpret_file(path//'test-08.syntran', quiet) == '2.000000000000000E+01', &
			interpret_file(path//'test-09.syntran', quiet) == '0', &
			interpret_file(path//'test-10.syntran', quiet) == 'true', &  ! std::solve
			interpret_file(path//'test-11.syntran', quiet) == 'true', &  ! std::lu_factor, lu_solve
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_linalg_fns

!===============================================================================

subroutine unit_test_array_f32_2(npass, nfail)

	! More advanced tests on longer scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f32 array scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/array-f32/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '1.666667E+00', &
			interpret_file(path//'test-02.syntran', quiet) == '1.000000E+00', &
			interpret_file(path//'test-03.syntran', quiet) == '1.300000E+01', &
			interpret_file(path//'test-04.syntran', quiet) == '-3.000000E+00', &
			interpret_file(path//'test-05.syntran', quiet) == '1.600000E+01', &
			interpret_file(path//'test-06.syntran', quiet) == '1.600000E+01', &
			interpret_file(path//'test-07.syntran', quiet) == '1.150000E+01', &
			interpret_file(path//'test-08.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_array_f32_2

!===============================================================================

subroutine unit_test_array_str(npass, nfail)

	! More advanced tests on longer scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'str array scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/array-str/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('let sv = ["hello"; 3];', quiet) == '[hello, hello, hello]', &
			interpret_file(path//'test-01.syntran', quiet) == 'hello world', &
			interpret_file(path//'test-02.syntran', quiet) == 'hpelhelrldXXwhELlo', &
			eval('let v=["hello","world","wassup"]; v[0,0];', quiet) == 'h', &  ! Inline: char-rank reads
			eval('let v=["hello","world","wassup"]; v[2,5];', quiet) == 'p', &
			eval('let v=["hello","world","wassup"]; v[0,1:3];', quiet) == 'el', &
			eval('let v=["hello","world","wassup"]; v[0,:3];', quiet) == 'hel', &
			eval('let v=["hello","world","wassup"]; v[1,2:];', quiet) == 'rld', &
			eval('let v=["hello","world","wassup"]; v[0:2,0];', quiet) == '[h, w]', &
			eval('let v=["hello","world","wassup"]; v[:,0];', quiet) == '[h, w, w]', &
			eval('let v=["hello","world","wassup"]; v[:,1:3];', quiet) == '[el, or, as]', &
			eval('let v=["hello","world","wassup"]; v[0:2,1:3];', quiet) == '[el, or]', &
			eval('let v=["hello","world","wassup"]; v[[2,0],0];', quiet) == '[w, h]', &
			eval('let v=["hello","world","wassup"]; v[0,0]="H"; v[0];', quiet) == 'Hello', &  ! Inline: char-rank assignment
			eval('let v=["hello","world","wassup"]; v[0:2,0]="X"; v;', quiet) == '[Xello, Xorld, wassup]', &
			eval('let v=["hello","world","wassup"]; v[:,1:3]="EL"; v;', quiet) == '[hELlo, wELld, wELsup]', &
			eval('let v=["hello","world","wassup"]; v[0,1:3]="EL"; v[0];', quiet) == 'hELlo', &
			eval('let v=["hello","world","wassup"]; v[1];', quiet) == 'world', &  ! Inline: regression - whole element still works
			eval('let v = ["a","b"] + "c"; v;', quiet) == '[ac, bc]', &  ! str array + str scalar
			eval('let v = "x" + ["a","b"]; v;', quiet) == '[xa, xb]', &  ! str scalar + str array
			eval('let v = ["a","b"] + ["c","d"]; v;', quiet) == '[ac, bd]', &  ! str array + str array
			eval('let v = [""] + "x"; v;', quiet) == '[x]', &  ! empty-element operand
			eval('let v = ["a","b"]; v += "!"; v;', quiet) == '[a!, b!]', &  ! compound assignment
			diag_has_code(get_diags('let v = ["a","b"] - ["c","d"];'), &
				EC_BINARY_TYPES), &  ! str arrays still reject non-`+` ops
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_array_str

!===============================================================================

subroutine unit_test_format(npass, nfail)

	! format() with a literal format string.  The format string is checked when
	! the program is parsed, see unit_test_error_codes() for the errors

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'format'

	character, parameter :: lf = achar(10)

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Default formatting is the same as str(), except that a real is
			! trimmed, and there is no placeholder to format
			eval('std::format("no placeholders");') == 'no placeholders', &

			! Backslash escapes are decoded in the format string only
			eval('std::format("a\nb");') == 'a'//lf//'b', &
			eval('std::format("a\tb");') == 'a'//achar(9)//'b', &
			eval('std::format("a\rb");') == 'a'//achar(13)//'b', &
			eval('std::format("a\\b");') == 'a\b', &
			eval('std::format("a\\nb");') == 'a\nb', &
			eval('std::format("{{\n}}");') == '{'//lf//'}', &
			eval('std::format("{}\n", 7);') == '7'//lf, &
			eval('std::format(r"a\nb");') == 'a'//lf//'b', &
			eval('"a\nb";') == 'a\nb', &
			eval('str("a\nb");') == 'a\nb', &

			! NaN and inf are aligned like numbers, and never zero-padded
			eval('std::format("<{:6}>", 0.0/0.0);') == '<   NaN>', &
			eval('std::format("<{:<6}>", 0.0/0.0);') == '<NaN   >', &
			eval('std::format("<{:06}>", 0.0/0.0);') == '<   NaN>', &
			eval('std::format("<{:6}>", 1.0/0.0);') == '<   inf>', &
			eval('std::format("<{:06}>", -1.0/0.0);') == '<  -inf>', &
			eval('std::format("");') == '', &
			eval('std::format("{}", 42);') == '42', &
			eval('std::format("{}", -7''i64);') == '-7', &
			eval('std::format("{}", 1.5);') == '1.500000000000000E+00', &
			eval('std::format("{}", 1.5f);') == '1.500000E+00', &
			eval('std::format("{}", true);') == 'true', &
			eval('std::format("{}", "text");') == 'text', &
			eval('std::format("a{}b{}c", 1, 2);') == 'a1b2c', &
			eval('std::format("{}{}", "x", "y");') == 'xy', &
			eval('std::format("{{}} {{{}}}", 1);') == '{} {1}', &

			! Width, alignment, and fill.  Numbers are right-aligned by default,
			! and everything else is left-aligned
			eval('std::format("{:5}", 42);') == '   42', &
			eval('std::format("{:<5}|", 42);') == '42   |', &
			eval('std::format("{:^6}|", 42);') == '  42  |', &
			eval('std::format("{:^5}|", 42);') == ' 42  |', &
			eval('std::format("{:>3}", 12345);') == '12345', &
			eval('std::format("{:*>6}", 7);') == '*****7', &
			eval('std::format("{:-<6}", 7);') == '7-----', &
			eval('std::format("{:.^7}", "abc");') == '..abc..', &
			eval('std::format("{:6}|", "ab");') == 'ab    |', &
			eval('std::format("{:>6}", "ab");') == '    ab', &
			eval('std::format("{:6}|", true);') == 'true  |', &
			eval('std::format("{:>7}", false);') == '  false', &
			eval('std::format("{:6}", 1.5f);') == '1.500000E+00', &
			eval('std::format("{:25}", 1.5);') == '    1.500000000000000E+00', &

			! Integer signs, zero padding, and bases
			eval('std::format("{:+}", 5);') == '+5', &
			eval('std::format("{:+}", -5);') == '-5', &
			eval('std::format("{:05}", 42);') == '00042', &
			eval('std::format("{:05}", -42);') == '-0042', &
			eval('std::format("{:+05}", 42);') == '+0042', &
			eval('std::format("{:x}", 255);') == 'ff', &
			eval('std::format("{:X}", 255);') == 'FF', &
			eval('std::format("{:o}", 64);') == '100', &
			eval('std::format("{:b}", 5);') == '101', &
			eval('std::format("{:#x}", 255);') == '0xff', &
			eval('std::format("{:#X}", 255);') == '0xFF', &
			eval('std::format("{:#o}", 8);') == '0o10', &
			eval('std::format("{:#b}", 5);') == '0b101', &
			eval('std::format("{:#010b}", 5);') == '0b00000101', &
			eval('std::format("{:#6x}", 255);') == '  0xff', &
			eval('std::format("{:08x}", 48879);') == '0000beef', &
			eval('std::format("{:x}", 0);') == '0', &

			! Negative integers are formatted in two's complement in their own
			! size, like Rust's
			eval('std::format("{:x}", -1);') == 'ffffffff', &
			eval('std::format("{:x}", -1''i64);') == 'ffffffffffffffff', &
			eval('std::format("{:b}", -2);') == '11111111111111111111111111111110', &
			eval('std::format("{:o}", -1);') == '37777777777', &
			eval('std::format("{:x}", 2147483647);') == '7fffffff', &
			eval('std::format("{}", -2147483647 - 1);') == '-2147483648', &

			! Real numbers: fixed precision, scientific notation
			eval('std::format("{:.3}", 3.14159);') == '3.142', &
			eval('std::format("{:.0}", 3.7);') == '4', &
			eval('std::format("{:.1}", 0.04);') == '0.0', &
			eval('std::format("{:.2}", 0.5);') == '0.50', &
			eval('std::format("{:.2}", 0.0);') == '0.00', &
			eval('std::format("{:.2}", -0.001);') == '-0.00', &
			eval('std::format("{:.3}", 2.5f);') == '2.500', &
			eval('std::format("{:08.3}", 3.14159);') == '0003.142', &
			eval('std::format("{:08.3}", -3.14159);') == '-003.142', &
			eval('std::format("{:+.1}", 2.5);') == '+2.5', &
			eval('std::format("{:+.1}", -2.5);') == '-2.5', &
			eval('std::format("{:10.2}|", 3.14159);') == '      3.14|', &
			eval('std::format("{:<10.2}|", 3.14159);') == '3.14      |', &
			eval('std::format("{:.2}", 1234567.891);') == '1234567.89', &
			eval('std::format("{:.1}", 1.0e20);') == '100000000000000000000.0', &
			eval('std::format("{:e}", 1234.5);') == '1.234500e3', &
			eval('std::format("{:e}", 0.0);') == '0.000000e0', &
			eval('std::format("{:.2e}", 0.00123);') == '1.23e-3', &
			eval('std::format("{:.0e}", 1000.0);') == '1e3', &
			eval('std::format("{:E}", 5.0e10);') == '5.000000E10', &
			eval('std::format("{:.1e}", 1.0e-100);') == '1.0e-100', &
			eval('std::format("{:.1e}", -2.5e100);') == '-2.5e100', &
			eval('std::format("{:e}", 1.5f);') == '1.500000e0', &
			eval('std::format("{:14.3e}|", 1234.5);') == '       1.234e3|', &
			eval('std::format("{:.3}", std::PI);') == '3.142', &

			! Strings: a precision truncates them
			eval('std::format("{:.3}", "abcdef");') == 'abc', &
			eval('std::format("{:.10}", "abc");') == 'abc', &
			eval('std::format("{:.0}", "abc");') == '', &
			eval('std::format("{:>6.2}", "abcdef");') == '    ab', &

			! Enums and structs are formatted as str() does, and can be padded
			eval('enum E { A, B } std::format("{}", E.B);') == 'E.B', &
			eval('enum E { A, B } std::format("{:>5}", E.A);') == '  E.A', &
			eval('struct P { x: i32 } std::format("{}", P{x = 1});') == 'P{x = 1}', &
			eval('struct P { x: i32 } std::format("{:*<12}", P{x = 1});') == 'P{x = 1}****', &

			! Arrays are their elements, separated by spaces and with no brackets,
			! and a line break after each row.  The spec applies to each element
			eval('std::format("{}", [1, 2, 3]);') == '1 2 3', &
			eval('std::format("{:3}", [1, 2, 3]);') == '  1   2   3', &
			eval('std::format("{:x}", [10, 11, 12]);') == 'a b c', &
			eval('std::format("{:.1}", [1.25, 2.5, 3.75]);') == '1.2 2.5 3.8', &
			eval('std::format("{:.1}", [1.5f, 2.5f]);') == '1.5 2.5', &
			eval('std::format("{}", [1''i64, 2''i64]);') == '1 2', &
			eval('std::format("{}", [true, false]);') == 'true false', &
			eval('std::format("{:>3}", ["a", "b"]);') == '  a   b', &
			eval('std::format("{}", [5]);') == '5', &
			eval('std::format("{}", [1, 2, 3, 4, 5, 6; 3, 2]);') == '1 2 3'//lf//'4 5 6', &
			eval('std::format("{:2}", [1, 2, 3, 4, 5, 6; 2, 3]);') == ' 1  2'//lf//' 3  4'//lf//' 5  6', &
			eval('std::format("{}", [1, 2, 3, 4, 5, 6, 7, 8; 2, 2, 2]);') == &
				'1 2'//lf//'3 4'//lf//'5 6'//lf//'7 8', &
			eval('std::format("{}", [1, 2, 3, 4; 1, 4]);') == '1'//lf//'2'//lf//'3'//lf//'4', &
			eval('std::format("{}", [0; 0]);') == '', &
			eval('std::format("{:.2}", [1.0, 2.0, 3.0, 4.0; 2, 2]);') == &
				'1.00 2.00'//lf//'3.00 4.00', &
			eval('std::format("{}", ["a", "b", "c", "d"; 2, 2]);') == 'a b'//lf//'c d', &

			! Several placeholders, mixing types and arrays
			eval('std::format("{:3}|{:<4}|{:.1}|{}", 7, "ab", 2.25, [1, 2]);') == &
				'  7|ab  |2.2|1 2', &
			eval('let n = 3; let xs = [0.5, 1.5]; std::format("{} values: {:.2}", n, xs);') == &
				'3 values: 0.50 1.50', &

			! The arguments are evaluated like any others
			eval('fn f(x: i32): i32 { return x * 2; } std::format("{:4}", f(21));') == '  42', &
			eval('let a = [1, 2, 3]; std::format("{}", a[0: 2]);') == '1 2', &
			eval('std::format("{}", str(1) + str(2));') == '12', &

			! Used as a value
			eval('let s = std::format("{:3}", 1) + std::format("{:<3}", 2); s;') == '  12  ', &
			eval('len(std::format("{:10}", 1));') == '10', &

			! The format string is split and parsed once per call site, so a site
			! that runs many times, several sites with different formats, and a
			! site in a fn must all keep their own pieces and specs
			eval('let s = ""; for i in [1: 4] { s = s + std::format("<{:>3}>", i); } s;') == &
				'<  1><  2><  3>', &
			eval('std::format("{:03}", 5) + std::format("{:<3}|", 5) + std::format("{}{}", 1, 2);') == &
				'005' // '5  |' // '12', &
			eval('fn f(x: i32): str { return std::format("[{:*^5}]", x); } f(1) + f(22);') == &
				'[**1**]' // '[*22**]', &
			eval('let a = [1.5, 2.25, 3.0]; std::format("{:.1}|{:6.2}", a, a);') == &
				'1.5 2.2 3.0|  1.50   2.25   3.00', &
			eval('std::format("{:x}|{:#b}", [10, 255], 5);') == 'a ff|0b101', &
			eval('std::format("{:>3}", ["a", "bb"]);') == '  a  bb', &

			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_format

!===============================================================================

subroutine unit_test_io(npass, nfail)

	! More advanced tests on longer scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'io scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/io/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'line test', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'line final', &
			interpret_file(path//'test-05.syntran', quiet) == 'true', &
			interpret_file(path//'test-06.syntran', quiet) == 'true', &
			interpret_file(path//'test-07.syntran', quiet) == '1337', &
			interpret_file(path//'test-08.syntran', quiet) == 'true', &
			interpret_file(path//'test-09.syntran', quiet) == '[1337, 42, 16384]', &
			interpret_file(path//'test-10.syntran', quiet) == '0', &
			interpret_file(path//'test-11.syntran', quiet) == 'true', &
			interpret_file(path//'test-12.syntran', quiet) == 'true', &
			interpret_file(path//'test-13.syntran', quiet) == 'true', &
			interpret_file(path//'test-14.syntran', quiet) == 'true', &
			interpret_file(path//'test-15.syntran', quiet) == 'true', &
			interpret_file(path//'test-16.syntran', quiet) == 'true', &
			interpret_file(path//'test-17.syntran', quiet) == 'true', &
			interpret_file(path//'test-18.syntran', quiet) == 'true', &
			! Relative paths are resolved against the script's directory, which
			! the native backend has to do too
			interpret_file(path//'test-19.syntran', quiet, chdir_ = .true.) == 'true', &
			! std::read_file() of exact bytes
			interpret_file(path//'test-20.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_io

!===============================================================================

subroutine unit_test_include(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = '#include scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/include/'

	! Generated at runtime below, since a literal absolute path can't live in
	! a repo-relative fixture
	character(len = *), parameter :: gen_file = path//'test-05-abs-gen.syntran'

	logical, parameter :: quiet = .true.
	logical :: abs_ok
	logical, allocatable :: tests(:)

	integer :: iu

	write(*,*) 'Unit testing '//label//' ...'

	! Regression test for resolve_path() in preprocess() (src/parse_misc.f90):
	! an absolute #include() target used to get the includer's directory
	! wrongly prepended, since the includer here is not itself in the cwd
	open(newunit = iu, file = gen_file, action = 'write', status = 'replace')
	write(iu, '(a)') '#include("'//get_cwd()//'/'//path//'test-01-inc.syntran");'
	write(iu, '(a)') 'return fn_inc();'
	close(iu)

	abs_ok = interpret_file(gen_file, quiet) == '2'

	open(newunit = iu, file = gen_file, status = 'old')
	close(iu, status = 'delete')

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '3', &
			interpret_file(path//'test-02.syntran', quiet) == '0', &
			interpret_file(path//'test-03.syntran', quiet) == '7', &
			interpret_file(path//'test-04.syntran', quiet) == '7', &
			abs_ok, &
			! `use` followed by an #include from another dir
			interpret_file(path//'subdir/use-then-inc.syntran', quiet) == '42', &
			! A diagnostic about a statement that is directly followed by an
			! #include must be located in the statement's file, not in the included
			! one, which the current token belongs to after the statement's `;`/`}`
			diag_loc_ok(get_diags_file(path//'subdir/ret-then-inc.syntran'), &
				EC_BAD_RET_TYPE, path//'subdir/ret-then-inc.syntran', 5, 9, 5), &
			diag_loc_ok(get_diags_file(path//'subdir/expr-then-inc.syntran'), &
				EC_BAD_EXPR, path//'subdir/expr-then-inc.syntran', 3, 5, 6), &
			diag_loc_ok(get_diags_file(path//'subdir/struct-then-inc.syntran'), &
				EC_REDECLARE_STRUCT, path//'subdir/struct-then-inc.syntran', 3, 10, 1), &
			diag_loc_ok(get_diags_file(path//'subdir/enum-then-inc.syntran'), &
				EC_REDECLARE_ENUM, path//'subdir/enum-then-inc.syntran', 3, 9, 1), &
			diag_loc_ok(get_diags_file(path//'subdir/use-retmod-then-inc.syntran'), &
				EC_MODULE_RETURN, path//'subdir/retmod_then_inc.syntran', 4, 1, 6), &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_include

!===============================================================================

subroutine unit_test_control(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'control flow'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/control/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &
			interpret_file(path//'test-05.syntran', quiet) == 'true', &
			interpret_file(path//'test-06.syntran', quiet) == 'true', &
			interpret_file(path//'test-07.syntran', quiet) == 'true', &
			interpret_file(path//'test-08.syntran', quiet) == 'true', &
			interpret_file(path//'test-09.syntran', quiet) == 'true', &
			interpret_file(path//'test-10.syntran', quiet) == 'true', &
			interpret_file(path//'test-11.syntran', quiet) == 'true', &
			interpret_file(path//'test-12.syntran', quiet) == 'true', &
			interpret_file(path//'test-13.syntran', quiet) == 'true', &
			interpret_file(path//'test-14.syntran', quiet) == 'true', &
			interpret_file(path//'test-15.syntran', quiet) == 'true', &
			interpret_file(path//'test-16.syntran', quiet) == 'true', &
			interpret_file(path//'test-17.syntran', quiet) == 'true', &
			interpret_file(path//'test-18.syntran', quiet) == 'true', &
			interpret_file(path//'test-19.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_control

!===============================================================================

subroutine unit_test_switch(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'switch statements'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/switch/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &
			interpret_file(path//'test-05.syntran', quiet) == 'true', &
			interpret_file(path//'test-06.syntran', quiet) == 'true', &
			interpret_file(path//'test-07.syntran', quiet) == 'true', &
			interpret_file(path//'test-08.syntran', quiet) == 'true', &
			interpret_file(path//'test-09.syntran', quiet) == 'true', &
			interpret_file(path//'test-10.syntran', quiet) == 'true', &
			interpret_file(path//'test-11.syntran', quiet) == 'true', &
			interpret_file(path//'test-12.syntran', quiet) == 'true', &
			interpret_file(path//'test-13.syntran', quiet) == 'true', &
			interpret_file(path//'test-14.syntran', quiet) == 'true', &
			interpret_file(path//'test-15.syntran', quiet) == 'true', &
			interpret_file(path//'test-16.syntran', quiet) == 'true', &
			interpret_file(path//'test-17.syntran', quiet) == 'true', &

			! Short inline scripts, not worth their own test-src file
			eval_i32('let x = 2; let y = 0; ' &
				//'switch x { case 2 { y = 7; } } y;', quiet) == 7, &
			eval_i32('let x = 9; let y = 0; ' &
				//'switch x { case 2 { y = 7; } default { y = -1; } } y;', &
				quiet) == -1, &
			eval_str('let x = "b"; let y = ""; ' &
				//'switch x { case "a" { y = "A"; } case "b" { y = "B"; } } y;', &
				quiet) == 'B', &

			! Trailing comma after the last case value is allowed, mirroring
			! enum declarations and array literals
			eval_i32('let x = 2; let y = 0; ' &
				//'switch x { case 1, 2, { y = 7; } } y;', quiet) == 7, &

			! Case values are tested in source order and testing stops at the
			! first match: mark()'s side effect proves the "b" arm's value
			! expression is never evaluated once "a" already matched
			eval_str('let log = ""; ' &
				//'fn mark(tag: str, x: i32): i32 { log = log + tag; return x; } ' &
				//'let y = 0; switch 1 ' &
				//'{ case mark("a", 1) { y = 1; } case mark("b", 2) { y = 2; } ' &
				//'default { y = 3; } } log;', quiet) == 'a', &

			! A range's hi bound is evaluated lazily: it's never reached when
			! subj < lo, so mark("hi", ...) never fires here
			eval_str('let log = ""; ' &
				//'fn mark(tag: str, x: i32): i32 { log = log + tag; return x; } ' &
				//'switch mark("s", 5) ' &
				//'{ case mark("lo", 10): mark("hi", 20) { } default { } } log;', &
				quiet) == 'slo', &

			! A guard is evaluated only after one of the arm's values already
			! matched: guard()'s side effect proves it never fires when the
			! arm's only value doesn't match the subject
			eval_str('let log = ""; ' &
				//'fn guard(tag: str, b: bool): bool { log = log + tag; return b; } ' &
				//'switch 1 { case 2 when guard("g", true) { } default { } } log;', &
				quiet) == '', &

			! A guard-only arm never evaluates any case value, but the subject is
			! still evaluated exactly once: mark()'s side effect fires once
			eval_str('let log = ""; ' &
				//'fn mark(tag: str, x: i32): i32 { log = log + tag; return x; } ' &
				//'switch mark("s", 1) { case when false { } case when true { } ' &
				//'default { } } log;', quiet) == 's', &

			! A false guard-only guard falls to `default`
			eval_i32('let y = 0; switch 1 { case when false { y = 1; } ' &
				//'default { y = 2; } } y;', quiet) == 2, &

			! Array subjects are matched whole, so a different-length case value
			! simply doesn't match instead of aborting on a shape mismatch the
			! way `all(subj == val)` would
			eval_str('let a = [1,2,3]; let y = "none"; switch a ' &
				//'{ case [1,2,3] { y = "got it"; } case [4,5] { y = "other"; } ' &
				//'default { y = "none"; } } y;', quiet) == 'got it', &
			eval_str('let a = [1,2,3]; let y = "none"; switch a ' &
				//'{ case [4,5] { y = "other"; } default { y = "dflt"; } } y;', &
				quiet) == 'dflt', &

			! Stop at first match applies to array values too
			eval_str('let log = ""; ' &
				//'fn mark(tag: str, x: i32): [i32; :] { log = log + tag; return [x]; } ' &
				//'switch [1] { case mark("a", 1) { } case mark("b", 1) { } ' &
				//'default { } } log;', quiet) == 'a', &

			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_switch

!===============================================================================

subroutine unit_test_struct(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'structs'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests1(:), tests2(:), tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests1 = &
		[   &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 1
				//'let d = D{y=i64(1912), m="Apr", d=14};' &
				//'d.y;', quiet) == '1912', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 2
				//'let d = D{y=i64(1912), m="Apr", d=14};' &
				//'d.m;', quiet) == 'Apr', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 3
				//'let d = D{y=i64(1912), m="Apr", d=14};' &
				//'d.d;', quiet) == '14', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 4
				//'let d = D{y=i64(1900)+12, m="Apr", d=14};' &
				//'d.y;', quiet) == '1912', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 5
				//'let d = D{y=i64(1912), m="Apr", d=7*2};' &
				//'let e=d; e.d;', quiet) == '14', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 6
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'let e=d;' &
			    //'e = D{y=i64(1945), m="May", d=5*3};' &
			    //'e.d;', quiet) == '15', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 7
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'let e=d;' &
			    //'e = D{y=i64(1945), m="May", d=5*3};' &
			    //'d.d;', quiet) == '14', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 8
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'let x = 42;' &
			    //'x = d.d;' &
			    //'x;', quiet) == '14', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 9
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'let x = d.y + 5;' &
			    //'x;', quiet) == '1917', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 10
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'let x = 6 + d.y;' &
			    //'x;', quiet) == '1918', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 11
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'d.d = 18;' &
			    //'d.d;', quiet) == '18', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 12
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'d.d += 3;' &
			    //'d.d;', quiet) == '17', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 13
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'d.m + "il";', quiet) == 'April', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 14
			    //'let d = D{y=i64(1912), m="Apr", d=7*2};' &
			    //'"month " + d.m;', quiet) == 'month Apr', &
			eval( 'struct C{r:i32, g:i32, b:i32}' &           ! 15
			    //'let c = C{r = 32, g = 64, b = 128};' &
			    //'max(c.r, c.g);', quiet) == '64', &
			eval( 'struct C{r:i32, g:i32, b:i32}' &           ! 16
			    //'let c = C{r = 32, g = 64, b = 128};' &
			    //'c.r + c.g + c.b;', quiet) == '224', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 17
			    //'fn x_year(dd: D): i64 {return dd.y;}' &
			    //'let d = D{y=i64(1884), m="Apr", d=7*2};' &
			    //'x_year(d);', quiet) == '1884', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 18
			    //'fn x_year(dd: D): i64 {return dd.y;}' &
			    //'let d = D{y=i64(1776), m="Jul", d=3+1};' &
			    //'x_year(d);', quiet) == '1776', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 19
			    //'fn x_day(dd: D): i32 {return dd.d;}' &
			    //'let d = D{y=i64(1884), m="Apr", d=7*2};' &
			    //'x_day(d);', quiet) == '14', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 20
			    //'fn x_day(dd: D): i32 {return dd.d;}' &
			    //'let d = D{y=i64(1776), m="Jul", d=3+1};' &
			    //'x_day(d);', quiet) == '4', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 21
			    //'fn x_mon(dd: D): str {return dd.m;}' &
			    //'let d = D{y=i64(1884), m="Apr", d=7*2};' &
			    //'x_mon(d);', quiet) == 'Apr', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 22
			    //'fn x_mon(dd: D): str {return dd.m;}' &
			    //'let d = D{y=i64(1776), m="Jul", d=3+1};' &
			    //'x_mon(d);', quiet) == 'Jul', &
			eval( 'struct D{y:i64, m:str, d:i32}' &           ! 23
			    //'let glbl = D{y=i64(1883), m="Apr", d=7*2};' &
			    //'fn x_year(): i64 {return glbl.y;}' &
			    //'x_year();', quiet) == '1883', &
			eval( 'struct P{x:i32, y:i32,}' &                 ! 24
			    //'let p1 = P{x=6, y=13};' &
			    //'let p2 = P{x=5, y=p1.y};' &
			    //'p2.x;', quiet) == '5', &
			eval( 'struct P{x:i32, y:i32,}' &                 ! 25
			    //'let p1 = P{x=6, y=13};' &
			    //'let p2 = P{x=5, y=p1.y};' &
			    //'p1.x;', quiet) == '6', &
			eval( 'struct P{x:i32, y:i32,}' &                 ! 26
			    //'let p1 = P{x=6, y=13};' &
			    //'let p2 = P{x=5, y=p1.y};' &
			    //'p2.y;', quiet) == '13', &
			eval( 'struct P{x:i32, y:i32,}' &                 ! 27
			    //'let p1 = P{x=6, y=13};' &
			    //'let p2 = P{x=5, y=p1.y};' &
			    //'p1.y;', quiet) == '13', &
			eval(''                         &                 ! 28
				//'struct P{x:i32, y:i32,}' &
				//'struct R{bl: P, tr: P}' &
				//'let p1 = P{x=6, y=13};' &
				//'let p2 = P{x=9, y=17};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let po = r1.bl;' &
				//'let yo = po.x;' &
				, quiet) == '6', &
			eval(''                         &                 ! 29
				//'struct P{x:i32, y:i32,}' &
				//'struct R{bl: P, tr: P}' &
				//'let p1 = P{x=6, y=13};' &
				//'let p2 = P{x=9, y=17};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let po = r1.bl;' &
				//'let yo = po.y;' &
				, quiet) == '13', &
			eval(''                         &                 ! 30
				//'struct P{x:i32, y:i32,}' &
				//'struct R{bl: P, tr: P}' &
				//'let p1 = P{x=6, y=13};' &
				//'let p2 = P{x=9, y=17};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let po = r1.tr;' &
				//'let yo = po.x;' &
				, quiet) == '9', &
			eval(''                         &                 ! 31
				//'struct P{x:i32, y:i32,}' &
				//'struct R{bl: P, tr: P}' &
				//'let p1 = P{x=6, y=13};' &
				//'let p2 = P{x=9, y=17};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let po = r1.tr;' &
				//'let yo = po.y;' &
				, quiet) == '17', &
			.false. &
		]
	tests2 = &
		[   &

			eval(''                         &                 ! 32
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'return v1.name;' &
				, quiet) == 'myvec1', &
			eval(''                         &                 ! 33
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'return v1.v;' &
				, quiet) == '[6, 2, 5]', &
			eval(''                         &                 ! 34
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'v1.v = [3, 1, 2];' &
				//'return v1.v;' &
				, quiet) == '[3, 1, 2]', &
			eval(''                         &                 ! 35
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'let v2 = v1.v;' &
				//'return v2;' &
				, quiet) == '[6, 2, 5]', &
			eval(''                         &                 ! 36
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'let v2 = v1.v;' &
				//'return v2[0];' &
				, quiet) == '6', &
			eval(''                         &                 ! 37
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'let v2 = v1.v;' &
				//'return v2[1];' &
				, quiet) == '2', &
			eval(''                         &                 ! 38
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'let v2 = [3, 1, 2];' &
				//'v1.v = v2;' &
				//'return v1.v;' &
				, quiet) == '[3, 1, 2]', &
			eval(''                         &                 ! 39
				//'struct P{x:i32, y:i32,}' &
				//'struct R{bl: P, tr: P}' &
				//'let p1 = P{x=6, y=13};' &
				//'let p2 = P{x=9, y=17};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let o = r1.bl.x;' &
				, quiet) == '6', &
			eval(''                         &                 ! 40
				//'struct P{x:i32, y:i32,}' &
				//'struct R{bl: P, tr: P}' &
				//'let p1 = P{x=6, y=13};' &
				//'let p2 = P{x=9, y=17};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let o = r1.tr.y;' &
				, quiet) == '17', &
			eval(''                         &                 ! 41
				//'struct P{x:i32, y:i32, z:i32}' &  ! point
				//'struct R{bl: P, tr: P}' &         ! rectangle with bottom-left and top-right points
				//'struct Y{ba: R, p: P}' &          ! pyramid with base rect and a point
				//'let p1 = P{x=6, y=13, z=0};' &
				//'let p2 = P{x=9, y=17, z=0};' &
				//'let p3 = P{x=7, y=15, z=5};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let y1 = Y{ba=r1,  p=p3};' &
				//'let o = y1.ba.tr.x;' &
				, quiet) == '9', &
			eval(''                         &                 ! 42
				//'struct P{x:i32, y:i32, z:i32}' &  ! point
				//'struct R{bl: P, tr: P}' &         ! rectangle with bottom-left and top-right points
				//'struct Y{ba: R, p: P}' &          ! pyramid with base rect and a point
				//'let p1 = P{x=6, y=13, z=0};' &
				//'let p2 = P{x=9, y=17, z=0};' &
				//'let p3 = P{x=7, y=15, z=5};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let y1 = Y{ba=r1,  p=p3};' &
				//'let o = y1.ba.bl.y;' &
				, quiet) == '13', &
			eval(''                         &                 ! 43
				//'struct P{x:i32, y:i32, z:i32}' &  ! point
				//'struct R{bl: P, tr: P}' &         ! rectangle with bottom-left and top-right points
				//'struct Y{ba: R, p: P}' &          ! pyramid with base rect and a point
				//'let p1 = P{x=6, y=13, z=0};' &
				//'let p2 = P{x=9, y=17, z=0};' &
				//'let p3 = P{x=7, y=15, z=5};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let y1 = Y{ba=r1,  p=p3};' &
				//'let o = y1.p.z;' &
				, quiet) == '5', &
			eval(''                         &                 ! 44
				//'struct P{x:i32, y:i32, z:i32}' &  ! point
				//'struct R{bl: P, tr: P}' &         ! rectangle with bottom-left and top-right points
				//'struct Y{ba: R, p: P}' &          ! pyramid with base rect and a point
				//'let p1 = P{x=6, y=13, z=0};' &
				//'let p2 = P{x=9, y=17, z=0};' &
				//'let p3 = P{x=7, y=15, z=5};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let y1 = Y{ba=r1,  p=p3};' &
				//'y1.ba.tr.x = 10;' &
				//'return y1.ba.tr.x;' &
				, quiet) == '10', &
			eval(''                         &                 ! 45
				//'struct P{x:i32, y:i32, z:i32}' &  ! point
				//'struct R{bl: P, tr: P}' &         ! rectangle with bottom-left and top-right points
				//'struct Y{ba: R, p: P}' &          ! pyramid with base rect and a point
				//'let p1 = P{x=6, y=13, z=0};' &
				//'let p2 = P{x=9, y=17, z=0};' &
				//'let p3 = P{x=7, y=15, z=5};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let y1 = Y{ba=r1,  p=p3};' &
				//'y1.ba.bl.y += 1;' &
				//'return y1.ba.bl.y;' &
				, quiet) == '14', &
			eval(''                         &                 ! 46
				//'struct P{x:i32, y:i32, z:i32}' &  ! point
				//'struct R{bl: P, tr: P}' &         ! rectangle with bottom-left and top-right points
				//'struct Y{ba: R, p: P}' &          ! pyramid with base rect and a point
				//'let p1 = P{x=6, y=13, z=0};' &
				//'let p2 = P{x=9, y=17, z=0};' &
				//'let p3 = P{x=7, y=15, z=5};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let y1 = Y{ba=r1,  p=p3};' &
				//'y1.p.z -= y1.ba.tr.x;' &
				//'return y1.p.z;' &
				, quiet) == '-4', &
			eval(''                         &                 ! 47
				//'struct P{z:i32, x:i32, y:i32}' &  ! point with members in weird order
				//'struct R{bl: P, tr: P}' &
				//'struct Y{ba: R, p: P}' &
				//'let p1 = P{x=6, y=13, z=0};' &
				//'let p2 = P{x=9, y=17, z=0};' &
				//'let p3 = P{x=7, y=15, z=5};' &
				//'let r1 = R{bl=p1, tr=p2};' &
				//'let y1 = Y{ba=r1,  p=p3};' &
				//'y1.p.z -= y1.ba.tr.x;' &
				//'return y1.p.z;' &
				, quiet) == '-4', &
			eval('' &
				//'struct D{y:i32, m:str, d:i32}' &           ! 48
			    //'fn get_d(): D {return D{y=2024, m="Sep", d=21};}' &
			    //'let d0 = get_d();' &
			    //'return d0.m;' &
				, quiet) == 'Sep', &
			! Explicit-shape struct array literal.  This used to be an
			! internal I18 error
			eval('struct P{x:i32} let a = [P{x=1}, P{x=2}, P{x=3}, P{x=4}; 2, 2];' &
				//'return a[1,0].x * 10 + a[0,1].x;', quiet) == '23', &
			eval('struct P{x:i32} let a = [P{x=1}, P{x=2}; 2, 1];' &
				//'return size(a, 0) * 10 + size(a, 1);', quiet) == '21', &
			eval('struct P{x:i32} let p = P{x=9}; let a = [p, p; 2, 1];' &
				//'a[0,0].x = 5; return p.x * 10 + a[0,0].x;', quiet) == '95', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests1 = tests1(1: size(tests1) - 1)
	tests2 = tests2(1: size(tests2) - 1)
	!print *, "number of "//label//" tests = ", size(tests)

	! Cat sub arrays
	tests = [tests1, tests2]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_struct

!===============================================================================

subroutine unit_test_struct_arr1(npass, nfail)

	! TODO: this is split into multiple parts to avoid compiler warnings about
	! >255 continuation lines (which both gfort and ifort have no real issue
	! with).  For logging, it would be cleaner to split the array but not the
	! subroutine.  Concatenate the bool arrays before calling unit_test_coda()
	! all within one subroutine, as in unit_test_struct()

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	! This tests both structs of arrays and arrays of structs.  There are
	! limited structs of arrays covered in unit_test_struct(), but more complex
	! cases are covered here
	character(len = *), parameter :: label = 'structs/arrays part 1'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval(''                         &                 ! 1
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'return v1.v[0];' &
				, quiet) == '6', &
			eval(''                         &                 ! 2
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'return v1.v[1];' &
				, quiet) == '2', &
			eval(''                         &                 ! 3
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'return v1.v[1] + 1;' &
				, quiet) == '3', &
			eval(''                         &                 ! 4
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'v1.v = [3, 1, 2];' &
				//'return v1.v[0] + v1.v[1];' &
				, quiet) == '4', &
			eval(''                         &                 ! 5
				//'struct V{v:[i32;:], name:str,}' &
				//'let v1 = V{v=[6,2,5], name="myvec1"};' &
				//'let x = v1.v[1] + [3, 2, 1];' &
				, quiet) == '[5, 4, 3]', &
			eval(''                         &                 ! 6
				//'struct V{v:[i32;:], name:str,}' &  ! vector
				//'struct L{s:V, e:V}'             &  ! line with start and end vectors
				//'let v1 = V{v=[3,2,1], name="myvec1"};' &
				//'let v2 = V{v=[6,2,5], name="myvec2"};' &
				//'let l1 = L{s=v1, e=v2};' &
				//'return l1.s.v[0];' &
				, quiet) == '3', &
			eval(''                         &                 ! 7
				//'struct V{v:[i32;:], name:str,}' &  ! vector
				//'struct L{s:V, e:V}'             &  ! line with start and end vectors
				//'let v1 = V{v=[3,2,1], name="myvec1"};' &
				//'let v2 = V{v=[6,2,5], name="myvec2"};' &
				//'let l1 = L{s=v1, e=v2};' &
				//'return l1.e.v[1];' &
				, quiet) == '2', &
			eval(''                         &                 ! 8
				//'struct V{v:[i32;:], name:str,}' &  ! vector
				//'struct L{s:V, e:V}'             &  ! line with start and end vectors
				//'let v1 = V{v=[3,2,1], name="myvec1"};' &
				//'let v2 = V{v=[6,2,5], name="myvec2"};' &
				//'let l1 = L{s=v1, e=v2};' &
				//'return l1.e.name;' &
				, quiet) == 'myvec2', &
			eval(''                         &                 ! 9
				//'struct P{x:i32, y:i32,}' &  ! point
				//'let p1 = P{x=6, y=13,};' &
				//'let ps = [p1; 2];' &
				//'let po = ps[0];' &
				//'return po.x;' &
				, quiet) == '6', &
			eval(''                         &                 ! 10
				//'struct P{x:i32, y:i32,}' &  ! point
				//'let p1 = P{x=6, y=13,};' &
				//'let ps = [p1; 2];' &        ! ps is an array of 2 copies of p1
				//'let po = ps[1];' &
				//'return po.y;' &
				, quiet) == '13', &
			eval(''                         &                 ! 11
				//'struct P{x:i32, y:i32,}' &  ! point
				//'let p1 = P{x=6, y=13,};' &
				//'let ps = [p1; 2];' &        ! ps is an array of 2 copies of p1
				//'return ps[0].x;' &
				, quiet) == '6', &
			eval(''                         &                 ! 12
				//'struct P{x:i32, y:i32,}' &  ! point
				//'let p1 = P{x=6, y=13,};' &
				//'let ps = [p1; 2];' &        ! ps is an array of 2 copies of p1
				//'return ps[1].y;' &
				, quiet) == '13', &
			eval(''                         &                 ! 13
				//'struct P{x:i32, y:i32,}' &  ! point
				//'let p1 = P{x=6, y=13,};' &
				//'let p2 = P{x=4, y=15,};' &
				//'let ps = [p1, p2];' &
				//'return ps[0].x;' &
				, quiet) == '6', &
			eval(''                         &                 ! 14
				//'struct P{x:i32, y:i32,}' &  ! point
				//'let p1 = P{x=6, y=13,};' &
				//'let p2 = P{x=4, y=15,};' &
				//'let ps = [p1, p2];' &
				//'return ps[1].y;' &
				, quiet) == '15', &
			eval(''                         &                 ! 15
				//'struct P{y:i32, x:i32,}' &  ! point in weird order
				//'let p1 = P{x=6, y=13,};' &
				//'let p2 = P{x=4, y=15,};' &
				//'let ps = [p1, p2];' &
				//'return ps[1].y;' &
				, quiet) == '15', &
			eval(''                         &                 ! 16
				//'struct P{x:i32, y:i32,}' &  ! point
				//'struct L{s:P, e:P}'      &  ! line
				//'let p1 = P{x= 6, y=13,};' &
				//'let p2 = P{x= 4, y=15,};' &
				//'let p3 = P{x=16, y=18,};' &
				//'let p4 = P{x=14, y=20,};' &
				//'let l1 = L{s = p1, e = p2};' &
				//'let l2 = L{s = p3, e = p4};' &
				//'let ls = [l1, l2];' &
				//'return ls[0].e.x;' &
				, quiet) == '4', &
			eval(''                         &                 ! 17
				//'struct P{x:i32, y:i32,}' &  ! point
				//'struct L{s:P, e:P}'      &  ! line
				//'let p1 = P{x= 6, y=13,};' &
				//'let p2 = P{x= 4, y=15,};' &
				//'let p3 = P{x=16, y=18,};' &
				//'let p4 = P{x=14, y=20,};' &
				//'let l1 = L{s = p1, e = p2};' &
				//'let l2 = L{s = p3, e = p4};' &
				//'let ls = [l1, l2];' &
				//'return ls[1].s.y;' &
				, quiet) == '18', &
			eval(''                         &                 ! 18
				//'struct P{v:[i32;:], s:str,}' &  ! point
				//'let p1 = P{v=[6, 13], s="pt1"};' &
				//'let p2 = P{v=[4, 15], s="pt2"};' &
				//'let ps = [p1, p2];' &
				//'return ps[0].v[1];' &
				, quiet) == '13', &
			eval(''                         &                 ! 19
				//'struct P{v:[i32;:], s:str,}' &  ! point
				//'let p1 = P{v=[6, 13], s="pt1"};' &
				//'let p2 = P{v=[4, 15], s="pt2"};' &
				//'let ps = [p1, p2];' &
				//'return ps[1].v[0];' &
				, quiet) == '4', &
			eval(''                         &                 ! 20
				//'struct P{v:[i32;:], s:str,}' &  ! point
				//'let p1 = P{v=[6, 13], s="pt1"};' &
				//'let p2 = P{v=[4, 15], s="pt2"};' &
				//'let ps = [p1, p2];' &
				//'return ps[1].s;' &
				, quiet) == 'pt2', &
			eval(''                         &                 ! 21
				//'struct P{v:[i32;:], s:str,}' &  ! point
				//'struct L{s:P, e:P}'      &      ! line
				//'let p1 = P{v=[ 6, 13], s="pt1"};' &
				//'let p2 = P{v=[ 4, 15], s="pt2"};' &
				//'let p3 = P{v=[16, 18], s="pt3"};' &
				//'let p4 = P{v=[14, 20], s="pt4"};' &
				//'let l1 = L{s = p1, e = p2};' &
				//'let l2 = L{s = p3, e = p4};' &
				//'let ls = [l1, l2];' &
				//'return ls[1].s.v[1];' &
				, quiet) == '18', &
			eval(''                         &                 ! 22
				//'struct P{v:[i32;:], s:str,}' &  ! point
				//'let p1 = P{v=[6, 13], s="pt1"};' &
				//'let p2 = P{v=[4, 15], s="pt2"};' &
				//'let ps = [p1, p2];' &
				//'ps[1].v[0] = 3;' &     ! dot/subscript expr on lhs
				//'return ps[1].v[0];' &
				, quiet) == '3', &
			eval(''                         &                 ! 23
				//'struct P{v:[i32;:], s:str,}' &  ! point
				//'let p1 = P{v=[6, 13], s="pt1"};' &
				//'let p2 = P{v=[4, 15], s="pt2"};' &
				//'let ps = [p1, p2];' &
				//'ps[1].v[0] -= 1;' &
				//'return ps[1].v[0];' &
				, quiet) == '3', &
			eval(''                         &                 ! 24
				//'struct P{v:[i32;:], s:str,}' &  ! point
				//'struct L{s:P, e:P}'      &      ! line
				//'let p1 = P{v=[ 6, 13], s="pt1"};' &
				//'let p2 = P{v=[ 4, 15], s="pt2"};' &
				//'let p3 = P{v=[16, 18], s="pt3"};' &
				//'let p4 = P{v=[14, 20], s="pt4"};' &
				//'let l1 = L{s = p1, e = p2};' &
				//'let l2 = L{s = p3, e = p4};' &
				//'let ls = [l1, l2];' &
				//'ls[1].s.v[1] = 19;' &
				//'return ls[1].s.v[1];' &
				, quiet) == '19', &
			eval(''                         &                 ! 25
				//'struct S{v:[i32;:],}' &
				//'let s = S{v=[1,2,3,4,5]};' &
				//'s.v[1:3] = [20, 30];' &
				//'return s.v[1] + s.v[2];' &
				, quiet) == '50', &
			eval(''                         &                 ! 26
				//'struct S{v:[i32;:],}' &
				//'let s = S{v=[1,2,3,4,5]};' &
				//'s.v[:] = [9,8,7,6,5];' &
				//'return s.v[0] + s.v[4];' &
				, quiet) == '14', &
			eval(''                         &                 ! 27: step [lower:step:upper]
				//'struct S{v:[i32;:],}' &
				//'let s = S{v=[0,0,0,0,0]};' &
				//'s.v[0:2:5] = [7,8,9];' &
				//'return s.v[0] + s.v[2] + s.v[4];' &
				, quiet) == '24', &
			eval(''                         &                 ! 28: Branch A outer subscript
				//'struct S{v:[i32;:], s:str,}' &
				//'let ps = [S{v=[1,2,3], s="a"}, S{v=[4,5,6], s="b"}];' &
				//'ps[1].v[0:2] = [20, 30];' &
				//'return ps[1].v[0] + ps[1].v[1];' &
				, quiet) == '50', &
			eval(''                         &                 ! 29: vector subscript read on struct field
				//'struct S{v:[i32;:],}' &
				//'let s = S{v=[0:10:100]};' &
				//'return s.v[[3,6,7]];' &
				, quiet) == '[30, 60, 70]', &
			eval(''                         &                 ! 30: vector subscript write on struct field
				//'struct S{v:[i32;:],}' &
				//'let s = S{v=[1,2,3,4,5]};' &
				//'s.v[[0,2]] = [99,88];' &
				//'return s.v[0] + s.v[2];' &
				, quiet) == '187', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! I developed LHS dot exprs almost all at once, so I might have missed some
	! cases. For RHS dot exprs I did it piece-by-piece and added tests as I went

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)
	!print *, "number of "//label//" tests = ", size(tests)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_struct_arr1
subroutine unit_test_struct_arr2(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	! This tests both structs of arrays and arrays of structs.  There are
	! limited structs of arrays covered in unit_test_struct(), but more complex
	! cases are covered here
	character(len = *), parameter :: label = 'structs/arrays part 2'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval(''                         &                 ! 25
				//'struct P{v:[i32;:], s:str,}' &  ! point
				//'struct L{s:P, e:P}'      &      ! line
				//'let p1 = P{v=[ 6, 13], s="pt1"};' &
				//'let p2 = P{v=[ 4, 15], s="pt2"};' &
				//'let p3 = P{v=[16, 18], s="pt3"};' &
				//'let p4 = P{v=[14, 20], s="pt4"};' &
				//'let l1 = L{s = p1, e = p2};' &
				//'let l2 = L{s = p3, e = p4};' &
				//'let ls = [l1, l2];' &
				//'ls[1].s.v[1] += 1;' &
				//'return ls[1].s.v[1];' &
				, quiet) == '19', &
			eval(''                         &                 ! 26
				//'struct P{x:i32, y:i32,}' &  ! point
				//'struct L{s:P, e:P}'      &  ! line
				//'let p1 = P{x= 6, y=13,};' &
				//'let p2 = P{x= 4, y=15,};' &
				//'let p3 = P{x=16, y=18,};' &
				//'let p4 = P{x=14, y=20,};' &
				//'let l1 = L{s = p1, e = p2};' &
				//'let l2 = L{s = p3, e = p4};' &
				//'let ls = [l1, l2];' &
				//'ls[1].s.y = 21;' &
				//'return ls[1].s.y;' &
				, quiet) == '21', &
			eval(''                         &                 ! 27
				//'struct P{x:i32, y:i32,}' &  ! point
				//'struct L{s:P, e:P}'      &  ! line
				//'let p1 = P{x= 6, y=13,};' &
				//'let p2 = P{x= 4, y=15,};' &
				//'let p3 = P{x=16, y=18,};' &
				//'let p4 = P{x=14, y=20,};' &
				//'let l1 = L{s = p1, e = p2};' &
				//'let l2 = L{s = p3, e = p4};' &
				//'let ls = [l1, l2];' &
				//'ls[1].s.y += p1.x / 2;' &
				//'return ls[1].s.y;' &
				, quiet) == '21', &
			eval(''                         &                 ! 28
				//'struct P{v:[i32; :], s:str,}' &  ! point
				//'struct G{x:[P  ; :], s:str,}' &  ! polyGon of points
				//'let p0 = P{v=[6, 13], s="pta"};' &
				//'let p1 = P{v=[4, 15], s="ptb"};' &
				//'let p2 = P{v=[3, 17], s="ptc"};' &
				//'let g0 = G{x=[p0, p1, p2], s="tri"};' &
				//'return g0.x[0].v[0];' &
				, quiet) == '6', &
			eval(''                         &                 ! 29
				//'struct P{v:[i32; :], s:str,}' &  ! point
				//'struct G{x:[P  ; :], s:str,}' &  ! polyGon of points
				//'let p0 = P{v=[6, 13], s="pta"};' &
				//'let p1 = P{v=[4, 15], s="ptb"};' &
				//'let p2 = P{v=[3, 17], s="ptc"};' &
				//'let g0 = G{x=[p0, p1, p2], s="tri"};' &
				//'return g0.x[2].v[1];' &
				, quiet) == '17', &
			eval(''                         &                 ! 30
				//'struct P{v:[i32; :], s:str,}' &  ! point
				//'struct G{x:[P  ; :], s:str,}' &  ! polyGon of points
				//'let p0 = P{v=[6, 13], s="pta"};' &
				//'let p1 = P{v=[4, 15], s="ptb"};' &
				//'let p2 = P{v=[3, 17], s="ptc"};' &
				//'let g0 = G{x=[p0, p1, p2], s="tri"};' &
				//'g0.x[0].v[0] = 7;' &
				//'return g0.x[0].v[0];' &
				, quiet) == '7', &
			eval(''                         &                 ! 31
				//'struct P{v:[i32; :], s:str,}' &  ! point
				//'struct G{x:[P  ; :], s:str,}' &  ! polyGon of points
				//'let p0 = P{v=[6, 13], s="pta"};' &
				//'let p1 = P{v=[4, 15], s="ptb"};' &
				//'let p2 = P{v=[3, 17], s="ptc"};' &
				//'let g0 = G{x=[p0, p1, p2], s="tri"};' &
				//'g0.x[2].v[1] += 1;' &
				//'return g0.x[2].v[1];' &
				, quiet) == '18', &
			eval(''                         &                 ! 32
				//'struct P{v:[i32; :], s:str,}' &  ! point
				//'struct G{x:[P  ; :], s:str,}' &  ! polyGon of points
				//'let p0 = P{v=[6, 13], s="pta"};' &
				//'let p1 = P{v=[4, 15], s="ptb"};' &
				//'let p2 = P{v=[3, 17], s="ptc"};' &
				//'let g0 = G{x=[p0, p1, p2], s="tri"};' &
				//'g0.x[2].v = [2, 19];' &
				//'return g0.x[2].v;' &
				, quiet) == '[2, 19]', &
			eval('' &                                         ! 33
				//'struct A{a: i32}' &
				//'struct B{b: A}' &
				//'struct C{c: B}' &
				//'struct D{d: C}' &
				//'struct E{e: D}' &      ! order-5 struct
				//'let a = A{a = 42};' &
				//'let b = B{b = a};' &
				//'let c = C{c = b};' &
				//'let d = D{d = c};' &
				//'let e = E{e = d};' &
				//'return e.e.d.c.b.a;' &
				, quiet) == '42', &
			eval('' &                                         ! 34
				//'struct A{a: i32}' &
				//'struct B{b: A}' &
				//'struct C{c: [B;:]}' &  ! middle array
				//'struct D{d: C}' &
				//'struct E{e: D}' &      ! order-5 struct
				//'let a = A{a = 42};' &
				//'let b = B{b = a};' &
				//'let c = C{c = [b]};' &
				//'let d = D{d = c};' &
				//'let e = E{e = d};' &
				//'return e.e.d.c[0].b.a;' &
				, quiet) == '42', &
			eval('' &                                         ! 35
				//'struct A{a: [i32;:]}' & ! inner-most array
				//'struct B{b: A}' &
				//'struct C{c: B}' &
				//'struct D{d: C}' &
				//'struct E{e: D}' &       ! order-5 struct
				//'let a = A{a = [42]};' &
				//'let b = B{b = a};' &
				//'let c = C{c = b};' &
				//'let d = D{d = c};' &
				//'let e = E{e = d};' &
				//'return e.e.d.c.b.a[0];' &
				, quiet) == '42', &
			eval('' &                                         ! 36
				//'struct A{a: i32}' &
				//'struct B{b: A}' &
				//'struct C{c: B}' &
				//'struct D{d: C}' &
				//'struct E{e: D}' &      ! order-5 struct, outer-most array
				//'let a = A{a = 42};' &
				//'let b = B{b = a};' &
				//'let c = C{c = b};' &
				//'let d = D{d = c};' &
				//'let e = [E{e = d}];' &
				//'return e[0].e.d.c.b.a;' &
				, quiet) == '42', &
			eval('' &                                         ! 37
				//'struct A{a: [i32;:]}' &
				//'struct B{b: [A;:]}' &
				//'struct C{c: [B;:]}' &
				//'struct D{d: [C;:]}' &
				//'struct E{e: [D;:]}' &      ! order-5 struct, all arrays
				//'let a = A{a = [42]};' &
				//'let b = B{b = [a]};' &
				//'let c = C{c = [b]};' &
				//'let d = D{d = [c]};' &
				//'let e = [E{e = [d]}];' &
				//'return e[0].e[0].d[0].c[0].b[0].a[0];' &
				, quiet) == '42', &
			eval('' &                                         ! 38
				//'struct A{a: i32}' &
				//'struct B{b: [A;:]}' &
				//'struct C{c: B}' &
				//'struct D{d: [C;:]}' &
				//'struct E{e: D}' &      ! order-5 struct, alternating arrays
				//'let a = A{a = 1337};' &
				//'let b = B{b = [a]};' &
				//'let c = C{c = b};' &
				//'let d = D{d = [c]};' &
				//'let e = [E{e = d}];' &
				//'return e[0].e.d[0].c.b[0].a;' &
				, quiet) == '1337', &
			eval('' &                                         ! 39
				//'struct A{a: [i32;:]}' &
				//'struct B{b: A}' &
				//'struct C{c: [B;:]}' &
				//'struct D{d: C}' &
				//'struct E{e: [D;:]}' &      ! order-5 struct, alternating arrays the other way
				//'let a = A{a = [42]};' &
				//'let b = B{b = a};' &
				//'let c = C{c = [b]};' &
				//'let d = D{d = c};' &
				//'let e = E{e = [d]};' &
				//'return e.e[0].d.c[0].b.a[0];' &
				, quiet) == '42', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! I developed LHS dot exprs almost all at once, so I might have missed some
	! cases. For RHS dot exprs I did it piece-by-piece and added tests as I went

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)
	!print *, "number of "//label//" tests = ", size(tests)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_struct_arr2
subroutine unit_test_struct_arr3(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	! This tests both structs of arrays and arrays of structs.  There are
	! limited structs of arrays covered in unit_test_struct(), but more complex
	! cases are covered here
	character(len = *), parameter :: label = 'structs/arrays part 3'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			eval('' &                                         ! 40
				//'struct A{a: i32}' &
				//'struct B{b: A}' &
				//'struct C{c: B}' &
				//'struct D{d: C}' &
				//'struct E{e: D}' &      ! order-5 struct
				//'let a = A{a = 42};' &
				//'let b = B{b = a};' &
				//'let c = C{c = b};' &
				//'let d = D{d = c};' &
				//'let e = E{e = d};' &
				//'e.e.d.c.b.a = 69;' &
				//'return e.e.d.c.b.a;' &
				, quiet) == '69', &
			eval('' &                                         ! 41
				//'struct A{a: i32}' &
				//'struct B{b: A}' &
				//'struct C{c: [B;:]}' &  ! middle array
				//'struct D{d: C}' &
				//'struct E{e: D}' &      ! order-5 struct
				//'let a = A{a = 42};' &
				//'let b = B{b = a};' &
				//'let c = C{c = [b]};' &
				//'let d = D{d = c};' &
				//'let e = E{e = d};' &
				//'e.e.d.c[0].b.a = 69;' &
				//'return e.e.d.c[0].b.a;' &
				, quiet) == '69', &
			eval('' &                                         ! 42
				//'struct A{a: [i32;:]}' & ! inner-most array
				//'struct B{b: A}' &
				//'struct C{c: B}' &
				//'struct D{d: C}' &
				//'struct E{e: D}' &       ! order-5 struct
				//'let a = A{a = [42]};' &
				//'let b = B{b = a};' &
				//'let c = C{c = b};' &
				//'let d = D{d = c};' &
				//'let e = E{e = d};' &
				//'e.e.d.c.b.a[0] = 69;' &
				//'return e.e.d.c.b.a[0];' &
				, quiet) == '69', &
			eval('' &                                         ! 43
				//'struct A{a: i32}' &
				//'struct B{b: A}' &
				//'struct C{c: B}' &
				//'struct D{d: C}' &
				//'struct E{e: D}' &      ! order-5 struct, outer-most array
				//'let a = A{a = 42};' &
				//'let b = B{b = a};' &
				//'let c = C{c = b};' &
				//'let d = D{d = c};' &
				//'let e = [E{e = d}];' &
				//'e[0].e.d.c.b.a = 69;' &
				//'return e[0].e.d.c.b.a;' &
				, quiet) == '69', &
			eval('' &                                         ! 44
				//'struct A{a: [i32;:]}' &
				//'struct B{b: [A;:]}' &
				//'struct C{c: [B;:]}' &
				//'struct D{d: [C;:]}' &
				//'struct E{e: [D;:]}' &      ! order-5 struct, all arrays
				//'let a = A{a = [42]};' &
				//'let b = B{b = [a]};' &
				//'let c = C{c = [b]};' &
				//'let d = D{d = [c]};' &
				//'let e = [E{e = [d]}];' &
				//'e[0].e[0].d[0].c[0].b[0].a[0] = 69;' &
				//'return e[0].e[0].d[0].c[0].b[0].a[0];' &
				, quiet) == '69', &
			eval('' &                                         ! 45
				//'struct A{a: i32}' &
				//'struct B{b: [A;:]}' &
				//'struct C{c: B}' &
				//'struct D{d: [C;:]}' &
				//'struct E{e: D}' &      ! order-5 struct, alternating arrays
				//'let a = A{a = 1337};' &
				//'let b = B{b = [a]};' &
				//'let c = C{c = b};' &
				//'let d = D{d = [c]};' &
				//'let e = [E{e = d}];' &
				//'e[0].e.d[0].c.b[0].a = 420;' &
				//'return e[0].e.d[0].c.b[0].a;' &
				, quiet) == '420', &
			eval('' &                                         ! 46
				//'struct A{a: [i32;:]}' &
				//'struct B{b: A}' &
				//'struct C{c: [B;:]}' &
				//'struct D{d: C}' &
				//'struct E{e: [D;:]}' &      ! order-5 struct, alternating arrays the other way
				//'let a = A{a = [42]};' &
				//'let b = B{b = a};' &
				//'let c = C{c = [b]};' &
				//'let d = D{d = c};' &
				//'let e = E{e = [d]};' &
				//'e.e[0].d.c[0].b.a[0] += 27;' &
				//'return e.e[0].d.c[0].b.a[0];' &
				, quiet) == '69', &
			eval(''                         &                 ! 47
				//'struct P{v:[i32; :],}' &  ! point
				//'let p0 = P{v=[6, 13]};' &
				//'let p1 = P{v=[4, 15]};' &
				//'let p2 = P{v=[3, 17]};' &
				//'let ps = [p0, p1];' &
				//'ps[0] = p2;' &
				//'return ps[1].v;' &
				, quiet) == '[4, 15]', &
			eval(''                         &                 ! 48
				//'struct P{v:[i32; :],}' &  ! point
				//'let p0 = P{v=[6, 13]};' &
				//'let p1 = P{v=[4, 15]};' &
				//'let p2 = P{v=[3, 17]};' &
				//'let ps = [p0, p1];' &
				//'ps[0] = p2;' &
				//'return ps[0].v;' &
				, quiet) == '[3, 17]', &
			eval('' &
				//'struct D{y:i32, m:str, d:i32}' &           ! 49
			    //'fn get_ds(): [D;:] {'&
				//'    let d0 = D{y=2024, m="Sep", d=21};' &
				//'    let d1 = D{y=1990, m="Aug", d=2};' &
				//'    return [d0, d1];' &
				//'}' &
			    //'let ds = get_ds();' &
			    //'return ds[1].m;' &
				, quiet) == 'Aug', &
			eval('' &
				//'struct D{y:i32, m:str, d:i32}' &           ! 50
			    //'fn get_ds(): [D;:] {'&
				//'    let d0 = D{y=2024, m="Sep", d=21};' &
				//'    let d1 = D{y=1990, m="Aug", d=2};' &
				//'    return [d0, d1];' &
				//'}' &
			    //'let ds = get_ds();' &
			    //'return ds[0].d;' &
				, quiet) == '21', &
			eval('' &                                         ! 51
				//'struct A{a: i32}' &
				//'struct B{b: A}' &
				//'struct C{c: B}' &
				//'struct D{d: C}' &
				//'struct E{e: D}' &      ! order-5 struct
				//'fn extract_a(x: E): i32 { return x.e.d.c.b.a; }' &
				//'let a = A{a = 42};' &
				//'let b = B{b = a};' &
				//'let c = C{c = b};' &
				//'let d = D{d = c};' &
				//'let e = E{e = d};' &
				//'return extract_a(e);' &
				, quiet = .false.) == '42', &
			eval('' &
				//'struct D{y:i32, m:str, d:i32}' &           ! 52
				//'let d0 = D{y=2024, m="Sep", d=21};' &
			    //'let c = d0.m[0];' &
			    //'return c;' &
				, quiet) == 'S', &
			eval('' &
				//'struct D{y:i32, m:str, d:i32}' &           ! 53
				//'let d0 = D{y=2024, m="Sep", d=21};' &
			    //'let c = d0.m[1];' &
			    //'return c;' &
				, quiet) == 'e', &
			eval('' &
				//'struct D{y:i32, m:str, d:i32}' &           ! 54
				//'let d0 = D{y=2024, m="Sep", d=21};' &
			    //'d0.m[0] = "P";' &
			    //'return d0.m;' &
				, quiet) == 'Pep', &
			eval('' &
				//'struct D{y:i32, m:str, d:i32}' &           ! 55
				//'let d0 = D{y=2024, m="Sep", d=21};' &
			    //'d0.m[2] = "a";' &
			    //'return d0.m;' &
				, quiet) == 'Sea', &

			! Regression: an empty reversed-stepped slice on a struct field
			! array used to wrongly return a 1-element result (e.g. [14])
			! because get_field_slice_val/set_field_slice_val computed the
			! slice length as max(0_8, divceil(...)), and divceil() rounds a
			! negative numerator toward zero instead of down -- see
			! slice_len() in runtime.f90.  The same slice on a plain array
			! (eval_slice_rank1's guarded divceil, unaffected by this bug)
			! already correctly returns [], so this pins struct fields to
			! the same answer
			eval('' &
				//'struct S{v:[i32;:]}' &
				//'let s = S{v=[10,11,12,13,14,15]};' &
				//'return s.v[4:2:3];' &
				, quiet) == '[]', &
			eval('let a = [10,11,12,13,14,15]; return a[4:2:3];', quiet) == '[]', &

			! Regression: array literals of struct (or enum) arrays are
			! concatenated like primitive arrays.  They used to build a nested
			! array instead, with the same length as the number of elements,
			! so e.g. `pts = [pts, [p]]` never grew and `pts[0]` printed as a
			! struct wrapping a struct
			eval('' &
				//'struct P{x: i32}' &
				//'let a = [P{x=1}, P{x=2}];' &
				//'let b = [a, a];' &
				//'return size(b, 0);' &
				, quiet) == '4', &
			eval('' &
				//'struct P{x: i32}' &
				//'let a = [P{x=1}, P{x=2}];' &
				//'let b = [a, [P{x=3}], a];' &
				//'return str(size(b, 0))+" "+str(b[2].x)+" "+str(b[4].x);' &
				, quiet) == '5 3 2', &
			eval('' &
				//'struct P{x: i32}' &
				//'let pts = [P{x=0}];' &
				//'for i in [1: 4]' &
				//'{ pts = [pts, [P{x=i}]]; }' &
				//'return str(size(pts, 0))+" "+str(pts[0].x)+" "+str(pts[3].x);' &
				, quiet) == '4 0 3', &
			! An empty array is concatenated too, not just a one-element array
			eval('' &
				//'struct P{x: i32}' &
				//'let e = [P{x=1}; 0];' &
				//'let b = [e, [P{x=7}]];' &
				//'return str(size(b, 0))+" "+str(b[0].x);' &
				, quiet) == '1 7', &
			! The elements are deep copies of the originals
			eval('' &
				//'struct P{x: [i32;:]}' &
				//'let a = [P{x=[1,2]}];' &
				//'let b = [a, a];' &
				//'b[0].x[0] = 99;' &
				//'return str(a[0].x[0])+" "+str(b[1].x[0])+" "+str(b[0].x[0]);' &
				, quiet) == '1 1 99', &
			eval('' &
				//'enum C{R, G, B}' &
				//'let a = [C.R, C.G];' &
				//'let b = [a, [C.B], a];' &
				//'return str(size(b, 0))+" "+str(b[2])+" "+str(b[4]);' &
				, quiet) == '5 C.B C.G', &
			! Assigning a scalar struct to a whole array of structs broadcasts
			! it to every element (c.f. assign_value_t in math.f90)
			eval('struct P{x: i32} let a = [P{x = 1}; 3]; a = P{x = 5};' &
				//'a[0].x + a[1].x + a[2].x;', quiet) == '15', &
			eval('struct P{x: i32} let a = [P{x = 1}; 2, 2]; a = P{x = 7};' &
				//'a[0,0].x + a[1,1].x;', quiet) == '14', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! I developed LHS dot exprs almost all at once, so I might have missed some
	! cases. For RHS dot exprs I did it piece-by-piece and added tests as I went

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)
	!print *, "number of "//label//" tests = ", size(tests)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_struct_arr3

!===============================================================================

subroutine unit_test_struct_str(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'struct str formatting'

	character(len = :), allocatable :: decl, printed1, printed2

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! Struct to str conversion labels each member by name (`x = 6`), and,
	! inside a struct, quotes/escapes str members and suffixes f32/i64
	! scalars (`'f32`/`'i64`) -- so that print output can be pasted back in
	! as valid syntran source.  This is only a separate test group from other
	! struct tests for historical reasons (it used to be flagged as subject
	! to change)

	tests = &
		[   &
			eval( 'struct P{x:i32, y:i32,}' &                 ! 1
			    //'let p1 = P{x=6, y=13};' &
			    //'p1;', quiet) == 'P{x = 6, y = 13}', &
			eval(''                         &                 ! 2
				//'struct P{x:i32, y:i32,}' &  ! point
				//'let p1 = P{x=6, y=13,};' &
				//'let ps = [p1; 2];' &        ! ps is an array of 2 copies of p1
				//'return ps[0];' &
				, quiet) == 'P{x = 6, y = 13}', &
			eval(''                         &                 ! 3
				//'struct P{x:i32, y:i32,}' &
				//'let p1 = P{x=6, y=13,};' &
				//'let p2 = P{x=4, y=15,};' &
				//'let ps = [p1, p2];' &
				//'return ps;' &
				, quiet) == '[P{x = 6, y = 13}, P{x = 4, y = 15}]', &

			! Uniform struct array (bug found alongside this feature: element
			! type/name/cookie weren't set, so whole-array printing crashed
			! to "<invalid_value>" even though indexing worked)
			eval(''                          &                ! 4
				//'struct Q{n:i32}' &
				//'let a = [Q{n=2}; 3];' &
				//'return a;' &
				, quiet) == '[Q{n = 2}, Q{n = 2}, Q{n = 2}]', &

			! str member is quoted, with an embedded quote doubled
			eval(''                          &                ! 5
				//'struct S{s:str}' &
				//'let s1 = S{s="he said ""hi"""};' &
				//'return s1;' &
				, quiet) == 'S{s = "he said ""hi"""}', &

			! Negative control: a bare (non-member) str is still unquoted
			eval('"hello";', quiet) == 'hello', &             ! 6

			! Negative control: reading a str member back out is unquoted --
			! quoting is contextual (struct printing), not a sticky property
			! of the value
			eval(''                          &                ! 7
				//'struct S{s:str}' &
				//'let s1 = S{s="he said ""hi"""};' &
				//'return s1.s;' &
				, quiet) == 'he said "hi"', &

			! [str; :] member
			eval(''                          &                ! 8
				//'struct P{v:[str;:]}' &
				//'let p = P{v=["a","b"]};' &
				//'return p;' &
				, quiet) == 'P{v = ["a", "b"]}', &

			! f32/i64 scalar members get a round-trip type suffix
			eval(''                          &                ! 9
				//'struct P{a:f32, c:i64}' &
				//'let p = P{a=1.5f, c=7''i64};' &
				//'return p;' &
				, quiet) == 'P{a = 1.500000E+00''f32, c = 7''i64}', &

			! [f32; :] / [i64; :] members also get the suffix, per element
			eval(''                          &                ! 10
				//'struct P{fs:[f32;:], is:[i64;:]}' &
				//'let p = P{fs=[1.5f,2.5f], is=[1''i64,2''i64]};' &
				//'return p;' &
				, quiet) == 'P{fs = [1.500000E+00''f32, 2.500000E+00''f32], ' &
				         // 'is = [1''i64, 2''i64]}', &

			! Nested struct member
			eval(''                          &                ! 11
				//'struct Q{n:i32}' &
				//'struct P{q:Q, s:str}' &
				//'let p = P{q=Q{n=1}, s="a"};' &
				//'return p;' &
				, quiet) == 'P{q = Q{n = 1}, s = "a"}', &

			! Enum member (already valid syntax; no quoting/suffix needed)
			eval(''                          &                ! 12
				//'enum Color{red, green}' &
				//'struct P{c:Color}' &
				//'let p = P{c=Color.green};' &
				//'return p;' &
				, quiet) == 'P{c = Color.green}', &

			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)
	!print *, "number of "//label//" tests = ", size(tests)

	call unit_test_coda(tests, label, npass, nfail)

	!****************************

	! Actual round-trip assertions: print a struct, paste the printed text
	! back in as source, and confirm it re-prints identically.  This is the
	! point of the whole feature -- the assertions above only pin the exact
	! format

	write(*,*) 'Unit testing '//label//' (round-trip) ...'

	decl = 'struct P{x:i32, a:f32, c:i64, d:bool, s:str} '
	printed1 = eval(decl &
		//'let p1 = P{x=1, a=1.5f, c=7''i64, d=true, s="he said ""hi"""};' &
		//'return p1;', quiet)
	printed2 = eval(decl//'let p2 = '//printed1//'; return p2;', quiet)

	tests = [logical :: printed1 == printed2, len(printed1) > 0]
	call unit_test_coda(tests, label//' (round-trip, scalars)', npass, nfail)

	decl = 'struct S{s:str} '
	printed1 = eval(decl &
		//'let s1 = S{s="a ""quoted"" word"};' &
		//'return s1;', quiet)
	printed2 = eval(decl//'let s2 = '//printed1//'; return s2;', quiet)

	tests = [logical :: printed1 == printed2, len(printed1) > 0]
	call unit_test_coda(tests, label//' (round-trip, str)', npass, nfail)

end subroutine unit_test_struct_str

!===============================================================================

subroutine unit_test_struct_str_sub(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'struct str member subscripts'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! Character subscripting/slicing a str-typed struct member used to
	! segfault: get_val/set_val (runtime_array.f90) routed non-scalar str
	! member subscripts into get_field_slice_val/set_field_slice_val, which
	! read field_val%array%size -- but a str member has no %array.  A char
	! subscript on a [str;:] member (`s.n[0,1]`) also silently returned/wrote
	! the whole element instead of one character, since the member-chain path
	! never implemented has_char_sub the way eval_name_expr does.  Every case
	! below is paired with its plain-variable equivalent (already covered by
	! unit_test_str/unit_test_substr/unit_test_array_str) as a parity check.

	tests = &
		[   &
			! Read, scalar str member
			eval(''                          &                ! 1
				//'struct S{name:str}' &
				//'let s = S{name="hello"};' &
				//'return s.name[1];' &
				) == 'e', &
			eval(''                          &                ! 2
				//'struct S{name:str}' &
				//'let s = S{name="hello"};' &
				//'return s.name[1:3];' &
				) == 'el', &
			eval(''                          &                ! 3
				//'struct S{name:str}' &
				//'let s = S{name="hello"};' &
				//'return s.name[:];' &
				) == 'hello', &
			eval(''                          &                ! 4
				//'struct S{name:str}' &
				//'let s = S{name="hello"};' &
				//'return s.name[4:-1:-1];' &
				) == 'olleh', &

			! Nested struct member
			eval(''                          &                ! 5
				//'struct T{name:str}' &
				//'struct S{t:T}' &
				//'let s = S{t=T{name="hello"}};' &
				//'return s.t.name[1:3];' &
				) == 'el', &

			! Array-of-struct dot chain (also exercised the scalar path,
			! which had no str guard at all on the chain branch)
			eval(''                          &                ! 6
				//'struct S{name:str}' &
				//'let a = [S{name="hello"}; 2];' &
				//'return a[0].name[1];' &
				) == 'e', &
			eval(''                          &                ! 7
				//'struct S{name:str}' &
				//'let a = [S{name="hello"}; 2];' &
				//'return a[0].name[1:3];' &
				) == 'el', &

			! Write, scalar str member
			eval(''                          &                ! 8
				//'struct S{name:str}' &
				//'let s = S{name="hello"};' &
				//'s.name[1] = "E";' &
				//'return s.name;' &
				) == 'hEllo', &
			eval(''                          &                ! 9
				//'struct S{name:str}' &
				//'let s = S{name="hello"};' &
				//'s.name[1:3] = "EL";' &
				//'return s.name;' &
				) == 'hELlo', &
			eval(''                          &                ! 10
				//'struct S{name:str}' &
				//'let s = S{name="hello"};' &
				//'s.name[:] = "world";' &
				//'return s.name;' &
				) == 'world', &
			eval(''                          &                ! 11
				//'struct S{name:str}' &
				//'let s = S{name="hello"};' &
				//'s.name[4:-1:-1] = "olleh";' &
				//'return s.name;' &
				) == 'hello', &

			! Nested and chain forms of write
			eval(''                          &                ! 12
				//'struct T{name:str}' &
				//'struct S{t:T}' &
				//'let s = S{t=T{name="hello"}};' &
				//'s.t.name[1:3] = "EL";' &
				//'return s.t.name;' &
				) == 'hELlo', &
			eval(''                          &                ! 13
				//'struct S{name:str}' &
				//'let a = [S{name="hello"}; 2];' &
				//'a[0].name[1] = "E";' &
				//'return a[0].name;' &
				) == 'hEllo', &
			eval(''                          &                ! 14
				//'struct S{name:str}' &
				//'let a = [S{name="hello"}; 2];' &
				//'a[0].name[1:3] = "EL";' &
				//'return a[0].name;' &
				) == 'hELlo', &

			! Char-rank sub on a [str;:] member
			eval(''                          &                ! 15
				//'struct S{n:[str;:]}' &
				//'let s = S{n=["abc","def"]};' &
				//'return s.n[0,1];' &
				) == 'b', &
			eval(''                          &                ! 16
				//'struct S{n:[str;:]}' &
				//'let s = S{n=["abc","def"]};' &
				//'return s.n[0,1:3];' &
				) == 'bc', &
			eval(''                          &                ! 17
				//'struct S{n:[str;:]}' &
				//'let s = S{n=["abc","def"]};' &
				//'return s.n[:,1];' &
				) == '[b, e]', &
			eval(''                          &                ! 18
				//'struct S{n:[str;:]}' &
				//'let a = [S{n=["abc","def"]}; 2];' &
				//'return a[0].n[0,1];' &
				) == 'b', &

			! Char-rank sub write on a [str;:] member
			eval(''                          &                ! 19
				//'struct S{n:[str;:]}' &
				//'let s = S{n=["abc","def"]};' &
				//'s.n[0,1] = "X";' &
				//'return s.n;' &
				) == '[aXc, def]', &
			eval(''                          &                ! 20
				//'struct S{n:[str;:]}' &
				//'let s = S{n=["abc","def"]};' &
				//'s.n[0,1:3] = "XY";' &
				//'return s.n;' &
				) == '[aXY, def]', &
			eval(''                          &                ! 21
				//'struct S{n:[str;:]}' &
				//'let s = S{n=["abc","def"]};' &
				//'s.n[:,1] = "X";' &
				//'return s.n;' &
				) == '[aXc, dXf]', &
			eval(''                          &                ! 22
				//'struct S{n:[str;:]}' &
				//'let s = S{n=["abc","def"]};' &
				//'s.n[:,1] = ["X","Y"];' &
				//'return s.n;' &
				) == '[aXc, dYf]', &

			! Control: whole-element slice (no char sub) is unaffected
			eval(''                          &                ! 23
				//'struct S{n:[str;:]}' &
				//'let s = S{n=["abc","def"]};' &
				//'return s.n[0:2];' &
				) == '[abc, def]'  &

		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_struct_str_sub

!===============================================================================

subroutine unit_test_struct_long(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'struct scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/struct/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == '0'   , &
			interpret_file(path//'test-04.syntran', quiet) == '0'   , &
			interpret_file(path//'test-methods.syntran', quiet) == 'true', &
			interpret_file(path//'test-05.syntran', quiet) == 'true', &
			interpret_file(path//'test-06.syntran', quiet) == 'true', &
			interpret_file(path//'test-07.syntran', quiet) == 'true', &
			interpret_file(path//'test-08.syntran', quiet) == 'true', &
			interpret_file(path//'test-09.syntran', quiet) == 'true', &
			interpret_file(path//'test-10.syntran', quiet) == 'true', &
			interpret_file(path//'test-11.syntran', quiet) == 'true', &
			interpret_file(path//'test-12.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_struct_long

!===============================================================================

subroutine unit_test_methods(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'methods'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	! Struct with a 0-arg mutable method, a 0-arg const method, and a
	! 1-arg-by-value method, reused across several tests below.
	character(len = *), parameter :: CTR = &
		'struct C{n:i32,' // &
		'fn inc(){n+=1;}' // &
		'const fn get():i32{return n;}' // &
		'fn add(x:i32){n+=x;}' // &
		'fn add_ref(x:&i32){n+=x; x+=1;}' // &
		'}'

	! Structs for calls in the middle of a member chain, e.g. `a.b.mk().y`
	character(len = *), parameter :: CHAIN = &
		'struct P{y:i32, v:[i32;:]}' // &
		'fn dbl(x:i32):P{return P{y=2*x, v=[x,x+1]};}' // &
		'struct B{x:i32, f:fn(i32):P,' // &
		'const fn mk():P{return P{y=x+1, v=[x,7]};}' // &
		'const fn mk2():B{return B{x=x*10, f=f};}' // &
		'const fn get():i32{return x;}' // &
		'fn inc():B{x+=1; return B{x=x, f=f};}}' // &
		'struct A{b:B, w:[B;:]}' // &
		'let a=A{b=B{x=5,f=dbl}, w=[B{x=1,f=dbl},B{x=2,f=dbl}]};'

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &

			! --- happy path: args by value ---
			eval(CTR//'let c=C{n=0}; c.add(5); c.get();', quiet) == '5', &   ! 1
			eval(CTR//'let c=C{n=3}; c.add(7); c.get();', quiet) == '10', &  ! 2

			! --- happy path: arg by ref (x modified inside method) ---
			eval(CTR//'let c=C{n=0}; let x=2; c.add_ref(&x); x;', quiet) == '3', &  ! 3
			eval(CTR//'let c=C{n=0}; let x=2; c.add_ref(&x); c.get();', quiet) == '2', &  ! 4

			! --- error: too many args ---
			diag_has_code(get_diags(CTR//'let c=C{n=0}; c.get(1);'), EC_BAD_ARG_COUNT), &    ! 5
			diag_has_code(get_diags(CTR//'let c=C{n=0}; c.add(1,2);'), EC_BAD_ARG_COUNT), &  ! 6

			! --- error: too few args ---
			diag_has_code(get_diags(CTR//'let c=C{n=0}; c.add();'), EC_BAD_ARG_COUNT), &     ! 7

			! --- error: wrong arg type ---
			diag_has_code(get_diags(CTR//'let c=C{n=0}; c.add(true);'), EC_BAD_ARG_TYPE), &  ! 8

			! --- error: val where ref expected ---
			diag_has_code(get_diags(CTR//'let c=C{n=0}; let x=1; c.add_ref(x);'), EC_BAD_ARG_VAL), &   ! 9

			! --- error: ref where val expected ---
			diag_has_code(get_diags(CTR//'let c=C{n=0}; let x=1; c.add(&x);'), EC_BAD_ARG_REF), &     ! 10

			! --- error: const var passed to mutable-ref param ---
			diag_has_code(get_diags(CTR//'let c=C{n=0}; const x=1; c.add_ref(&x);'), EC_CONST_ASSIGN), &  ! 11

			! --- error: mutable method called on const instance ---
			diag_has_code(get_diags(CTR//'const c=C{n=0}; c.inc();'), EC_CONST_ASSIGN), &   ! 12
			diag_has_code(get_diags(CTR//'const c=C{n=0}; c.add(1);'), EC_CONST_ASSIGN), &  ! 13

			! --- positive: const method on const instance is allowed ---
			.not. diag_has_code(get_diags(CTR//'const c=C{n=5}; c.get();'), EC_CONST_ASSIGN), &  ! 14

			! --- error: write to field inside const method body ---
			diag_has_code(get_diags( &
				'struct S{n:i32, const fn bad(){n=0;}}'), EC_CONST_ASSIGN), &  ! 15

			! --- subscripted receiver: arr[i].method() ---
			eval(CTR//'let a=[C{n=0},C{n=10}]; a[0].inc(); a[0].get();', quiet) == '1',  &  ! 16
			eval(CTR//'let a=[C{n=0},C{n=10}]; a[1].inc(); a[1].get();', quiet) == '11', &  ! 17
			eval(CTR//'let a=[C{n=0},C{n=10}]; a[0].inc(); a[1].get();', quiet) == '10', &  ! 18 (other element unaffected)
			eval(CTR//'let a=[C{n=5}]; a[0].get();', quiet) == '5', &  ! 19 (const method on subscripted element)
			diag_has_code(get_diags(CTR//'const a=[C{n=0}]; a[0].inc();'), EC_CONST_ASSIGN), &  ! 20
			diag_has_code(get_diags( &                                                          ! 20b: const via dot chain
				'struct I{n:i32,fn inc(){n+=1;}} struct O{i:I} const o=O{i=I{n=0}}; o.i.inc();'), &
				EC_CONST_ASSIGN), &

			! --- &const method param: accepts plain value syntax (literal,
			! temporary, or auto-borrowed bare name), no explicit `&` needed ---
			eval('struct D{n:i32,fn echo(x:&const str):str{return x;}}' // &
				'let d=D{n=0}; d.echo("hi");', quiet) == 'hi', &  ! 21
			eval('struct D{n:i32,fn echo(x:&const str):str{return x;}}' // &
				'let d=D{n=0}; d.echo("a"+"b");', quiet) == 'ab', &  ! 22
			eval('struct D{n:i32,fn echo(x:&const str):str{return x;}}' // &
				'let d=D{n=0}; let v="hi"; d.echo(v);', quiet) == 'hi', &  ! 23 (auto-borrow)
			eval('struct D{n:i32,fn echo(x:&const str):str{return x;}}' // &
				'let d=D{n=0}; let v="hi"; d.echo(v); v;', quiet) == 'hi', &  ! 24 (v unchanged)
			.not. diag_has_code(get_diags( &
				'struct D{n:i32,fn echo(x:&const str):str{return x;}}' // &
				'let d=D{n=0}; d.echo("hi");'), EC_BAD_ARG_VAL), &  ! 25

			! --- method at end of deep struct chain (no arrays) ---
			eval('' &                                                                    ! 21
				//'struct A{a:i32, const fn get():i32{return a;}}' &
				//'struct B{b:A} struct C{c:B}' &
				//'let sa=A{a=42}; let sb=B{b=sa}; let sc=C{c=sb};' &
				//'return sc.c.b.get();' &
				, quiet) == '42', &
			eval('' &                                                                    ! 22
				//'struct A{a:i32, const fn get():i32{return a;}}' &
				//'struct B{b:A} struct C{c:B} struct D{d:C} struct E{e:D}' &
				//'let sa=A{a=42}; let sb=B{b=sa}; let sc=C{c=sb};' &
				//'let sd=D{d=sc}; let se=E{e=sd};' &
				//'return se.e.d.c.b.get();' &
				, quiet) == '42', &

			! --- const method at end of chain with alternating subscripts ---
			eval('' &                                                                    ! 23
				//'struct A{a:[i32;:], const fn first():i32{return a[0];}}' &
				//'struct B{b:A} struct C{c:[B;:]} struct D{d:C} struct E{e:[D;:]}' &
				//'let sa=A{a=[42]}; let sb=B{b=sa}; let sc=C{c=[sb]};' &
				//'let sd=D{d=sc}; let se=E{e=[sd]};' &
				//'return se.e[0].d.c[0].b.first();' &
				, quiet) == '42', &

			! --- mutable method called deep in chain ---
			eval('' &                                                                    ! 24
				//'struct A{a:i32, fn inc(){a+=1;} const fn get():i32{return a;}}' &
				//'struct B{b:A} struct C{c:B}' &
				//'let sa=A{a=41}; let sb=B{b=sa}; let sc=C{c=sb};' &
				//'sc.c.b.inc();' &
				//'return sc.c.b.get();' &
				, quiet) == '42', &
			eval('' &                                                                    ! 25
				//'struct A{a:i32, fn inc(){a+=1;} const fn get():i32{return a;}}' &
				//'struct B{b:A} struct C{c:[B;:]} struct D{d:C} struct E{e:[D;:]}' &
				//'let sa=A{a=41}; let sb=B{b=sa}; let sc=C{c=[sb]};' &
				//'let sd=D{d=sc}; let se=E{e=[sd]};' &
				//'se.e[0].d.c[0].b.inc();' &
				//'return se.e[0].d.c[0].b.get();' &
				, quiet) == '42', &

			! --- subscripted receiver inside a wrapped struct ---
			eval('' &                                                                    ! 26
				//'struct A{a:i32, const fn get():i32{return a;}}' &
				//'struct B{b:[A;:]} struct C{c:B}' &
				//'let b=B{b=[A{a=10},A{a=42}]};' &
				//'let c=C{c=b};' &
				//'return c.c.b[1].get();' &
				, quiet) == '42', &

			! --- struct array field slicing (my_struct.arr[lo:hi]) ---
			eval('' &                                                                    ! 27
				//'struct S{a:[i32;:]}' &
				//'let s=S{a=[10,20,30,40,50]};' &
				//'return s.a[1:4];' &
				, quiet) == '[20, 30, 40]', &
			eval('' &                                                                    ! 28
				//'struct S{a:[i32;:]}' &
				//'let s=S{a=[10,20,30,40,50]};' &
				//'return s.a[:];' &
				, quiet) == '[10, 20, 30, 40, 50]', &
			eval('' &                                                                    ! 29
				//'struct S{a:[i32;:]}' &
				//'let s=S{a=[10,20,30,40,50]};' &
				//'return s.a[0:2:5];' &
				, quiet) == '[10, 30, 50]', &
			eval('' &                                                                    ! 30
				//'struct S{a:[i32;:]}' &
				//'let arr=[S{a=[1,2,3,4,5]},S{a=[10,20,30]}];' &
				//'return arr[0].a[2:5];' &
				, quiet) == '[3, 4, 5]', &

			! --- struct field slice, reversed range is empty (not negative size) ---
			eval('' &                                                             ! 30b
				//'struct S{a:[i32;:]}' &
				//'let s=S{a=[1,2,3,4,5]};' &
				//'return size(s.a[3:1], 0);' &
				, quiet) == '0', &

			! --- struct field slice, empty index array doesn''t crash ---
			eval('' &                                                             ! 30c
				//'struct S{a:[i32;:]}' &
				//'let s=S{a=[10,20,30]};' &
				//'let ifree=[0;0];' &
				//'return size(s.a[ifree], 0);' &
				, quiet) == '0', &

			! --- const method on fn return value ---
			eval(CTR//'fn make(x:i32):C{return C{n=x};}' &                         ! 31
				//'return make(5).get();' &
				, quiet) == '5', &
			eval(CTR//'fn make(x:i32):C{return C{n=x};}' &                         ! 32
				//'return make(41).get() + 1;' &
				, quiet) == '42', &

			! --- mutable method on fn return value is an error ---
			diag_has_code(get_diags(CTR//'fn make(x:i32):C{return C{n=x};}'&       ! 33
				//'make(5).inc();'), EC_MUTABLE_METHOD_ON_TEMP), &
			diag_count_code(get_diags(CTR//'fn make(x:i32):C{return C{n=x};}'&     ! 34
				//'make(5).inc();'), EC_MUTABLE_METHOD_ON_TEMP) == 1, &

			! --- error recovery: malformed arg list must not hang the parser.
			! A method-sugar call of an undeclared fn or a mutable-method-on-temp
			! both consume the arg list for error recovery; an unparseable
			! token (e.g. an unmatched `}`) inside that list must not stall
			! the recovery loop forever.  If these regress to an infinite
			! loop, this test (and the whole suite) hangs rather than fails. ---
			diag_has_code(get_diags('let x=1; x.foo(});'), EC_UNDECLARE_FN), &    ! 34b
			diag_has_code(get_diags('let x=1; x.foo(});'), EC_UNEXPECTED_TOKEN), &  ! 34c
			diag_has_code(get_diags(CTR//'fn make(x:i32):C{return C{n=x};}'&        ! 34d
				//'make(5).inc(});'), EC_MUTABLE_METHOD_ON_TEMP), &
			diag_has_code(get_diags(CTR//'fn make(x:i32):C{return C{n=x};}'&        ! 34e
				//'make(5).inc(});'), EC_UNEXPECTED_TOKEN), &

			! --- subscript/slice on fn return value ---
			eval('fn f():[i32;:]{return [10,20,30,40,50];} return f()[2];' &        ! 35
				, quiet) == '30', &
			eval('fn f():[i32;:]{return [10,20,30,40,50];} return f()[1:4];' &      ! 36
				, quiet) == '[20, 30, 40]', &
			eval('fn f():[i32;:]{return [10,20,30,40,50];} return f()[:];' &        ! 37
				, quiet) == '[10, 20, 30, 40, 50]', &
			eval('fn f():[i32;:]{return [10,20,30,40,50];} return f()[0:2:5];' &    ! 38
				, quiet) == '[10, 30, 50]', &

			! --- field access directly on fn return value ---
			eval('struct S{n:i32} fn make(x:i32):S{return S{n=x};}' &             ! 39
				//'return make(42).n;' &
				, quiet) == '42', &

			! --- subscript fn return array of structs, then const method ---
			eval(CTR//'fn make_arr():[C;:]{return [C{n=5},C{n=42}];}' &            ! 40
				//'return make_arr()[1].get();' &
				, quiet) == '42', &

			! --- fn return + field chain + const method ---
			eval(CTR//'struct W{c:C} fn make_w(x:i32):W{return W{c=C{n=x}};}' &   ! 41
				//'return make_w(42).c.get();' &
				, quiet) == '42', &

			! --- field access on method return value (method().field) ---
			eval('' &                                                               ! 42
				//'struct S{n:i32}' &
				//'struct W{s:S, const fn inner():S{return s;}}' &
				//'let w=W{s=S{n=42}};' &
				//'return w.inner().n;' &
				, quiet) == '42', &

			! --- chained const method calls (method1().method2()) ---
			eval(CTR//'struct W{c:C, const fn get_c():C{return c;}}' &             ! 43
				//'let w=W{c=C{n=42}};' &
				//'return w.get_c().get();' &
				, quiet) == '42', &

			! --- mutable method on method return is an error ---
			diag_has_code(get_diags(CTR &                                          ! 44
				//'struct W{c:C, const fn get_c():C{return c;}}' &
				//'let w=W{c=C{n=1}};' &
				//'w.get_c().inc();'), EC_MUTABLE_METHOD_ON_TEMP), &

			! --- self-method calls: a bare name inside a method body that
			! isn't a free fn resolves to a call on the implicit self, e.g.
			! `inc()` -> `self.inc()` ---

			! sibling mutating method called from another method
			eval('struct C{n:i32, fn inc(){n+=1;} fn inc2(){inc();inc();}}' &        ! 45
				//'let c=C{n=0}; c.inc2(); return c.n;' &
				, quiet) == '2', &

			! field read + sibling method call in the same method body
			eval('struct C{n:i32,step:i32, fn inc(){n+=step;}' &                     ! 46
				//'fn inc_twice():i32{inc();inc();return n;}}' &
				//'let c=C{n=0,step=3}; return c.inc_twice();' &
				, quiet) == '6', &

			! direct recursion: a method calling itself
			eval('struct C{n:i32, fn dec_to_zero(){if n>0{n-=1;dec_to_zero();}}}' &   ! 47
				//'let c=C{n=5}; c.dec_to_zero(); return c.n;' &
				, quiet) == '0', &

			! forward reference: method `a` (declared first) calls method `b`
			! (declared later in the same struct)
			eval('struct C{n:i32, fn a(){b();} fn b(){n+=10;}}' &                     ! 48
				//'let c=C{n=0}; c.a(); return c.n;' &
				, quiet) == '10', &

			! a free fn takes precedence over a same-named sibling method
			eval('fn foo():i32{return 100;}' &                                       ! 49
				//'struct C{n:i32, fn foo(){n+=1;} fn caller():i32{return foo();}}' &
				//'let c=C{n=0}; return c.caller();' &
				, quiet) == '100', &

			! const method calling a const sibling method is allowed
			eval('struct C{n:i32, const fn get():i32{return n;}' &                    ! 50
				//'const fn get2():i32{return get();}}' &
				//'let c=C{n=7}; return c.get2();' &
				, quiet) == '7', &

			! error: const method calling a mutable sibling method
			diag_has_code(get_diags( &                                               ! 51
				'struct C{n:i32, fn inc(){n+=1;} const fn bad():i32{inc();return n;}}'), &
				EC_CONST_ASSIGN), &

			! --- subscript on method return value (x.method()[i]) ---
			eval('struct S{d:[i32;:], fn g():[i32;:]{return d;}}' &                   ! 52
				//'let s=S{d=[10,20,30]};' &
				//'return s.g()[1];' &
				, quiet) == '20', &

			! --- slice on method return value (x.method()[a:b]) ---
			eval('struct S{d:[i32;:], fn g():[i32;:]{return d;}}' &                   ! 53
				//'let s=S{d=[10,20,30]};' &
				//'return s.g()[1:3];' &
				, quiet) == '[20, 30]', &

			! --- string-array element index on method return value ---
			eval('struct S{w:[str;:], fn g():[str;:]{return w;}}' &                   ! 54
				//'let s=S{w=["ab","cd"]};' &
				//'return s.g()[1];' &
				, quiet) == 'cd', &

			! --- method calls on a bare member of the implicit self ---
			eval('struct B{x:i32, fn inc(){x+=1;} const fn get():i32{return x;}}' &   ! 55
				//'struct A{b:B, fn f(){b.inc();} const fn g():i32{return b.get();}}' &
				//'let a=A{b=B{x=1}}; a.f(); a.f(); return a.g();' &
				, quiet) == '3', &

			! two-level member chain
			eval('struct C{x:i32, fn inc(){x+=1;}}' &                                 ! 56
				//'struct B{c:C}' &
				//'struct A{b:B, fn f(){b.c.inc();} const fn g():i32{return b.c.x;}}' &
				//'let a=A{b=B{c=C{x=5}}}; a.f(); return a.g();' &
				, quiet) == '6', &

			! subscripted member
			eval('struct C{x:i32, fn inc(){x+=1;}}' &                                 ! 57
				//'struct A{v:[C;:], fn f(){v[1].inc();} const fn g():i32{return v[1].x;}}' &
				//'let a=A{v=[C{x=1},C{x=10}]}; a.f(); return a.g();' &
				, quiet) == '11', &

			! fn-typed member called inside a method
			eval('fn dbl(x:i32):i32{return 2*x;}' &                                   ! 58
				//'struct A{f:fn(i32):i32, const fn g():i32{return f(21);}}' &
				//'let a=A{f=dbl}; return a.g();' &
				, quiet) == '42', &

			! a recursive method on an optional member
			eval('struct N{v:i32, next:?N,' &                                         ! 59
				//'fn push(x:i32){if next==null{next=N{v=x,next=null};}else{next.push(x);}}' &
				//'const fn len():i32{if next==null{return 1;}return 1+next.len();}}' &
				//'let n=N{v=1,next=null}; n.push(2); n.push(3); n.push(4); return n.len();' &
				, quiet) == '4', &

			! error: const method calling a mutating method on a member
			diag_has_code(get_diags( &                                               ! 60
				'struct C{x:i32, fn inc(){x+=1;}}' &
				//'struct A{c:C, const fn bad(){c.inc();}}'), &
				EC_CONST_ASSIGN), &

			! a.b.mk().y
			eval(CHAIN &
				//'return a.b.mk().y;' &
				, quiet) == '6', &   ! 61

			! subscript on the result
			eval(CHAIN &
				//'return a.b.mk().v[1];' &
				, quiet) == '7', &   ! 62

			! subscripted receiver member
			eval(CHAIN &
				//'return a.w[1].mk().y;' &
				, quiet) == '3', &   ! 63

			! call chained on a call
			eval(CHAIN &
				//'return a.b.mk2().mk().y;' &
				, quiet) == '51', &   ! 64

			! call at the end of a chain on a call
			eval(CHAIN &
				//'return a.b.mk2().get();' &
				, quiet) == '50', &   ! 65

			! fn-typed member call in the middle
			eval(CHAIN &
				//'return a.b.f(3).y;' &
				, quiet) == '6', &   ! 66

			! mutating method in the middle writes back the receiver
			eval(CHAIN &
				//'let r = a.b.inc().x; return r + 10*a.b.x;' &
				, quiet) == '66', &   ! 67

			! calls in the middle of a chain on a bare member of the implicit self
			eval('struct R{x:i32}' &
				//'struct C{x:i32, fn inc():R{x+=1; return R{x=x};} const fn mk():R{return R{x=x+100};}}' &
				//'struct B{c:C, const fn m():i32{return c.mk().x;} fn ok():i32{return c.inc().x;}}' &
				//'let b=B{c=C{x=1}}; return b.m()*1000 + b.ok()*10 + b.c.x;' &
				, quiet) == '101022', &   ! 68

			! error: mutating method in the middle of a chain on a const
			diag_has_code(get_diags( &                                               ! 69
				'struct R{x:i32}' &
				//'struct C{x:i32, fn inc():R{x+=1; return R{x=x};}}' &
				//'struct B{c:C}' &
				//'const b=B{c=C{x=1}}; let r=b.c.inc().x;'), &
				EC_CONST_ASSIGN), &

			! error: const method calling a mutating method in the middle of a chain on a member
			diag_has_code(get_diags( &                                               ! 70
				'struct R{x:i32}' &
				//'struct C{x:i32, fn inc():R{x+=1; return R{x=x};}}' &
				//'struct B{c:C, const fn bad():i32{return c.inc().x;}}'), &
				EC_CONST_ASSIGN), &

			! a const that shares a name with a member in the middle of a chain
			! is not the receiver
			.not. diag_has_code(get_diags( &                                         ! 71
				'struct C{x:i32, fn inc(){x+=1;}} struct B{c:C} struct A{b:B}' &
				//'const b=0; let a=A{b=B{c=C{x=1}}}; a.b.c.inc();'), &
				EC_CONST_ASSIGN), &

			.not. diag_has_code(get_diags( &                                         ! 72
				'struct C{x:i32, fn inc(){x+=1;}} struct D{c:C} struct B{d:D}' &
				//'struct A{b:B} const b=0; const d=0;' &
				//'let a=A{b=B{d=D{c=C{x=1}}}}; a.b.d.c.inc();'), &
				EC_CONST_ASSIGN), &

			eval('struct C{x:i32, fn inc(){x+=1;}} struct B{c:C} struct A{b:B}' &    ! 73
				//'const b=0; let a=A{b=B{c=C{x=1}}}; a.b.c.inc(); return a.b.c.x;' &
				, quiet) == '2', &

			! error: the root itself is const
			diag_has_code(get_diags( &                                               ! 74
				'struct C{x:i32, fn inc(){x+=1;}} struct B{c:C} struct A{b:B}' &
				//'const a=A{b=B{c=C{x=1}}}; a.b.c.inc();'), &
				EC_CONST_ASSIGN), &

			.false. &
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_methods

!===============================================================================

subroutine unit_test_ufcs(npass, nfail)

	! Method sugar: `x.f(args)` is `f(x, args)`

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'method sugar'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/ufcs/'

	! A free fn that mutates its first arg, and one that doesn't
	character(len = *), parameter :: FNS = &
		'fn app(v: &[i32; :], x: i32) { v[0] = x; }' // &
		'fn d(x: i32): i32 { return x * 2; }'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &

			eval('let v = [1, 2, 3]; return v.size();', quiet) == '3', &
			eval('return "abc".len();', quiet) == '3', &
			eval('return [1, 2, 3, 4].reshape([2, 2]).size();', quiet) == '4', &
			eval('return -[1, 2].sum() * 2;', quiet) == '-6', &
			eval(FNS//'let k = 4; return k.d().d();', quiet) == '16', &
			eval(FNS//'let v = [1, 2]; v.app(7); return v[0];', quiet) == '7', &

			! An undeclared fn is E29, with the receiver of a known type, and
			! the rest of the arg list is consumed
			diag_has_code(get_diags('let x = 1; x.nofn(2);'), EC_UNDECLARE_FN), &
			diag_count_code(get_diags('let x = 1; x.nofn(2);'), EC_UNDECLARE_FN) == 1, &
			diag_count_code(get_diags('let x = 1; x.nofn(2).y(3);'), EC_UNDECLARE_FN) == 1, &
			diag_has_code(get_diags('let x = 1; let y = x.nofn;'), EC_NON_STRUCT_DOT), &

			! A struct receiver that has no such method, member, or fn is still a
			! bad member
			diag_has_code(get_diags('struct P{n:i32,} let p = P{n=1}; let q = p.bad;'), &
				EC_BAD_MEMBER_NAME), &

			! The receiver counts as the first arg
			diag_has_code(get_diags(FNS//'let k = 1; k.d(2);'), EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags(FNS//'let k = "a"; k.d();'), EC_BAD_ARG_TYPE), &

			! A `&` param borrows a name, but not a const, or a temporary
			diag_has_code(get_diags(FNS//'const v = [1, 2]; v.app(1);'), EC_CONST_ASSIGN), &
			diag_has_code(get_diags(FNS//'[1, 2].app(1);'), EC_BAD_ARG_VAL), &
			diag_has_code(get_diags(FNS//'let a = [1, 2]; [a, a].app(1);'), EC_BAD_ARG_VAL), &

			! The receiver is checked as an arg of a format string, and the span
			! is its own
			diag_has_code(get_diags('"{} {}".printf(1);'), EC_FORMAT_COUNT), &

			! A qualified call is a receiver too
			eval('return std::reshape([1, 2, 3, 4], [2, 2]).size();', quiet) == '4', &

			! An intrinsic that is named like a file member
			eval('let f = open("fpm.toml", "r"); f.readln(); return f.eof();', &
				quiet) == 'false', &

			! The result of a call can't be assigned to
			diag_has_code(get_diags(FNS//'let k = 1; k.d() = 3;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags(FNS//'let k = 1; k.d() += 3;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let v = [1]; v.size() = 3;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags(FNS//'let v = [1]; v.app(1)[0] = 3;'), &
				EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('struct S{n:i32, const fn m(): i32 {return n;}}' &
				//'let s = S{n=1}; s.m() = 3;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags(FNS//'struct S{f:fn(i32):i32,}' &
				//'let s = S{f=d}; s.f(1) = 3;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('struct S{n:i32,} fn mk(x:i32):S{return S{n=x};}' &
				//'let x = 1; x.mk().n = 3;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('struct S{n:i32, const fn mk():S{return S{n=7};}' &
				//'fn g() { mk().n = 3; }}'), EC_UNEXPECTED_TOKEN), &

			! ... but assigning to a member or with a call in a subscript is fine
			eval('let v = [1, 2]; v[v.size() - 1] = 9; return v[1];', quiet) == '9', &

			.false. &
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_ufcs

!===============================================================================

subroutine unit_test_enum(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'enums'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Auto-increment from 0
			eval( 'enum Dir{North,South,East,West}' &                    ! 1
				//'i32(Dir.North);', quiet) == '0', &
			eval( 'enum Dir{North,South,East,West}' &                    ! 2
				//'i32(Dir.West);', quiet) == '3', &

			! Explicit value + continuation
			eval( 'enum Card{Two,Three,Jack=10,Queen,King}' &            ! 3
				//'i32(Card.Jack);', quiet) == '10', &
			eval( 'enum Card{Two,Three,Jack=10,Queen,King}' &            ! 4
				//'i32(Card.Queen);', quiet) == '11', &
			eval( 'enum Card{Two,Three,Jack=10,Queen,King}' &            ! 5
				//'i32(Card.King);', quiet) == '12', &

			! Printing (qualified name)
			eval( 'enum Dir{North,South}' &                              ! 6
				//'Dir.North;', quiet) == 'Dir.North', &
			eval( 'enum Dir{North,South}' &                              ! 7
				//'str(Dir.South);', quiet) == 'Dir.South', &

			! Equality/inequality
			eval( 'enum Dir{North,South}' &                              ! 8
				//'Dir.North == Dir.North;', quiet) == 'true', &
			eval( 'enum Dir{North,South}' &                              ! 9
				//'Dir.North == Dir.South;', quiet) == 'false', &
			eval( 'enum Dir{North,South}' &                              ! 10
				//'Dir.North != Dir.South;', quiet) == 'true', &

			! Array indexing via i32() cast
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &            ! 11
				//'let a = [10,20,30,40];' &
				//'a[i32(Suit.Clubs)];', quiet) == '30', &

			! let-bound variable retains type across statements
			eval( 'enum Dir{North,South}' &                              ! 12
				//'let d = Dir.North;' &
				//'d == Dir.North;', quiet) == 'true', &

			! fn param/return
			eval( 'enum Dir{North,South}' &                              ! 13
				//'fn other(d: Dir): Dir {' &
				//'    if d == Dir.North { return Dir.South; }' &
				//'    return Dir.North;' &
				//'}' &
				//'other(Dir.North) == Dir.South;', quiet) == 'true', &

			! Two different enums are not interchangeable
			diag_has_code(get_diags( &
				'enum Dir{N,S} enum Sig{N,S} Dir.N == Sig.N;'), &
				EC_BINARY_TYPES), &
			diag_has_code(get_diags( &
				'enum Dir{N,S} enum Sig{N,S} fn f(x: Dir): void {} f(Sig.N);'), &
				EC_BAD_ARG_TYPE), &

			! Two variants that are both pinned explicitly to the same
			! value are an intentional alias (not a duplicate-value
			! error), and compare equal at runtime
			.not. diag_has_code(get_diags( &
				'enum Card{Jack=10,King=10} Card.King == Card.Jack;'), &
				EC_DUPLICATE_ENUM_VALUE), &
			eval( 'enum Card{Jack=10,King=10}' &
				//'Card.King == Card.Jack;', quiet) == 'true', &

			! Named alias, `King = Jack`, referencing a prior auto-
			! incremented variant.  Also not a duplicate-value error
			.not. diag_has_code(get_diags( &
				'enum Card{Two,Three,Jack,Queen,King=Jack} Card.King;'), &
				EC_DUPLICATE_ENUM_VALUE), &
			eval( 'enum Card{Two,Three,Jack,Queen,King=Jack}' &
				//'Card.King == Card.Jack;', quiet) == 'true', &
			eval( 'enum Card{Two,Three,Jack,Queen,King=Jack}' &
				//'i32(Card.King);', quiet) == '2', &

			! Auto-increment resumes from an aliased value, not from
			! where it would have been without the alias
			eval( 'enum E{A,B=10,C=A,D}' &
				//'i32(E.C);', quiet) == '0', &
			eval( 'enum E{A,B=10,C=A,D}' &
				//'i32(E.D);', quiet) == '1', &

			! Named alias to an explicitly-pinned variant
			eval( 'enum E{A=5,B=A}' &
				//'i32(E.B);', quiet) == '5', &

			! Forward reference (alias to a variant declared below it) is
			! an unknown-variant error, not resolved
			diag_has_code(get_diags( &
				'enum E{A=B,B} i32(E.A);'), &
				EC_UNKNOWN_VARIANT), &

			! Alias to a name that doesn't exist in the enum at all
			diag_has_code(get_diags( &
				'enum E{A,B=Zz} i32(E.B);'), &
				EC_UNKNOWN_VARIANT), &

			! Reverse cast from i32 to enum
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'Suit(2) == Suit.Clubs;', quiet) == 'true', &
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'Suit(i32(Suit.Spades)) == Suit.Spades;', quiet) == 'true', &
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'str(Suit(1));', quiet) == 'Suit.Diamonds', &

			! Reverse cast picks the variant by explicit value, not position
			eval( 'enum Card{Two,Three,Jack=10,Queen,King}' &
				//'Card(11) == Card.Queen;', quiet) == 'true', &

			! Reverse cast with a non-i32 argument is a parse-time type error
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} Suit("x");'), &
				EC_BAD_ARG_TYPE), &

			! Reverse cast with an out-of-range constant literal is a
			! parse-time error (E96)
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Diamonds,Clubs,Spades} Suit(99);'), &
				EC_ENUM_CAST_RANGE), &

			! Reverse cast with an out-of-range non-literal ordinal is a
			! runtime error (R32)
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'let x = 99; Suit(x);'), &
				RC_ENUM_CAST_RANGE), &

			! Explicit negative values, and auto-increment resuming from a
			! negative value
			eval( 'enum E{A=-1,B}' &
				//'i32(E.A);', quiet) == '-1', &
			eval( 'enum E{A=-1,B}' &
				//'i32(E.B);', quiet) == '0', &
			eval( 'enum E{A=-5,B,C}' &
				//'i32(E.C);', quiet) == '-3', &

			! Direct enum to i64 cast, scalar and array
			eval( 'enum Card{Two,Three,Jack=10,Queen,King}' &
				//'i64(Card.King);', quiet) == '12', &
			eval( 'enum E{A=-5,B,C}' &
				//'i64(E.C);', quiet) == '-3', &
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'i64([Suit.Hearts, Suit.Clubs]);', quiet) == '[0, 2]', &
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'i32([Suit.Hearts, Suit.Clubs]);', quiet) == '[0, 2]', &
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'i64(Suit.Spades) + 5000000000;', quiet) == '5000000003', &

			! Two variants both pinned explicitly to the same negative
			! value are an intentional alias, not a duplicate-value error
			.not. diag_has_code(get_diags( &
				'enum E{A=-1,B=-1} E.A;'), &
				EC_DUPLICATE_ENUM_VALUE), &
			eval( 'enum E{A=-1,B=-1}' &
				//'E.A == E.B;', quiet) == 'true', &

			! str() formats by variant name regardless of a negative
			! backing value
			eval( 'enum E{A=-1,B}' &
				//'str(E.A);', quiet) == 'E.A', &

			! Reverse cast round-trips through a negative ordinal (runtime
			! R32 path, since a negated literal isn't a literal_expr at
			! parse time)
			eval( 'enum E{A=-1,B}' &
				//'E(-1) == E.A;', quiet) == 'true', &

			! A bare enum type name is an array of all its variants, in
			! declaration order.  size() and `for` fall out of the existing
			! array machinery with no changes to either
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'size(Suit);', quiet) == '4', &
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'let sum = 0;' &
				//'for s in Suit { sum = sum + i32(s); }' &
				//'sum;', quiet) == '6', &

			! A variable can no longer share a name with an enum type (E98):
			! a bare reference to either would be ambiguous
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let Suit = 5;'), &
				EC_VAR_TYPE_CLASH), &

			! A bare enum name cannot be subscripted (E97): Suit[0] would
			! disagree with the by-value reverse cast Suit(0) whenever
			! explicit variant values are used
			diag_has_code(get_diags( &
				'enum Dir{North,South} Dir[0];'), &
				EC_ENUM_INDEX), &

			! A bare enum name is a special form, not a value (E99): binding
			! it with let/const, assigning, returning, or passing it to a
			! user fn or a non-allowlisted intrinsic all reject it, since any
			! of those would leak the variant array back out as an ordinary,
			! positionally-indexable value.  `for`/size()/str()/println()/
			! writeln() are unaffected -- they consume the array directly
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let x = Suit;'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let x = Suit; x = Suit;'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs}' &
				//'fn f(): [Suit;:] { return Suit; } f();'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs}' &
				//'fn g(h: [Suit;:]): i32 { return 0; } g(Suit);'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let y = [Suit, Suit];'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs}' &
				//'struct P{s: [Suit;:],} let p = P{s = Suit};'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let r = std::reshape(Suit, [2]);'), &
				EC_ENUM_NAME_VALUE), &

			! ... but the allowed forms are untouched
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'size(Suit);', quiet) == '4', &
			eval( 'enum Suit{Hearts,Diamonds,Clubs,Spades}' &
				//'str(Suit);', quiet) == &
				'[Suit.Hearts, Suit.Diamonds, Suit.Clubs, Suit.Spades]', &

			! Elementwise `==`/`!=` for arrays of enum values, and broadcast
			! against a scalar enum on either side.  This used to crash with
			! an internal I2 error (is_eq_value_t() had no enum_type arm) --
			! found as a pre-existing bug while auditing the enum-array
			! escape routes above
			eval( 'enum C{A,B,D}' &
				//'let a=[C.A,C.B,C.D]; let b=[C.A,C.B,C.D];' &
				//'a == b;', quiet) == '[true, true, true]', &
			eval( 'enum C{A,B,D}' &
				//'let a=[C.A,C.B,C.D]; let b=[C.A,C.D,C.D];' &
				//'a == b;', quiet) == '[true, false, true]', &
			eval( 'enum C{A,B,D}' &
				//'let a=[C.A,C.B,C.D]; let b=[C.A,C.D,C.D];' &
				//'a != b;', quiet) == '[false, true, false]', &
			eval( 'enum C{A,B,D}' &
				//'let a=[C.A,C.B,C.D]; a == C.B;', quiet) == &
				'[false, true, false]', &
			eval( 'enum C{A,B,D}' &
				//'let a=[C.A,C.B,C.D]; C.B == a;', quiet) == &
				'[false, true, false]', &
			! Assigning a scalar enum to a whole array of enums broadcasts it
			eval( 'enum C{A,B,D}' &
				//'let a=[C.A;3]; a = C.D; a;', quiet) == '[C.D, C.D, C.D]', &
			! Explicit-shape enum array literal (was an internal I18 error)
			eval( 'enum C{A,B,D}' &
				//'let a=[C.A,C.B,C.D,C.A; 2, 2]; a[1,0];', quiet) == 'C.B', &
			eval( 'enum C{A,B,D}' &
				//'let a=[C.A,C.B,C.D,C.A; 2, 2]; size(a, 1);', quiet) == '2', &
			! positive: cross-enum-type array comparisons remain a parse
			! error (E48), same as the pre-existing scalar enum_cookie check
			diag_has_code(get_diags( &
				'enum C{A} enum D{X} let a=[C.A]; let b=[D.X]; a == b;'), &
				EC_BINARY_TYPES), &

			! Struct equality (scalar or array) isn't implemented -- this was
			! also an internal I2 crash before, now a clean parse-time error
			diag_has_code(get_diags( &
				'struct P{n:i32,} let a=P{n=1}; let b=P{n=1}; a == b;'), &
				EC_BINARY_TYPES), &
			diag_has_code(get_diags( &
				'struct P{n:i32,}' &
				//'let a=[P{n=1}]; let b=[P{n=1}]; a == b;'), &
				EC_BINARY_TYPES), &

			! std::variant_of() is the variant's name without the enum's, which
			! str() has
			eval( 'enum Suit{Hearts,Clubs} std::variant_of(Suit.Clubs);', quiet) == &
				'Clubs', &
			eval( 'enum Suit{Hearts,Clubs} str(Suit.Clubs);', quiet) == &
				'Suit.Clubs', &
			eval( 'enum Card{Two,Jack=10,King=Jack}' &
				//'std::variant_of(Card.King);', quiet) == 'King', &
			eval( 'enum Suit{Hearts,Clubs} let a = [Suit.Hearts, Suit.Clubs];' &
				//'std::variant_of(a[1]);', quiet) == 'Clubs', &
			eval( 'enum Suit{Hearts,Clubs} std::variant_of(Suit(0));', quiet) == &
				'Hearts', &

			! ... and it takes only a scalar enum value
			diag_has_code(get_diags('std::variant_of(1);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} std::variant_of([Suit.Hearts]);'), &
				EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} std::variant_of(Suit);'), &
				EC_ENUM_NAME_VALUE), &

			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_enum

!===============================================================================

subroutine unit_test_enum_long(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'enum scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/enum/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &
			interpret_file(path//'test-05.syntran', quiet) == 'true', &
			interpret_file(path//'test-06.syntran', quiet) == 'true', &
			interpret_file(path//'test-07.syntran', quiet) == 'true', &
			interpret_file(path//'test-08.syntran', quiet) == 'true', &
			interpret_file(path//'test-09.syntran', quiet) == 'true', &
			interpret_file(path//'test-10.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_enum_long

!===============================================================================

subroutine unit_test_bitwise_2(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'bitwise scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/bitwise/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '0', &
			interpret_file(path//'test-02.syntran', quiet) == '0', &
			interpret_file(path//'test-03.syntran', quiet) == '0', &
			interpret_file(path//'test-04.syntran', quiet) == '0', &
			interpret_file(path//'test-05.syntran', quiet) == '0', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_bitwise_2

!===============================================================================

subroutine unit_test_move(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'std::move'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/move/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '0', &
			interpret_file(path//'test-02.syntran', quiet) == '0', &

			! The moved-from variable is empty, and the value is all there
			interpret('let a = [1, 2, 3]; let b = std::move(a); size(a);') == '0', &
			interpret('let a = [1, 2, 3]; let b = std::move(a); b;') == '[1, 2, 3]', &
			interpret('let s = "abc"; let t = std::move(s); len(s);') == '0', &
			interpret('let s = "abc"; let t = std::move(s); t;') == 'abc', &

			! A moved-from array can be assigned again
			interpret('let a = [1, 2]; let b = std::move(a); a = [5, 6, 7]; a;') &
				== '[5, 6, 7]', &

			! Assigning an array of the same type moves it, but an i32 array
			! assigned to an i64 array is still cast
			interpret('let a = [i64(1), i64(2)]; a = [3, 4]; a[1];') == '4', &
			trimw(interpret('let a = [1.0, 2.0]; let b = [3.0, 4.0]; a = b; b[0] = 9.0; a[0];')) &
				== '3.000000000000000E+00', &

			! A copy of a variable is still a copy
			interpret('let a = [1, 2]; let b = a; b[0] = 7; a[0];') == '1', &
			interpret('let a = [1, 2]; let b = [0, 0]; b = a; b[0] = 7; a[0];') == '1', &
			interpret('let s = "x"; let t = s; t += "y"; s;') == 'x', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_move

!===============================================================================

subroutine unit_test_system(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'std::system'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/system/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '0', &

			! Portable across sh and cmd, and silent
			interpret('std::system("exit 0");') == '0', &
			interpret('std::system("exit 3");') == '3', &
			interpret('let s = std::system("exit 7"); s + 1;') == '8', &

			! 126 is a status like any other.  127 isn't tested, because the Intel
			! runtimes treat it as a command that wasn't found, and don't give it
			! back as gfortran does
			interpret('std::system("exit 126");') == '126', &

			! std-only
			diag_has_code(get_diags('system("exit 0");'), EC_STD_ONLY_FN), &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_system

!===============================================================================

subroutine unit_test_lex_dump(npass, nfail)

	! The hidden `--lex` dump, which compiler/lex.syntran has to match.  The
	! differential test over src/tests/test-src is utils/test-lex.sh

	use syntran__lex_m, only: lex_dump

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'lex_dump'

	character, parameter :: lf = line_feed

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Positions are 0-based
			lex_dump('+', 'a') == &
				'0 plus_token +'//lf// &
				'1 eof_token \0'//lf, &

			! A 2-char operator has the pos of its last char
			lex_dump('a+=1', 'a') == &
				'0 identifier_token a'//lf// &
				'2 plus_equals_token +='//lf// &
				'3 i32_token 1 1'//lf// &
				'4 eof_token \0'//lf, &

			! Hex with a type suffix.  The text doesn't include the suffix
			lex_dump("0x1F'i64", 'a') == &
				'0 i64_token 0x1F 31'//lf// &
				'8 eof_token \0'//lf, &

			! Whitespace and comments are kept, and escaped.  The line feed after a
			! `//` comment is a whitespace token of its own, like after a shebang
			! below
			lex_dump('a // b'//lf//'c', 'a') == &
				'0 identifier_token a'//lf// &
				'1 whitespace_token  '//lf// &
				'2 comment_token // b'//lf// &
				'6 whitespace_token \n'//lf// &
				'7 identifier_token c'//lf// &
				'8 eof_token \0'//lf, &

			! A comment at the end, with no line feed after it
			lex_dump('a//b', 'a') == &
				'0 identifier_token a'//lf// &
				'1 comment_token //b'//lf// &
				'4 eof_token \0'//lf, &

			! An identifier can start with an underscore, but a number can't
			lex_dump('_x _ __1 1_0', 'a') == &
				'0 identifier_token _x'//lf// &
				'2 whitespace_token  '//lf// &
				'3 identifier_token _'//lf// &
				'4 whitespace_token  '//lf// &
				'5 identifier_token __1'//lf// &
				'8 whitespace_token  '//lf// &
				'9 i32_token 1_0 10'//lf// &
				'12 eof_token \0'//lf, &
			lex_dump('a'//lf//'b', 'a') == &
				'0 identifier_token a'//lf// &
				'1 whitespace_token \n'//lf// &
				'2 identifier_token b'//lf// &
				'3 eof_token \0'//lf, &

			! A tab is escaped, so that the only delimiters in a line are spaces
			lex_dump('a'//char(9)//'b', 'a') == &
				'0 identifier_token a'//lf// &
				'1 whitespace_token \t'//lf// &
				'2 identifier_token b'//lf// &
				'3 eof_token \0'//lf, &

			! A doubled quote is one quote in the value
			lex_dump('"a""b"', 'a') == &
				'0 str_token "a""b" a"b'//lf// &
				'6 eof_token \0'//lf, &

			! Raw strings are verbatim
			lex_dump('r#"x"y"#', 'a') == &
				'0 str_token r#"x"y"# x"y'//lf// &
				'8 eof_token \0'//lf, &

			! Shebang
			lex_dump('#!x'//lf, 'a') == &
				'0 comment_token #!x'//lf// &
				'3 whitespace_token \n'//lf// &
				'4 eof_token \0'//lf, &

			! Bad tokens are kept, and then the diagnostic codes come last
			lex_dump('$', 'a') == &
				'0 bad_token $'//lf// &
				'1 eof_token \0'//lf// &
				'diag E19'//lf, &
			lex_dump('"a', 'a') == &
				'2 bad_token "a'//lf// &
				'2 eof_token \0'//lf// &
				'diag E10'//lf, &

			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_lex_dump

!===============================================================================

subroutine unit_test_parse_dump(npass, nfail)

	! The hidden `--parse` dump, which compiler/parse.syntran has to match.  The
	! differential test over src/tests/test-src is utils/test-parse.sh

	use syntran, only: parse_dump_str

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'parse_dump'

	character, parameter :: lf = line_feed

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! An empty program.  Positions are 0-based
			parse_dump_str('', 'a') == &
				'root translation_unit type=unknown'//lf, &

			! A child's role is the name of the member that holds it
			parse_dump_str('let x = 1 + 2;', 'a') == &
				'root translation_unit type=unknown'//lf// &
				'  members[0] let_expr id=x@4 op==@6 type=i32 slot=g4 pos=0'//lf// &
				'    right binary_expr op=+@10 type=i32'//lf// &
				'      left literal_expr type=i32 val=1'//lf// &
				'      right literal_expr type=i32 val=2'//lf, &

			! Only a subscript has a sub kind, and the lists that it doesn't fill
			! are left out
			parse_dump_str('let v = [1, 2];'//lf//'let y = v[0];', 'a') == &
				'root translation_unit type=unknown'//lf// &
				'  members[0] let_expr id=v@4 op==@6 type=[i32; :] slot=g4 pos=0'//lf// &
				'    right array_expr type=[i32; :]'//lf// &
				'      elems[0] literal_expr type=i32 val=1'//lf// &
				'      elems[1] literal_expr type=i32 val=2'//lf// &
				'  members[1] let_expr id=y@20 op==@22 type=i32 slot=g5 pos=16'//lf// &
				'    right name_expr id=v@24 type=i32 slot=g4'//lf// &
				'      lsubscripts[0] literal_expr type=i32 val=0 sub=scalar_sub'//lf, &

			! A fn has no slot, since its id counts the intrinsic fns.  It's in the
			! trailer instead, with its params, which can be refs
			parse_dump_str('fn f(a: &i32, b: &const [f64; :]): i32 { return a; }', 'a') == &
				'root translation_unit type=unknown'//lf// &
				'  members[0] fn_declaration id=f@3 type=unknown ref=rc locs=2 params=0,1 pos=0'//lf// &
				'    body block_statement type=unknown pos=39'//lf// &
				'      members[0] return_statement type=unknown pos=41'//lf// &
				'        right name_expr id=a@48 type=i32 slot=l0'//lf// &
				'fn f(i32&, [f64; :]&const): i32'//lf, &

			! Structs and enums are only in the trailer
			parse_dump_str('struct S { m: i32 }'//lf//'enum E { a, b }', 'a') == &
				'root translation_unit type=unknown'//lf// &
				'  members[0] struct_declaration type=unknown'//lf// &
				'  members[1] enum_declaration type=unknown'//lf// &
				'struct S { m: i32 }'//lf// &
				'enum E { a, b }'//lf, &

			! The member of a dot is an index into its struct's members, so it has a
			! field and not a slot
			parse_dump_str('struct S { a: i32, b: i32 }'//lf// &
				'let s = S{a = 1, b = 2};'//lf//'let y = s.b;', 'a') == &
				'root translation_unit type=unknown'//lf// &
				'  members[0] struct_declaration type=unknown'//lf// &
				'  members[1] let_expr id=s@32 op==@34 type=S slot=g4 pos=28'//lf// &
				'    right struct_instance_expr type=S struct=S'//lf// &
				'      members[0] literal_expr type=i32 val=1'//lf// &
				'      members[1] literal_expr type=i32 val=2'//lf// &
				'  members[2] let_expr id=y@57 op==@59 type=i32 slot=g5 pos=53'//lf// &
				'    right dot_expr id=s@61 type=i32 slot=g4'//lf// &
				'      member unknown id=b@63 type=i32 field=1'//lf// &
				'struct S { a: i32, b: i32 }'//lf, &

			! The kind name of a continue statement has no space in it, like the other
			! kinds, since the port prints the same names
			parse_dump_str('for i in [0: 2] { continue; }', 'a') == &
				'root translation_unit type=unknown'//lf// &
				'  members[0] for_statement id=i@4 type=unknown slot=g4 pos=0'//lf// &
				'    body block_statement type=unknown pos=16'//lf// &
				'      members[0] continue_statement type=unknown pos=18'//lf// &
				'    array array_expr type=[i32; :]'//lf// &
				'      lbound literal_expr type=i32 val=0'//lf// &
				'      ubound literal_expr type=i32 val=2'//lf, &

			! With a diagnostic there's only its code, and no tree
			parse_dump_str('$', 'a') == &
				'diag E19'//lf, &

			! std::debug() is a println() of each arg's source text, type, and
			! value, on lines of their own.  A str is quoted, and the suffix of a
			! number is in its source text
			parse_dump_str("std::debug(7'i64, ""a"");", 'a') == &
				'root translation_unit type=unknown'//lf// &
				'  members[0] fn_call_intr_expr id=println@5 type=void ref=----- pos=0 prefix=std'//lf// &
				"    args[0] literal_expr type=str val=7'i64: i64 = "//lf// &
				'    args[1] literal_expr type=i64 val=7'//lf// &
				'    args[2] literal_expr type=str val=\n"a": str = "'//lf// &
				'    args[3] literal_expr type=str val=a'//lf// &
				'    args[4] literal_expr type=str val="'//lf, &

			! ... a receiver, a member chain, and an expression over lines, which
			! is one line in the label
			parse_dump_str('let v = [1]; v.debug();', 'a') == &
				'root translation_unit type=unknown'//lf// &
				'  members[0] let_expr id=v@4 op==@6 type=[i32; :] slot=g4 pos=0'//lf// &
				'    right array_expr type=[i32; :]'//lf// &
				'      elems[0] literal_expr type=i32 val=1'//lf// &
				'  members[1] fn_call_intr_expr id=println@15 type=void ref=-- pos=13 prefix=std'//lf// &
				'    args[0] literal_expr type=str val=v: [i32; :] = '//lf// &
				'    args[1] name_expr id=v@13 type=[i32; :] slot=g4'//lf, &
			index(parse_dump_str('struct P{x: f64} let p = P{x = 1.0};' &
				//'std::debug(p.x * 2.0);', 'a'), &
				'val=p.x * 2.0: f64 = '//lf) > 0, &
			index(parse_dump_str('let x = 1; std::debug(x +'//lf//char(9)//'  1, // c' &
				//lf//'x);', 'a'), &
				'val=x + 1: i32 = '//lf) > 0, &
			index(parse_dump_str('let x = 1; std::debug(x +'//lf//char(9)//'  1, // c' &
				//lf//'x);', 'a'), &
				'val=\nx: i32 = '//lf) > 0, &

			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_parse_dump

!===============================================================================

subroutine unit_test_ref(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'pass-by-reference'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/ref/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '43', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == '0', &
			interpret_file(path//'test-05.syntran', quiet) == '0', &
			interpret_file(path//'test-06.syntran', quiet) == '0', &
			interpret_file(path//'test-07.syntran', quiet) == '0', &
			interpret_file(path//'test-08.syntran', quiet) == '0', &
			interpret_file(path//'test-09.syntran', quiet) == 'true', &
			interpret_file(path//'test-10.syntran', quiet) == 'true', &
			interpret_file(path//'test-11.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_ref

!===============================================================================

subroutine unit_test_recursion(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'recursion'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/recursion/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == '0', &
			interpret_file(path//'test-02.syntran', quiet) == '0', &
			interpret_file(path//'test-03.syntran', quiet) == '0', &
			interpret_file(path//'test-04.syntran', quiet) == '0', &
			interpret_file(path//'test-05.syntran', quiet) == '0', &
			interpret_file(path//'test-06.syntran', quiet) == '0', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_recursion

!===============================================================================

subroutine unit_test_modules(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'module scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/modules/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &
			interpret_file(path//'test-05.syntran', quiet) == 'true', &
			interpret_file(path//'test-06.syntran', quiet) == 'true', &
			interpret_file(path//'test-07.syntran', quiet) == 'true', &
			interpret_file(path//'test-cwd.syntran', quiet) == 'true', &
			interpret_file(path//'test-cwd-qualified.syntran', quiet) == 'true', &
			interpret_file(path//'subdir/test-parent-import.syntran', quiet) == 'true', &
			interpret_file(path//'subdir/test-parent-qualified.syntran', quiet) == 'true', &
			interpret_file(path//'subdir/deep/test-grandparent.syntran', quiet) == 'true', &
			interpret_file(path//'subdir/deep/test-grandparent-qualified.syntran', quiet) == 'true', &
			interpret_file(path//'test-modvar-array.syntran', quiet) == 'true', &
			interpret_file(path//'test-modvar-array-qualified.syntran', quiet) == 'true', &
			interpret_file(path//'test-modvar-arrstruct.syntran', quiet) == 'true', &
			interpret_file(path//'test-struct-mod.syntran', quiet) == 'true', &
			interpret_file(path//'test-struct-mod-qualified.syntran', quiet) == 'true', &
			interpret_file(path//'test-struct-mod-qualified-annot.syntran', quiet) == 'true', &
			interpret_file(path//'test-struct-collision.syntran', quiet) == 'true', &
			interpret_file(path//'test-struct-collision-rev.syntran', quiet) == 'true', &
			interpret_file(path//'test-struct-transitive.syntran', quiet) == 'true', &
			interpret_file(path//'test-method-diamond.syntran', quiet) == 'true', &
			interpret_file(path//'test-fn-diamond.syntran', quiet) == 'true', &
			interpret_file(path//'test-fn-diamond-qual.syntran', quiet) == 'true', &
			interpret_file(path//'test-enum-mod.syntran', quiet) == 'true', &
			interpret_file(path//'test-enum-mod-qualified.syntran', quiet) == 'true', &
			interpret_file(path//'test-type-name-of.syntran', quiet) == 'true', &
			interpret_file(path//'test-qual-assign-ok.syntran', quiet) == 'true', &
			! Qualified assignment of a different struct/enum type is E48, c.f.
			! the unqualified struct_cookie/enum_cookie checks
			diag_has_code(get_diags_file(path//'test-qual-assign-struct-mismatch.syntran'), &
				EC_BINARY_TYPES), &
			diag_has_code(get_diags_file(path//'test-qual-assign-enum-mismatch.syntran'), &
				EC_BINARY_TYPES), &
			interpret_file(path//'test-circular.syntran', quiet) == '', &
			interpret_file(path//'test-duplicate-import.syntran', quiet) == '', &
			interpret_file(path//'test-duplicate-alias.syntran', quiet) == '', &
			interpret_file(path//'test-duplicate-mixed.syntran', quiet) == '', &
			interpret_file(path//'test-hyphen-ban.syntran', quiet) == '', &
			interpret_file(path//'test-std-ban.syntran', quiet) == '', &
			! `use std::*;` and `use std::name;` are the allowed forms of `use std`
			interpret_file(path//'test-std-glob.syntran', quiet) == 'true', &
			interpret_file(path//'test-std-glob-module.syntran', quiet) == 'true', &
			diag_has_code(get_diags_file(path//'test-std-glob-noleak.syntran'), &
				EC_STD_ONLY_FN), &
			diag_has_code(get_diags_file(path//'test-std-glob-before.syntran'), &
				EC_STD_ONLY_FN), &
			interpret_file(path//'test-std-name.syntran', quiet) == 'true', &
			interpret_file(path//'test-std-name-module.syntran', quiet) == 'true', &
			diag_has_code(get_diags_file(path//'test-std-name-only.syntran'), &
				EC_STD_ONLY_FN), &
			diag_has_code(get_diags_file(path//'test-std-name-before.syntran'), &
				EC_STD_ONLY_FN), &
			diag_has_code(get_diags_file(path//'test-std-name-noleak.syntran'), &
				EC_STD_ONLY_FN), &
			interpret_file(path//'test-std-ban-path.syntran', quiet) == '', &
			interpret_file(path//'test-keyword-ban.syntran', quiet) == '', &
			interpret_file(path//'test-alias-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-alias-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-alias-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-alias-04.syntran', quiet) == 'true', &
			interpret_file(path//'test-alias-collision.syntran', quiet) == '', &
			interpret_file(path//'test-alias-keyword-ban.syntran', quiet) == '', &
			interpret_file(path//'test-alias-std-ban.syntran', quiet) == '', &
			interpret_file(path//'test-alias-with-glob.syntran', quiet) == '', &
			interpret_file(path//'test-alias-hyphen.syntran', quiet) == '', &
			interpret_file(path//'test-bad-expr-import.syntran', quiet) == '', &
			diag_has_code(get_diags_file(path//'test-bad-expr-import.syntran'), &
				EC_BAD_EXPR), &
			diag_loc_ok(get_diags_file(path//'test-bad-expr-import.syntran'), &
				EC_BAD_EXPR, path//'bad_expr_mod.syntran', 10, 1, 6), &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_modules

!===============================================================================

subroutine unit_test_dict(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'dict scripts'

	character(len = *), parameter :: path = 'src/tests/test-src/dict/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_dict

!===============================================================================

subroutine unit_test_array_bool(npass, nfail)

	! More advanced tests on longer scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'bool array scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/array-bool/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_array_bool

!===============================================================================

subroutine unit_test_f32_2(npass, nfail)

	! More advanced f32 tests on longer syntran scripts

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f32 scripts'

	! Path to syntran test files from root of repo
	character(len = *), parameter :: path = 'src/tests/test-src/f32/'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! TODO: more tests

	tests = &
		[   &
			interpret_file(path//'test-01.syntran', quiet) == 'true', &
			interpret_file(path//'test-02.syntran', quiet) == 'true', &
			interpret_file(path//'test-03.syntran', quiet) == 'true', &
			interpret_file(path//'test-04.syntran', quiet) == 'true', &
			.false.  & ! so I don't have to bother w/ trailing commas
		]

	! Trim dummy false element
	tests = tests(1: size(tests) - 1)

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_f32_2

!===============================================================================

subroutine unit_test_bad_syntax(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'bad syntax'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! Anything with a syntax error should evaluate to an empty string.  Set
	! quiet arg to not pollute the logs with error messages that I intend
	! to trigger

	! TODO: check edge cases of power operator with negative int args:
	!  + 0 **  0 ?
	!  + 2 ** -2 ? (real but not int)
	!  + etc.

	tests = &
		[   &
			eval('1 +* 2', quiet) == '', &
			eval('3 - 4 + ', quiet) == '', &
			eval('1 + 123456789123456789', quiet) == '', &
			eval('1 + $', quiet) == '', &
			eval('4) + 5', quiet) == '', &
			eval('true + 4', quiet) == '', &
			eval('+true', quiet) == '', &
			eval('not 1', quiet) == '', &
			eval('true == 1', quiet) == '', &
			eval('0 == false', quiet) == '', &
			eval('0 != false', quiet) == '', &
			eval('0  < false', quiet) == '', &
			eval('0  > false', quiet) == '', &
			eval('0 <= false', quiet) == '', &
			eval('0 >= false', quiet) == '', &
			eval('true >= false', quiet) == '', &
			eval('1 + (2 == 3)', quiet) == '', &
			eval('1.3 >= false', quiet) == '', &
			eval('1.0 == 1', quiet) == '', &  ! I'm open to debate
			eval('1 == 1.0', quiet) == '', &
			eval('1.0 + true', quiet) == '', &
			eval('true - 1.0', quiet) == '', &
			eval('true and 1.0', quiet) == '', &
			eval('1.234e+1e+2', quiet) == '', &
			interpret( &
				'let a = 2;'// &
				'let a = 3', quiet) == '',     &
			interpret( &
				'let aaa = 3;'// &
				'let aa = aaa - 1;'// &
				'let b = a - 1', quiet) == '',     &
			interpret( &
				'let a = b', quiet) == '',     &
			interpret( &
				'let a = 1;'// &
				'a = true', quiet) == '',     &
			interpret( &
				'let cute = 1;'// &
				'let cup = 2;'// &
				'let at = 3;'// &
				'let as = 4;'// &
				'let he = 5;'// &
				'let us = 6;'// &
				'let i = 7;'// &
				'a;', quiet) == '', &
			interpret( &
				'//let a = 1;'//line_feed// &
				'a;', quiet) == '',     &
			eval('let a + 1 = 2;', quiet) == '', &
			eval('let = 2;', quiet) == '', &
			eval('let a = 2 3;', quiet) == '', &
			eval('max(2);', quiet)  == '',  & ! arguable.  see comments in core.f90
			eval('size([0; 6, 7, 8], 2, 3);', quiet)  == '',  &
			eval('7 * false;', quiet) == '', &
			eval('let v = [0: 5]; v[1::4];', quiet) == '', &  ! empty step between two colons is a parse error
			eval('let v = [0: 5]; v[1: :4];', quiet) == '' &  ! empty step between two colons is a parse error
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_bad_syntax

!===============================================================================

subroutine unit_test_return_paths(npass, nfail)

	! Tests for the parse-time all-paths-return check.

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'all-paths return check'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	! --- Negative cases: each should produce a diagnostic, eval to '' ---

	! if without else: the else path falls off the end
	tests = &
		[   &
			interpret( &
				'fn f(x: i32): i32 {'// &
				'  if x > 0 { return 1; }'// &
				'}'// &
				'f(1);', quiet) == '',       &

			! if/else where only the then-branch returns
			interpret( &
				'fn f(x: i32): i32 {'// &
				'  if x > 0 { return 1; } else { let y = 2; }'// &
				'}'// &
				'f(1);', quiet) == '',       &

			! return only inside a for loop, no trailing return
			interpret( &
				'fn f(): i32 {'// &
				'  for i in [0: 3] { return i; }'// &
				'}'// &
				'f();', quiet) == '',        &

			! return only inside a while loop, no trailing return
			interpret( &
				'fn f(): i32 {'// &
				'  let i = 0;'// &
				'  while i < 3 { return i; }'// &
				'}'// &
				'f();', quiet) == '',        &

			! nested if: outer has else but inner if lacks else
			interpret( &
				'fn f(x: i32, y: i32): i32 {'// &
				'  if x > 0 {'// &
				'    if y > 0 { return 1; }'// &
				'  } else {'// &
				'    return 2;'// &
				'  }'// &
				'}'// &
				'f(1,1);', quiet) == '',     &

			! void function: if without else, no return on else path
			interpret( &
				'fn g(x: i32) {'// &
				'  if x > 0 { return; }'// &
				'}'// &
				'g(1);', quiet) == '',       &

			.false.   & ! avoid trailing comma
		]
	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label//' (negative)', npass, nfail)

	! --- Positive cases: these must still evaluate successfully ---

	tests = &
		[   &
			! if/else both return
			interpret( &
				'fn f(x: i32): i32 {'// &
				'  if x > 0 { return 1; } else { return 2; }'// &
				'}'// &
				'f(5);') == '1',            &

			interpret( &
				'fn f(x: i32): i32 {'// &
				'  if x > 0 { return 1; } else { return 2; }'// &
				'}'// &
				'f(-1);') == '2',           &

			! if-return then unconditional trailing return
			interpret( &
				'fn f(x: i32): i32 {'// &
				'  if x > 0 { return 1; }'// &
				'  return 2;'// &
				'}'// &
				'f(5);') == '1',            &

			interpret( &
				'fn f(x: i32): i32 {'// &
				'  if x > 0 { return 1; }'// &
				'  return 2;'// &
				'}'// &
				'f(-1);') == '2',           &

			! else-if chain ending with a final else, all branches return
			interpret( &
				'fn f(x: i32): i32 {'// &
				'  if x > 2 { return 3; }'// &
				'  else if x > 1 { return 2; }'// &
				'  else { return 1; }'// &
				'}'// &
				'f(5);') == '3',            &

			interpret( &
				'fn f(x: i32): i32 {'// &
				'  if x > 2 { return 3; }'// &
				'  else if x > 1 { return 2; }'// &
				'  else { return 1; }'// &
				'}'// &
				'f(0);') == '1',            &

			! loop followed by trailing return (the common codebase style)
			interpret( &
				'fn f(): i32 {'// &
				'  let s = 0;'// &
				'  for i in [0: 3] { s = s + i; }'// &
				'  return s;'// &
				'}'// &
				'f();') == '3',             &

			! void function with bare return; on all paths
			interpret( &
				'fn g(x: i32) {'// &
				'  if x > 0 { return; } else { return; }'// &
				'}'// &
				'g(1); 0;') == '0',         &

			.false.   & ! avoid trailing comma
		]
	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label//' (positive)', npass, nfail)

end subroutine unit_test_return_paths

!===============================================================================

subroutine unit_test_error_codes(npass, nfail)

	! Tests for the error-code registry in errors.f90 (rust-`error[E0631]`
	! style codes).  Checks:
	!   1. every registered code is unique
	!   2. every code matches the `[ERIW][0-9]+` format (no zero-padding)
	!   3. every reachable compile-time EC_* code surfaces via a bad program
	!      through the `diags` out-arg of eval()/interpret_file()
	!   4. a sample of internal/warning constructors that aren't reachable
	!      from a one-line bad program emit their code directly
	!
	! IC_*/WC_* (internal, warning) codes are out of scope for section 3 --
	! only a few representative IC_*/WC_* spot checks remain in section 4.
	!
	! RC_* (runtime) codes are no longer out of scope: most are reachable
	! end-to-end and are tested in unit_test_runtime_errors() below
	!
	! EC_BAD_ARG_RANK (E47) and EC_FN_PTR_STRUCT_MEMBER (E90) are formally
	! retired (see errors.f90) and are intentionally excluded from section 3
	! -- their constructors were deleted, so neither can ever be reached by
	! any program
	!
	! EC_INC_READ (E67) and EC_MOD_READ (E69) are also excluded from section 3
	! here.  Reaching them end-to-end requires a path that exists but cannot
	! be read (e.g. a directory passed to #include()/use), but open()/read()
	! error behavior on such paths varies across compiler runtimes (gfortran
	! errors immediately; ifx has been observed to silently succeed with empty
	! content).  They are instead tested end-to-end in
	! unit_test_dir_unreadable_errors() below, which only runs under gfortran

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'error codes'

	! Dummy source path used only so module/include resolution (which derives
	! a search dir from src_file) and EC_BAD_EXPR (which requires non-REPL
	! mode) work.  The file itself need not exist
	character(len = *), parameter :: MODSRC = &
		'src/tests/test-src/modules/_diag.syntran'

	character(len = *), parameter :: P = 'src/tests/test-src/errors/'

	logical, allocatable :: tests(:)

	type(string_vector_t) :: codes

	character(len = :), allocatable :: c

	integer :: i, num, bucket, maxnum, io

	logical :: unique, fmt_ok

	logical, allocatable :: seen(:,:)

	write(*,*) 'Unit testing '//label//' ...'

	codes = get_all_error_codes()

	! 2. format: one of E/R/I/W followed by 1+ digits, no leading zero.
	! Checked before uniqueness (1.) below, since that check depends on
	! every code matching this shape
	fmt_ok = .true.
	do i = 1, codes%len_
		c = codes%v(i)%s
		if (len(c) < 2) then
			fmt_ok = .false.
			cycle
		end if
		if (.not. any(c(1:1) == ['E', 'R', 'I', 'W'])) fmt_ok = .false.
		if (verify(c(2:), '0123456789') /= 0) fmt_ok = .false.
		if (c(2:2) == '0') fmt_ok = .false.  ! no leading zero / zero-padding
	end do

	! 1. uniqueness, O(n): every well-formed code is a unique (letter bucket,
	! integer) pair, so direct-address a "seen" table instead of comparing
	! all O(n^2) pairs.  Malformed codes are skipped here; fmt_ok above
	! already flags those
	maxnum = 0
	do i = 1, codes%len_
		c = codes%v(i)%s
		if (len(c) < 2) cycle
		read(c(2:), *, iostat = io) num
		if (io == 0) maxnum = max(maxnum, num)
	end do

	allocate(seen(4, 0:maxnum))
	seen = .false.
	unique = .true.
	do i = 1, codes%len_
		c = codes%v(i)%s
		if (len(c) < 2) cycle
		bucket = index('ERIW', c(1:1))  ! 1..4, or 0 if malformed
		read(c(2:), *, iostat = io) num
		if (bucket == 0 .or. io /= 0) cycle  ! malformed; fmt_ok already flagged it
		if (seen(bucket, num)) unique = .false.
		seen(bucket, num) = .true.
	end do

	tests = &
		[   &
			unique, &
			fmt_ok, &

			! 3. end-to-end emission via diags.  One snippet per reachable
			! EC_* code, roughly in EC_* declaration order
			diag_has_code(get_diags("123456789123456789'i32;"), EC_BAD_I32), &
			diag_has_code(get_diags('99999999999999999999999999;'), EC_BAD_I64), &
			diag_has_code(get_diags("0xFFFFFFFFF'i32;"), EC_BAD_HEX32), &
			diag_has_code(get_diags('0xFFFFFFFFFFFFFFFFF;'), EC_BAD_HEX64), &
			diag_has_code(get_diags("0o77777777777'i32;"), EC_BAD_OCT32), &
			diag_has_code(get_diags('0o7777777777777777777777;'), EC_BAD_OCT64), &
			diag_has_code(get_diags( &
				"0b100000000000000000000000000000000'i32;"), EC_BAD_BIN32), &
			diag_has_code(get_diags( &
				'0b10000000000000000000000000000000000000000000000000000000000000001;'), &
				EC_BAD_BIN64), &
			diag_has_code(get_diags('1 + 1;', MODSRC), EC_BAD_EXPR), &
			diag_has_code(get_diags('"abc;'), EC_UNTERMINATED_STR), &
			diag_has_code(get_diags('r"abc;'), EC_UNTERMINATED_RAW_STR), &
			diag_has_code(get_diags( &
				'struct S{x:i32} let a = [S{x=1}, S{x=2}, S{x=3}]; let b = a[0:2];'), &
				EC_ARRAY_STRUCT_SLICE), &
			! These cases are parsed speculatively (e.g. as a possible
			! assignment LHS) and then rewound/re-parsed as a plain expr if
			! that guess is wrong.  Check that the diagnostic isn't pushed
			! twice (once per parse attempt)
			diag_count_code(get_diags( &
				'struct S{x:i32} let a = [S{x=1}, S{x=2}, S{x=3}]; let b = a[0:2];'), &
				EC_ARRAY_STRUCT_SLICE) == 1, &
			diag_has_code(get_diags('let a=[1,2,3]; a[1.0];'), EC_NON_INT_SUBSCRIPT), &
			diag_count_code(get_diags('let a=[1,2,3]; a[1.0];'), EC_NON_INT_SUBSCRIPT) == 1, &
			! A member of an undeclared fn's result is just the E29, not also an
			! E28 for the member name
			diag_count_code(get_diags('h().x;'), EC_UNDECLARE_FN) == 1, &
			.not. diag_has_code(get_diags('h().x;'), EC_UNDECLARE_VAR), &
			diag_has_code(get_diags('fn f(x: nope): i32 { return 1; }'), EC_BAD_TYPE), &
			! A misspelled struct name in a type annotation should suggest the
			! closest declared struct name
			diag_suggests(get_diags( &
				'struct P{x:i32} fn f(a: Pp): i32 { return 0; }'), 'P'), &
			! A typo'd primitive type has no struct to suggest, so no help
			! line should be emitted at all
			.not. diag_has_text(get_diags( &
				'fn f(x: i34): i32 { return 1; }'), 'did you mean'), &
			diag_has_code(get_diags("1'foo;"), EC_BAD_TYPE_SUFFIX), &
			diag_has_code(get_diags("4.0'i32;"), EC_FLOAT_INT_SUFFIX), &
			diag_count_code(get_diags("4.0'i32;"), EC_FLOAT_INT_SUFFIX) == 1, &
			diag_has_code(get_diags('$;'), EC_UNEXPECTED_CHAR), &
			diag_has_code(get_diags('let a = ;'), EC_UNEXPECTED_TOKEN), &
			! E20's message names the expected thing in plain words instead of
			! an internal kind name, and a second match() failure at the exact
			! same token (e.g. the missing operand here, then the `;` match
			! re-failing on that same token) is de-duped to a single E20
			diag_has_text(get_diags('1 + ;'), 'expected an expression'), &
			.not. diag_has_text(get_diags('1 + ;'), 'of kind'), &
			diag_count_code(get_diags('1 + ;'), EC_UNEXPECTED_TOKEN) == 1, &
			diag_count_code(get_diags('1 +'), EC_UNEXPECTED_TOKEN) == 1, &
			diag_has_text(get_diags('1 +'), 'end of input'), &
			! "expected X, found Y", with what is missing first.  End of input
			! is not a token, so it isn't called an unexpected one
			diag_has_text(get_diags('let x = 0'), 'expected `;`, found end of input'), &
			.not. diag_has_text(get_diags('let x = 0'), 'unexpected token end'), &
			diag_has_text(get_diags('let x = 0'), 'expected `;` here'), &
			diag_has_text(get_diags('let x = (1 + 2;'), 'expected `)`, found `;`'), &
			diag_has_text(get_diags('let x = (1 + 2;'), 'unexpected token'), &
			diag_has_code(get_diags( &
				'fn f() { let x = 1; } let a = f();'), EC_VOID_ASSIGN), &
			! Void fns have nothing to return, so they must not also trigger
			! EC_NO_RETURN alongside EC_VOID_ASSIGN above
			.not. diag_has_code(get_diags( &
				'fn f() { let x = 1; } let a = f();'), EC_NO_RETURN), &
			diag_has_code(get_diags('let a = 1; let a = 2;'), EC_REDECLARE_VAR), &
			! Detected only in the signature pass -- the dict insert there uses
			! overwrite = .false.  parse_unit() (parse_misc.f90) merges that
			! pass's diagnostics back in via is_pass0_only_diag(), since the
			! final pass must overwrite and so never sees the collision
			diag_count_code(get_diags('let a = 1; let a = 2;'), EC_REDECLARE_VAR) == 1, &
			! The merge is unconditional (not just when the final pass comes
			! back clean), so a real redeclaration is no longer masked by an
			! unrelated error elsewhere in the file
			diag_has_code(get_diags( &
				'let a = 1; let a = 2; let zz = true + 1;'), EC_REDECLARE_VAR), &
			diag_has_code(get_diags( &
				'let a = 1; let a = 2; let zz = true + 1;'), EC_BINARY_TYPES), &
			diag_has_code(get_diags('struct S{x:i32, x:i32}'), EC_REDECLARE_MEM), &
			diag_has_code(get_diags('struct S{x:i32, fn x(){}}'), EC_MEMBER_METHOD_CLASH), &
			diag_count_code(get_diags('struct S{x:i32, fn x(){}}'), EC_MEMBER_METHOD_CLASH) == 1, &
			.not. diag_has_code(get_diags('struct S{x:i32, fn y(){}}'), EC_MEMBER_METHOD_CLASH), &
			diag_has_code(get_diags( &
				'fn f():i32{return 1;} fn f():i32{return 2;}'), EC_REDECLARE_FN), &
			! same signature-pass-only reasoning as EC_REDECLARE_VAR above
			diag_count_code(get_diags( &
				'fn f():i32{return 1;} fn f():i32{return 2;}'), EC_REDECLARE_FN) == 1, &
			diag_has_code(get_diags('fn min():i32{return 1;}'), EC_REDECLARE_INTR_FN), &
			diag_has_code(get_diags('struct S{x:i32} struct S{y:i32}'), EC_REDECLARE_STRUCT), &
			diag_has_code(get_diags('struct i32{x:i32}'), EC_REDECLARE_PRIMITIVE), &
			diag_has_code(get_diags('let a = b;'), EC_UNDECLARE_VAR), &
			! A genuinely undeclared name is caught by both passes, and their
			! "did you mean ...?" suggestions can differ (pass 1's `vars`
			! dict already contains names pass 0 hadn't reached yet in source
			! order) -- diag_key()'s help-suffix stripping must still dedup
			! this down to a single diagnostic, not two
			diag_count_code(get_diags('let a = b;'), EC_UNDECLARE_VAR) == 1, &
			! Use-before-declaration is also signature-pass-only: pass 0
			! already inserted the later `let x` into the vars dict, so the
			! final pass resolves `x` happily and never re-detects it
			diag_has_code(get_diags('let y = x; let x = 1;'), EC_UNDECLARE_VAR), &
			! A genuinely undeclared name elsewhere in the same file must not
			! be dropped just because a use-before-declaration also occurs
			! there: the merge's dedup is per-diagnostic, not per-code
			diag_count_code(get_diags( &
				'let y = x; let x = 1; let q = b;'), EC_UNDECLARE_VAR) == 2, &
			! A misspelled struct instantiator `Poimt{...}` is ambiguous with
			! a plain identifier (c.f. `if my_bool {...}`), so it falls back
			! to the undeclared-variable path.  With no close variable name in
			! scope, that path should fall back further to a struct-name
			! suggestion
			diag_suggests(get_diags( &
				'struct Point{x:i32} let a=Poimt{x=1};'), 'Point'), &
			! But a close variable name must still win over any struct name,
			! e.g. a misspelled boolean in `if my_bewl {...}` should suggest
			! the variable `my_bool`, not any struct
			diag_suggests(get_diags( &
				'struct Point{x:i32} let my_bool=true; if my_bewl {}'), &
				'my_bool'), &
			.not. diag_suggests(get_diags( &
				'struct Point{x:i32} let my_bool=true; if my_bewl {}'), &
				'Point'), &
			diag_has_code(get_diags('nope();'), EC_UNDECLARE_FN), &
			diag_count_code(get_diags('nope();'), EC_UNDECLARE_FN) == 1, &
			! Cascading E9 from E29: println() and subsequent calls after an undefined
			! function should not generate spurious "bad expression" errors
			diag_count_code(get_diags( &
				'let x = nope(); println(x);'), EC_BAD_EXPR) == 0, &
			diag_count_code(get_diags( &
				'let x = nope(); println(x);'), EC_UNDECLARE_FN) == 1, &
			! Calling a method on the (unknown_type) result of an unresolved
			! qualified fn call, e.g. a struct-module `new()` from a module
			! that was never `use`d, must not desync the parser into a
			! cascade of "unexpected token" errors from the trailing arg
			! list.  Only the single undeclared-fn error should appear, and
			! it should hint that the module may not be imported
			diag_has_code(get_diags( &
				'let d = nomod::new(); d.set(1);'), EC_UNDECLARE_FN), &
			diag_count_code(get_diags( &
				'let d = nomod::new(); d.set(1);'), EC_UNEXPECTED_TOKEN) == 0, &
			! The module name itself is color-highlighted (ANSI codes sit
			! between the surrounding backticks), so check the literal parts
			! on either side rather than the whole phrase as one substring
			diag_has_text(get_diags( &
				'let d = nomod::new(); d.set(1);'), &
				'did you `use` module `'), &
			diag_has_text(get_diags( &
				'let d = nomod::new(); d.set(1);'), &
				'`?'), &
			! Same cascade-prevention check for a method-sugar call of an undeclared fn
			! on a receiver of a known type, which must still consume the call's
			! argument list
			diag_has_code(get_diags('let x = 3; x.foo(1);'), EC_UNDECLARE_FN), &
			diag_count_code(get_diags( &
				'let x = 3; x.foo(1);'), EC_UNEXPECTED_TOKEN) == 0, &
			diag_has_code(get_diags( &
				'let a = reshape([1,2,3,4], [2,2]);'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags('fn f(): i32 { let x = 1; }'), EC_NO_RETURN), &
			diag_has_code(get_diags( &
				'fn f(b:bool): i32 { if b {return 1;} }'), EC_MISSING_RETURN), &
			diag_has_code(get_diags('let a = abs(1, 2);'), EC_BAD_ARG_COUNT), &
			! count/all/any take a dim but no mask, while sum/product/minval/maxval
			! take a dim and/or a mask
			diag_has_code(get_diags('let a = count([true], 0, 1);'), EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags('let a = all([true], 0, 1);'), EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags('let a = count([true], [true]);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let a = minval([1, 2], 0, [true, true], 1);'), EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags('let a = maxval([1, 2], 0, [true, true], 1);'), EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags('let a = product([1, 2], 0, [true, true], 1);'), EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags('let a = sum([1, 2], 0, 1, 2);'), EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags('let a = minval([1, 2], 0, 1);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let a = product([1, 2], 0, 1);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let a = minval([1, 2], [1, 2]);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let a = sum([1, 2], 1.0);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let a = count([true], true);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let a = sum([1, 2], 0, 1);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('let a = sum(1, 0);'), EC_BAD_ARG_TYPE), &
			! A dim reduction of a rank-2 array is rank-1, not a scalar
			diag_has_code(get_diags( &
				'fn f(a: [i32; :, :]): i32 { return sum(a, 0); }'), EC_BAD_RET_TYPE), &
			diag_has_code(get_diags('let a = min(1);'), EC_TOO_FEW_ARGS), &
			diag_has_code(get_diags( &
				'let a=[1,2]; let b = size(a, 0, 1);'), EC_TOO_MANY_ARGS), &
			diag_has_code(get_diags('let a=[1,2,3]; let b = a[1,2];'), EC_BAD_SUB_COUNT), &
			diag_count_code(get_diags('let a=[1,2,3]; let b = a[1,2];'), EC_BAD_SUB_COUNT) == 1, &
			! Too few subscripts used to read past the end of lsubscripts in
			! parse_subscripts(), crashing instead of reporting E36
			diag_has_code(get_diags('let m=[0;2,3]; let b = m[0];'), EC_BAD_SUB_COUNT), &
			diag_count_code(get_diags('let m=[0;2,3]; let b = m[0];'), EC_BAD_SUB_COUNT) == 1, &
			diag_has_code(get_diags('let m=[0;2,3]; let b = abs(m)[0];'), EC_BAD_SUB_COUNT), &
			diag_count_code(get_diags('let m=[0;2,3]; let b = abs(m)[0];'), EC_BAD_SUB_COUNT) == 1, &
			diag_has_code(get_diags('let m=[0;2,3]; let b = m[:];'), EC_BAD_SUB_COUNT), &
			! Regression: a fwd-referenced fn's rank-2 array result, fed
			! through matmul and sliced, used to get a bogus rank in parse
			! pass 0 (matmul_out_rank() on an unresolved-type operand), which
			! wrongly tripped EC_BAD_SUB_COUNT here on a valid 2-subscript
			! access
			.not. diag_has_code(get_diags( &
				'fn f():i32{let b=[1;2,2]; let a=h()@b; return a[1,1];} ' // &
				'fn h():[i32;:,:]{let q=[7;2,2]; return q;} f();'), &
				EC_BAD_SUB_COUNT), &
			diag_has_code(get_diags( &
				'let a=[1,2,3,4,5,6,7,8,9]; let idx=[0;2,2]; let b = a[idx];'), &
				EC_BAD_SUB_RANK), &
			diag_count_code(get_diags( &
				'let a=[1,2,3,4,5,6,7,8,9]; let idx=[0;2,2]; let b = a[idx];'), &
				EC_BAD_SUB_RANK) == 1, &
			diag_has_code(get_diags('let a=[0,1,2,3,4]; let b = a[::1];'), EC_EMPTY_STEP), &
			diag_count_code(get_diags('let a=[0,1,2,3,4]; let b = a[::1];'), EC_EMPTY_STEP) == 1, &
			diag_has_code(get_diags('let a = 5; let b = a[0];'), EC_SCALAR_SUBSCRIPT), &
			diag_count_code(get_diags('let a = 5; let b = a[0];'), EC_SCALAR_SUBSCRIPT) == 1, &
			diag_has_code(get_diags( &
				'let a = [0; 2,2]; let b = [1,2]; let c = [b, a];'), EC_BAD_CAT_RANK), &
			diag_count_code(get_diags( &
				'let a = [0; 2,2]; let b = [1,2]; let c = [b, a];'), EC_BAD_CAT_RANK) == 1, &
			! first-operand site (parse_array.f90, before the comma loop) --
			! separate code from the per-element check the row above hits
			diag_count_code(get_diags( &
				'let a = [0; 2,2]; let b = [1,2]; let c = [a, b];'), EC_BAD_CAT_RANK) == 1, &
			diag_has_code(get_diags('fn f(): i32 { return 1.0; }'), EC_BAD_RET_TYPE), &
			diag_has_code(get_diags( &
				'fn f(x: i32): i32 { return x; } let a = f(1.0);'), EC_BAD_ARG_TYPE), &
			! calling through a fn pointer reuses the same arg-count/type
			! checks as a direct call (check_call_arg), just against the
			! pointer's stored signature instead of a fn_t's params
			diag_has_code(get_diags( &
				'fn dbl(n: i32): i32 { return 2*n; } ' // &
				'fn apply(f: fn(f32): f32, x: f32): f32 { return f(x); } ' // &
				'apply(dbl, 1.0);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'fn dbl(n: i32): i32 { return 2*n; } let f = dbl; f(1, 2);'), &
				EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags('fn f(x: &i32) {} f(1);'), EC_BAD_ARG_VAL), &
			diag_has_code(get_diags( &
				'fn f(x: i32) {} let a=1; f(&a);'), EC_BAD_ARG_REF), &
			diag_has_code(get_diags('fn f(x: &i32){} f(&(1+1));'), EC_NON_NAME_REF), &
			diag_has_code(get_diags( &
				'fn f(x: &i32){} let a=[1,2]; f(&a[0]);'), EC_SUB_REF), &
			! EC_BAD_ARG_RANK (E47) excluded -- dead code, see note above
			diag_has_code(get_diags('true + 4;'), EC_BINARY_TYPES), &
			diag_has_code(get_diags( &
				'let a = [1,2; 2,2]; let b = [3,4]; let c = a + b;'), EC_BINARY_RANKS), &
			diag_has_code(get_diags('-true;'), EC_UNARY_TYPES), &
			diag_has_code(get_diags('for i in 5 {}'), EC_NON_ARRAY_LOOP), &
			! Regression: a fwd-referenced fn's array-typed result used to be
			! seen as scalar/unknown in parse pass 0 (its real type isn't
			! known until pass 1), wrongly tripping EC_NON_ARRAY_LOOP here on
			! a valid `for` over that result
			.not. diag_has_code(get_diags( &
				'fn f():i32{let a=h(); for i in a {} return 1;} ' // &
				'fn h():[i32;:]{return [1,2];} f();'), &
				EC_NON_ARRAY_LOOP), &
			diag_has_code(get_diags('if 5 {}'), EC_NON_BOOL_CONDITION), &
			diag_has_code(get_diags('let a = [0: 1.0; 5];'), EC_NON_FLOAT_LEN_RANGE), &
			diag_has_code(get_diags('let a = [0.0: 1.0; "x"];'), EC_NON_INT_LEN), &
			diag_has_code(get_diags('let a = [0; 2, 2.5];'), EC_NON_INT_SIZE), &
			diag_has_code(get_diags('let a = [0: 1.0; 5];'), EC_BOUND_TYPE_MISMATCH), &
			diag_has_code(get_diags('let a = [1: 2.0: 5];'), EC_BOUND_TYPE_MISMATCH), &
			diag_has_code(get_diags('let a = [1: 2.0];'), EC_BOUND_TYPE_MISMATCH), &
			diag_has_code(get_diags('let a = ["a": "z"];'), EC_NON_NUM_RANGE), &
			diag_has_code(get_diags('let b=[1,2,3]; let a = [b; 5];'), EC_NON_SCA_VAL), &
			diag_has_code(get_diags('let a = [1.0: 5.0];'), EC_NON_INT_RANGE), &
			diag_has_code(get_diags('let a = [1, "a"];'), EC_HET_ARRAY), &
			diag_has_text(get_diags('let a = [1, "a"];'), &
				'has type `str` but the first element has type `i32`'), &
			diag_has_text(get_diags( &
				'let a = ["a","b"]; let b = [1,2]; let c = [a, a, b];'), &
				'has type `[i32; :]` but the first element has type `[str; :]`'), &
			diag_has_text(get_diags( &
				'struct A{x:i32} struct B{x:i32} ' // &
				'let c = [A{x=1}, B{x=1}];'), &
				'has type `B` but the first element has type `A`'), &
			! Regression: cat'ing arrays of mismatched element types used to
			! skip this check entirely (only top-level `array_type` was
			! compared, never the element type inside), crashing at runtime
			! instead of erroring here
			diag_has_code(get_diags( &
				'let a = ["a","b"]; let b = [1,2]; let c = [a, a, b];'), &
				EC_HET_ARRAY), &
			diag_count_code(get_diags( &
				'let a = ["a","b"]; let b = [1,2]; let c = [a, a, b];'), &
				EC_HET_ARRAY) == 1, &
			diag_has_code(get_diags( &
				"let a = [1'i64, 2'i64]; " // &
				'let c = [a[0:1], a[1:2], [0; 3]];'), &
				EC_HET_ARRAY), &
			diag_has_code(get_diags('let c = [[1.0, 2.0], [1, 2]];'), &
				EC_HET_ARRAY), &
			diag_has_code(get_diags( &
				'struct A{x:i32} struct B{x:i32} ' // &
				'let c = [A{x=1}, B{x=1}];'), &
				EC_HET_ARRAY), &
			! Rank mismatch (E40) is a separate diagnostic -- it must not
			! also be double-reported as a heterogeneous-element mismatch
			.not. diag_has_code(get_diags( &
				'let a = [0; 2,2]; let b = [1,2]; let c = [b, a];'), &
				EC_HET_ARRAY), &
			! Valid same-type array concatenation must not raise E59
			.not. diag_has_code(get_diags( &
				'let a = [1,2]; let c = [a, a[0:1], [0; 3]];'), &
				EC_HET_ARRAY), &
			diag_has_code(get_diags( &
				'struct S{x:i32, y:i32} let s = S{x=1, x=2};'), EC_UNSET_MEMBER), &
			diag_has_code(get_diags( &
				'struct S{x:i32, y:i32} let s = S{x=1, x=2};'), EC_RESET_MEMBER), &
			diag_has_code(get_diags('let a = 5; let b = a.x;'), EC_NON_STRUCT_DOT), &
			diag_has_code(get_diags( &
				'struct S{x:i32} let s=S{x=1}; let b = s.y;'), EC_BAD_MEMBER_NAME), &
			diag_count_code(get_diags( &
				'struct S{x:i32} let s=S{x=1}; let b = s.y;'), EC_BAD_MEMBER_NAME) == 1, &
			! A misspelled member access should suggest the closest member
			diag_suggests(get_diags( &
				'struct S{x:i32} let s=S{x=1}; let b = s.y;'), 'x'), &
			diag_has_code(get_diags( &
				'struct S{x:i32} let s=S{z=1};'), EC_BAD_MEMBER_NAME_SHORT), &
			! Same suggestion for a misspelled member in an instantiator
			diag_suggests(get_diags( &
				'struct S{x:i32} let s=S{z=1};'), 'x'), &
			diag_has_code(get_diags( &
				'struct S{x:i32} let s=S{x=1.0};'), EC_BAD_MEMBER_TYPE), &
			diag_has_code(get_diags( &
				'#include("does_not_exist_xyz.syntran");'), EC_INC_404), &
			! EC_INC_READ (E67) excluded -- see note above, tested in
			! unit_test_dir_unreadable_errors() instead
			diag_has_code(get_diags('use no_such_module_xyz;', MODSRC), EC_MOD_404), &
			! EC_MOD_READ (E69) excluded -- see note above, tested in
			! unit_test_dir_unreadable_errors() instead
			diag_has_code(get_diags('use circular_a;', MODSRC), EC_CIRCULAR_IMPORT), &
			diag_has_code(get_diags( &
				'use mymath; use mymath;', MODSRC), EC_DUPLICATE_IMPORT), &
			diag_has_code(get_diags('use foo-bar;', MODSRC), EC_MOD_HYPHEN), &
			diag_has_code(get_diags('use let;', MODSRC), EC_MOD_KEYWORD), &
			diag_has_code(get_diags('use std;', MODSRC), EC_MOD_RESERVED_STD), &
			.not. diag_has_code(get_diags('use std::reshape;', MODSRC), EC_MOD_RESERVED_STD), &
			diag_has_code(get_diags('use std::reshap;', MODSRC), EC_STD_UNKNOWN_NAME), &
			! A legacy intrinsic is already callable without the prefix, so importing
			! it is fine, but its name must be a real fn
			.not. diag_has_code(get_diags('use std::println;', MODSRC), EC_STD_UNKNOWN_NAME), &
			diag_has_code(get_diags('use std::printl;', MODSRC), EC_STD_UNKNOWN_NAME), &
			diag_has_code(get_diags('use std::1;', MODSRC), EC_MOD_RESERVED_STD), &
			diag_has_code(get_diags('use std as s;', MODSRC), EC_MOD_RESERVED_STD), &
			.not. diag_has_code(get_diags('use std::*;', MODSRC), EC_MOD_RESERVED_STD), &
			diag_has_code(get_diags('use foo bar;', MODSRC), EC_MOD_SPACE), &
			diag_has_code(get_diags('use foo as let;', MODSRC), EC_ALIAS_KEYWORD), &
			diag_has_code(get_diags('use foo as std;', MODSRC), EC_ALIAS_RESERVED_STD), &
			diag_has_code(get_diags('use foo as ba-r;', MODSRC), EC_ALIAS_HYPHEN), &
			diag_has_code(get_diags('use foo as a b;', MODSRC), EC_ALIAS_SPACE), &
			diag_has_code(get_diags( &
				'use foo as bar::*;', MODSRC), EC_ALIAS_WITH_DOUBLECOLON), &
			diag_has_code(get_diags_file('does_not_exist_xyz_404.syntran'), EC_404), &
			diag_has_code(get_diags('std::PI = 3.0;'), EC_IMMUTABLE_VAR), &
			diag_has_code(get_diags('const N = 10; N = 20;'), EC_CONST_ASSIGN), &
			diag_has_code(get_diags('const N = 10; N += 5;'), EC_CONST_ASSIGN), &
			diag_has_code(get_diags('const A = [1, 2, 3]; A[0] = 5;'), EC_CONST_ASSIGN), &
			! `const` inside a fn body takes the locs path of parse_let_expr()
			diag_has_code(get_diags('fn f() -> i32 { const n = 1; n = 2; return n; } f();'), &
				EC_CONST_ASSIGN), &
			! ...while plain `let` in a fn body must stay assignable
			.not. diag_has_code(get_diags('fn f() -> i32 { let n = 1; n = 2; return n; } f();'), &
				EC_CONST_ASSIGN), &
			! passing const to mutable ref param
			diag_has_code(get_diags('fn f(x: &i32) { x = 0; } const N = 10; f(&N);'), EC_CONST_ASSIGN), &
			! &const param: assigning inside fn body is blocked
			diag_has_code(get_diags('fn f(x: &const i32) { x = 0; }'), EC_CONST_ASSIGN), &
			! positive: const read is fine, no E83
			.not. diag_has_code(get_diags('const N = 10; N + 1;'), EC_CONST_ASSIGN), &
			! positive: passing const to &const param is allowed
			.not. diag_has_code(get_diags('fn f(x: &const i32) {} const N = 10; f(&N);'), EC_CONST_ASSIGN), &
			! positive: &const params accept plain value syntax (literal,
			! temporary, or bare name) -- no E43 required, unlike mutable &
			.not. diag_has_code(get_diags( &
				'fn f(x: &const str) {} f("hi");'), EC_BAD_ARG_VAL), &
			.not. diag_has_code(get_diags( &
				'fn f(x: &const str) {} f("a" + "b");'), EC_BAD_ARG_VAL), &
			.not. diag_has_code(get_diags( &
				'fn f(x: &const str) {} let v = "hi"; f(v);'), EC_BAD_ARG_VAL), &
			! explicit & is still accepted for a &const param
			.not. diag_has_code(get_diags( &
				'fn f(x: &const str) {} let v = "hi"; f(&v);'), EC_BAD_ARG_VAL), &
			! mutable & is unaffected: a value arg still requires E43
			diag_has_code(get_diags( &
				'fn f(x: &str) {} f("hi");'), EC_BAD_ARG_VAL), &

			! std::lu_factor(&A[, &info]) and std::lu_solve(A, ipiv, &b) are the
			! only intrinsics with by-ref params.  They get the same checks as
			! a user fn: const variables (E83), a missing `&` (E43), aliasing
			! (E116), and arg types (E42).  `A` and `ipiv` of lu_solve() are
			! &const, so they accept plain value syntax or an explicit `&`
			diag_has_code(get_diags( &
				'const A = [2.0; 1, 1]; let p = std::lu_factor(&A);'), EC_CONST_ASSIGN), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; const i = 0; let p = std::lu_factor(&A, &i);'), &
				EC_CONST_ASSIGN), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; const b = [1.0]; std::lu_solve(A, [0], &b);'), &
				EC_CONST_ASSIGN), &
			.not. diag_has_code(get_diags( &
				'const A = [2.0; 1, 1]; const p = [0]; let b = [1.0]; std::lu_solve(A, p, &b);'), &
				EC_CONST_ASSIGN), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let p = std::lu_factor(A);'), EC_BAD_ARG_VAL), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let i = 0; let p = std::lu_factor(&A, i);'), EC_BAD_ARG_VAL), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let b = [1.0]; std::lu_solve(A, [0], b);'), EC_BAD_ARG_VAL), &
			.not. diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let b = [1.0]; let p = std::lu_factor(&A); ' &
				//'std::lu_solve(A, p, &b);'), EC_BAD_ARG_VAL), &
			.not. diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let b = [1.0]; let p = std::lu_factor(&A); ' &
				//'std::lu_solve(&A, &p, &b);'), EC_BAD_ARG_REF), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let p = std::lu_factor(&A, &A);'), EC_REF_ALIAS), &
			diag_has_code(get_diags( &
				'let B = [2.0; 1, 1]; std::lu_solve(B, [0], &B);'), EC_REF_ALIAS), &
			diag_has_code(get_diags( &
				'let A = [2.0f; 1, 1]; let b = [1.0]; std::lu_solve(A, [0], &b);'), &
				EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'let A = [2; 1, 1]; let p = std::lu_factor(&A);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let i = 0; let j = 0; ' &
				//'let p = std::lu_factor(&A, &i, &j);'), EC_TOO_MANY_ARGS), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let p = lu_factor(&A);'), EC_STD_ONLY_FN), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let b = [1.0]; lu_solve(A, [0], &b);'), EC_STD_ONLY_FN), &
			! `&` on a bare variable name only, as for a user fn
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; let p = std::lu_factor(&A[0, 0]);'), EC_SUB_REF), &
			! Other intrinsics are still by value only
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; println(size(&A));'), EC_BAD_ARG_REF), &
			diag_has_code(get_diags( &
				'let x = 1.0; println(abs(&x));'), EC_BAD_ARG_REF), &
			diag_has_code(get_diags( &
				'let A = [2.0; 1, 1]; println(std::solve(&A, [1.0]));'), EC_BAD_ARG_REF), &
			! const flag must survive module import
			diag_has_code(get_diags('use const_mod; const_mod::CVAL = 0;', MODSRC), EC_CONST_ASSIGN), &
			! a top-level `return` in an imported module is banned (E86), but
			! a top-level `return` in a main-program script is still legal
			diag_has_code(get_diags_file( &
				'src/tests/test-src/errors/E86-module-return.syntran'), EC_MODULE_RETURN), &
			diag_count_code(get_diags_file( &
				'src/tests/test-src/errors/E86-module-return.syntran'), EC_MODULE_RETURN) == 1, &
			.not. diag_has_code(get_diags('return 1 + 2;'), EC_MODULE_RETURN), &

			! E87: cannot take a function pointer to an intrinsic or to a fn
			! with any &ref param (a fn-pointer signature has no way to
			! express ref-ness, so silently allowing this would drop
			! reference semantics on an indirect call)
			diag_has_code(get_diags('let f = println;'), EC_FN_PTR_UNSUPPORTED), &
			diag_has_code(get_diags( &
				'fn foo(&x: i32): i32 { return x; } let f = foo;'), &
				EC_FN_PTR_UNSUPPORTED), &
			! positive: a plain by-value user fn is pointer-able, no E87
			.not. diag_has_code(get_diags( &
				'fn dbl(n: i32): i32 { return 2 * n; } let f = dbl;'), &
				EC_FN_PTR_UNSUPPORTED), &

			! E88: calling a variable that isn't a fn pointer
			diag_has_code(get_diags('let x = 3; x(1);'), EC_NOT_CALLABLE), &
			! positive: calling through an actual fn pointer is fine, no E88
			.not. diag_has_code(get_diags( &
				'fn dbl(n: i32): i32 { return 2 * n; } let f = dbl; f(1);'), &
				EC_NOT_CALLABLE), &

			! Calling a fn-typed struct member directly, e.g. `args.f(x)`:
			! parse_dot() previously had no fn-typed-member call branch, so
			! this was a syntax error (E20 token cascade).  E88 still fires
			! (once) for a non-fn member, and the usual arg-count/type
			! checks still run against the member's declared signature
			diag_has_code(get_diags('struct S{n:i32} let s=S{n=1}; s.n(1);'), &
				EC_NOT_CALLABLE), &
			diag_count_code(get_diags('struct S{n:i32} let s=S{n=1}; s.n(1);'), &
				EC_NOT_CALLABLE) == 1, &
			diag_has_code(get_diags( &
				'fn dbl(n:i32):i32{return 2*n;} struct S{f:fn(i32):i32} ' // &
				'let s=S{f=dbl}; s.f(1,2);'), &
				EC_BAD_ARG_COUNT), &
			diag_has_code(get_diags( &
				'fn dbl(n:i32):i32{return 2*n;} struct S{f:fn(i32):i32} ' // &
				'let s=S{f=dbl}; s.f(true);'), &
				EC_BAD_ARG_TYPE), &
			! Same, via implicit self inside a method: `n(1)` on a non-fn member
			! is E88 exactly once; `f(1)` on a fn-typed member is not
			diag_count_code(get_diags( &
				'struct S{n:i32, fn go():i32{return n(1);}} return 0;'), &
				EC_NOT_CALLABLE) == 1, &
			.not. diag_has_code(get_diags( &
				'fn dbl(n:i32):i32{return 2*n;} ' // &
				'struct S{f:fn(i32):i32, fn go():i32{return f(1);}} return 0;'), &
				EC_NOT_CALLABLE), &
			! positive: calling through an actual fn-typed member is fine,
			! no E88/E20 cascade
			.not. diag_has_code(get_diags( &
				'fn dbl(n:i32):i32{return 2*n;} struct S{f:fn(i32):i32} ' // &
				'let s=S{f=dbl}; s.f(1);'), &
				EC_NOT_CALLABLE), &
			.not. diag_has_code(get_diags( &
				'fn dbl(n:i32):i32{return 2*n;} struct S{f:fn(i32):i32} ' // &
				'let s=S{f=dbl}; s.f(1);'), &
				EC_UNEXPECTED_TOKEN), &

			! E89: arrays of fn pointers are not supported (eval_array.f90 has
			! no fn_type case in its per-type storage/copy paths; letting this
			! through crashes instead of erroring)
			diag_has_code(get_diags( &
				'fn dbl(n: i32): i32 { return 2 * n; } let a = [dbl, dbl];'), &
				EC_FN_PTR_ARRAY), &
			diag_has_code(get_diags( &
				'fn dbl(n: i32): i32 { return 2 * n; } let a = [dbl; 3];'), &
				EC_FN_PTR_ARRAY), &

			! E124: arrays of files are not supported (array_t has no file
			! storage, so letting this through is an internal error)
			diag_has_code(get_diags( &
				'let f = open("build/E124.txt", "w"); let a = [f, f];'), &
				EC_FILE_ARRAY), &
			diag_has_code(get_diags('let a = [std::OUT; 2];'), EC_FILE_ARRAY), &
			diag_count_code(get_diags_file(P//'E124-file-array.syntran'), &
				EC_FILE_ARRAY) == 1, &

			! E125: a type-name array literal like `[Node; 0]` can only be empty
			diag_has_code(get_diags( &
				'struct N{v:i32,} let a = [N; 3];'), EC_TYPED_ARRAY_SIZE), &
			diag_has_code(get_diags('let n = 2; let a = [str; n];'), &
				EC_TYPED_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [i32; 0, 2];'), EC_TYPED_ARRAY_SIZE), &
			.not. diag_has_code(get_diags('struct N{v:i32,} let a = [N; 0, 0];'), &
				EC_TYPED_ARRAY_SIZE), &
			.not. diag_has_code(get_diags('let bool = 1; let a = [bool; 3];'), &
				EC_TYPED_ARRAY_SIZE), &
			diag_count_code(get_diags_file(P//'E125-typed-array-size.syntran'), &
				EC_TYPED_ARRAY_SIZE) == 1, &

			! E126: a struct that holds itself directly (or through other scalar
			! struct members) has infinite size.  Arrays are fine
			diag_has_code(get_diags('struct N{v:i32, next:N,}'), EC_INFINITE_STRUCT), &
			diag_has_code(get_diags('struct A{b:B,} struct B{a:A,}'), EC_INFINITE_STRUCT), &
			diag_count_code(get_diags('struct A{b:B,} struct B{a:A,}'), &
				EC_INFINITE_STRUCT) == 2, &
			.not. diag_has_code(get_diags('struct N{v:i32, next:[N; :],}'), &
				EC_INFINITE_STRUCT), &
			.not. diag_has_code(get_diags('struct A{b:[B; :],} struct B{a:A,}'), &
				EC_INFINITE_STRUCT), &
			diag_count_code(get_diags_file(P//'E126-infinite-struct.syntran'), &
				EC_INFINITE_STRUCT) == 1, &
			! ... except through an optional member
			.not. diag_has_code(get_diags('struct N{v:i32, next:?N,}'), EC_INFINITE_STRUCT), &
			.not. diag_has_code(get_diags('struct A{b:?B,} struct B{a:?A,}'), &
				EC_INFINITE_STRUCT), &

			! E127: only a scalar struct can be optional
			diag_has_code(get_diags('struct N{v:?i32,}'), EC_BAD_OPTIONAL), &
			diag_has_code(get_diags('struct N{v:i32,} struct M{v:?[N; :],}'), EC_BAD_OPTIONAL), &
			diag_has_code(get_diags('fn f(x: ?fn(i32): i32) {}'), EC_BAD_OPTIONAL), &
			diag_has_code(get_diags('fn f(x: ?str): i32 { return 0; }'), EC_BAD_OPTIONAL), &
			.not. diag_has_code(get_diags('struct N{v:i32, next:?N,}'), EC_BAD_OPTIONAL), &
			.not. diag_has_code(get_diags('struct N{v:i32,} fn f(x: ?N): ?N { return x; }'), &
				EC_BAD_OPTIONAL), &
			diag_count_code(get_diags_file(P//'E127-bad-optional.syntran'), &
				EC_BAD_OPTIONAL) == 1, &

			! E128: no arrays of optionals
			diag_has_code(get_diags('let a = [null, null];'), EC_NULL_ARRAY), &
			diag_has_code(get_diags('let a = [null];'), EC_NULL_ARRAY), &
			diag_count_code(get_diags_file(P//'E128-null-array.syntran'), &
				EC_NULL_ARRAY) == 1, &

			! E129: a variable can't be declared from a bare `null`
			diag_has_code(get_diags('let x = null;'), EC_UNTYPED_NULL), &
			diag_has_code(get_diags('const x = null;'), EC_UNTYPED_NULL), &
			diag_count_code(get_diags_file(P//'E129-untyped-null.syntran'), &
				EC_UNTYPED_NULL) == 1, &

			! E131: std::move() of something that isn't a variable
			diag_has_code(get_diags('let a = [1, 2]; let b = std::move(a[0:1]);'), &
				EC_MOVE_NOT_VAR), &
			diag_has_code(get_diags('let b = std::move([1, 2]);'), EC_MOVE_NOT_VAR), &
			diag_count_code(get_diags_file(P//'E131-move-not-variable.syntran'), &
				EC_MOVE_NOT_VAR) == 1, &
			! ... a scalar is the wrong type, and a const can't be moved out of
			diag_has_code(get_diags('let x = 1; let y = std::move(x);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('const a = [1, 2]; let b = std::move(a);'), EC_CONST_ASSIGN), &
			! ... but a plain variable or member is fine
			.not. diag_has_code(get_diags('let a = [1, 2]; let b = std::move(a);'), &
				EC_MOVE_NOT_VAR), &
			.not. diag_has_code(get_diags('struct S{v:[i32; :],} let s = S{v=[1]}; ' &
				//'let b = std::move(s.v);'), EC_MOVE_NOT_VAR), &

			! E132: break or continue in a fn, outside of a loop
			diag_count_code(get_diags_file(P//'E132-break-outside-loop.syntran'), &
				EC_BREAK_OUTSIDE_LOOP) == 1, &
			diag_has_code(get_diags('fn f() { continue; }'), EC_BREAK_OUTSIDE_LOOP), &

			! E133, E134: an `if` used as a value
			diag_count_code(get_diags_file(P//'E133-if-expr-no-else.syntran'), &
				EC_IF_EXPR_NO_ELSE) == 1, &
			diag_count_code(get_diags_file(P//'E134-if-expr-types.syntran'), &
				EC_IF_EXPR_TYPES) == 1, &
			diag_has_code(get_diags('let a = if true {1} else if true {2};'), EC_IF_EXPR_NO_ELSE), &
			diag_has_code(get_diags('let a = if true {println()} else {println()};'), &
				EC_IF_EXPR_TYPES), &
			diag_has_code(get_diags('let a = if true {[1]} else {[1.0]};'), EC_IF_EXPR_TYPES), &
			diag_has_code(get_diags('let a = if 1 {1} else {2};'), EC_NON_BOOL_CONDITION), &
			! ... the braces are required, and a `let` in a branch is scoped to it
			diag_has_code(get_diags('let a = if true 1 else 2;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let a = if true {let z = 1} else {2}; z;'), &
				EC_UNDECLARE_VAR), &

			! E135: std::name_of() of something that isn't a name
			diag_count_code(get_diags_file(P//'E135-name-of-not-name.syntran'), &
				EC_NAME_OF_NOT_NAME) == 1, &
			diag_has_code(get_diags('std::name_of(1 + 2);'), EC_NAME_OF_NOT_NAME), &
			diag_has_code(get_diags('fn f(): i32 {return 1;} std::name_of(f());'), &
				EC_NAME_OF_NOT_NAME), &
			diag_has_code(get_diags('let s = "ab"; std::name_of(s[0]);'), &
				EC_NAME_OF_NOT_NAME), &
			diag_has_code(get_diags('struct S {n: i32, fn f(): i32 {return n;}}' &
				//'let s = S{n = 1}; std::name_of(s.f());'), EC_NAME_OF_NOT_NAME), &
			! ... and the name has to exist
			diag_has_code(get_diags('std::name_of(nope);'), EC_UNDECLARE_VAR), &
			diag_has_code(get_diags('std::name_of(a::b);'), EC_UNDECLARE_VAR), &

			! E136: a `let` in the arg of std::type_of(), which is never evaluated, as
			! an arg or as a receiver
			diag_count_code(get_diags_file(P//'E136-type-of-let.syntran'), &
				EC_TYPE_OF_LET) == 1, &
			diag_has_code(get_diags('std::type_of((let y = 5));'), EC_TYPE_OF_LET), &
			diag_has_code(get_diags('let t = (let s = "a").type_of();'), EC_TYPE_OF_LET), &
			.not. diag_has_code(get_diags('let x = 1; std::type_of(x + 1);'), EC_TYPE_OF_LET), &

			! E130: no valid program is known that the native backend can't compile any
			! more, so there is no example of it (a `for` over a scalar is reported,
			! but the interpreter crashes on it).  std::caller() used to be one
			.not. native_available .or. &
				native_ndiags('let c = std::caller();') == 0, &
			! ... but a program it supports has no diagnostics
			.not. native_available .or. &
				native_ndiags('let x = 1 + 2; println(x);') == 0, &
			! ... but an optional that holds null is a struct variable
			.not. diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} let n = N{v = 1, next = null}; ' &
				//'let k = n.next; k = null; println(k == null);'), EC_UNTYPED_NULL), &

			! null is only for optionals
			diag_has_code(get_diags('struct N{v:i32,} let n = N{v = 1}; n = null;'), &
				EC_BINARY_TYPES), &
			diag_has_code(get_diags('struct N{v:i32,} fn f(n: N) {} f(null);'), EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags('struct N{v:i32,} fn f(): N { return null; }'), &
				EC_BAD_RET_TYPE), &
			diag_has_code(get_diags('struct N{v:i32,} struct M{n:N,} let m = M{n = null};'), &
				EC_BAD_MEMBER_TYPE), &
			diag_has_code(get_diags('let x = null + 1;'), EC_BINARY_TYPES), &
			! ... and comparing to it isn't ordinary struct equality
			diag_has_code(get_diags('struct N{v:i32,} let n = N{v = 1}; println(n == n);'), &
				EC_BINARY_TYPES), &
			diag_has_code(get_diags('let x = null < null;'), EC_BINARY_TYPES), &
			.not. diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} let n = N{v = 1, next = null}; ' &
				//'println(n == null, null == n, n.next != null, null == null);'), &
				EC_BINARY_TYPES), &
			.not. diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} fn f(n: ?N): ?N { return null; } ' &
				//'let n = f(null); println(n);'), EC_BAD_ARG_TYPE), &

			! E90 (retired): fn-pointer-typed struct members used to be
			! rejected here (musl/gfortran segfault in the member dict's
			! deep-copy/destroy path on struct redeclaration -- every struct
			! is redeclared on the parser's 2nd pass). var_dict_destroy()
			! (types_copy.f90) now explicitly tears down each slot's %val
			! before that path is reached, so this is a positive control
			! pinning the lift instead
			.not. diag_has_code(get_diags( &
				'fn dbl(n: i32): i32 { return 2 * n; } ' // &
				'struct S { f: fn(i32): i32 }'), &
				EC_FN_PTR_STRUCT_MEMBER), &

			! E87: a struct method (dot form, no argument list) still cannot
			! be taken as a fn pointer -- this used to fall through to a
			! confusing E20 token cascade ("unexpected token ';', expected
			! '('") instead of the honest E87
			diag_has_code(get_diags( &
				'struct C{n:i32, const fn get():i32{return n;}} ' // &
				'let c=C{n=5}; let f=c.get;'), &
				EC_FN_PTR_UNSUPPORTED), &
			.not. diag_has_code(get_diags( &
				'struct C{n:i32, const fn get():i32{return n;}} ' // &
				'let c=C{n=5}; let f=c.get;'), &
				EC_UNEXPECTED_TOKEN), &
			! E87: a bare sibling-method name used as a value inside a method
			! body -- this used to fall through to a bogus E28 "undeclared
			! variable" (with an unrelated `did you mean std::OUT?` suggestion)
			diag_has_code(get_diags( &
				'struct C{n:i32, const fn get():i32{return n;}, ' // &
				'const fn other():i32{let f=get; return f();}}'), &
				EC_FN_PTR_UNSUPPORTED), &
			.not. diag_has_code(get_diags( &
				'struct C{n:i32, const fn get():i32{return n;}, ' // &
				'const fn other():i32{let f=get; return f();}}'), &
				EC_UNDECLARE_VAR), &

			! Fn-pointer assignment/equality must match the full signature,
			! not just fn_type == fn_type (c.f. math.f90's new fn_type arm in
			! assign_value_t, and bool.f90's new fn_type arm in
			! is_eq_value_t): a mismatched RHS would desync OP_CALL_PTR's
			! parse-time-frozen arg count
			diag_has_code(get_diags( &
				'fn a(n:i32):i32{return n;} fn b(x:i32,y:i32):i32{return x+y;} ' // &
				'let f=a; f=b;'), &
				EC_BINARY_TYPES), &
			.not. diag_has_code(get_diags( &
				'fn a(n:i32):i32{return n;} fn b(n:i32):i32{return 2*n;} ' // &
				'let f=a; f=b;'), &
				EC_BINARY_TYPES), &
			diag_has_code(get_diags( &
				'fn a(n:i32):i32{return n;} fn b(x:i32,y:i32):i32{return x+y;} ' // &
				'let f=a; let h=b; println(f==h);'), &
				EC_BINARY_TYPES), &
			.not. diag_has_code(get_diags( &
				'fn a(n:i32):i32{return n;} fn b(n:i32):i32{return 2*n;} ' // &
				'let f=a; let h=b; println(f==h);'), &
				EC_BINARY_TYPES), &

			! E91: a void (no return value) fn call cannot be passed as an
			! argument to another function call, even to a variadic any_type
			! param like println()/str() (previously this slipped through
			! types_match()'s any_type shortcut and printed "<invalid_value>"
			! at runtime instead of erroring at parse time)
			diag_has_code(get_diags( &
				'fn f() { let x = 1; } println(f());'), &
				EC_VOID_ARG), &
			diag_count_code(get_diags( &
				'fn f() { let x = 1; } println(f());'), &
				EC_VOID_ARG) == 1, &
			! also applies to a typed (non-any_type) param
			diag_has_code(get_diags( &
				'fn g(x: i32): i32 { return x; } fn f() { let y = 1; } g(f());'), &
				EC_VOID_ARG), &

			! E92: an enum was declared twice
			diag_has_code(get_diags( &
				'enum Dir{North,South} enum Dir{East,West}'), &
				EC_REDECLARE_ENUM), &
			diag_count_code(get_diags( &
				'enum Dir{North,South} enum Dir{East,West}'), &
				EC_REDECLARE_ENUM) == 1, &

			! E93: a variant was declared twice in the same enum
			diag_has_code(get_diags( &
				'enum Dir{North,North}'), &
				EC_REDECLARE_VARIANT), &
			diag_count_code(get_diags( &
				'enum Dir{North,North}'), &
				EC_REDECLARE_VARIANT) == 1, &

			! E94: a dot expression referenced a variant that doesn't exist
			diag_has_code(get_diags( &
				'enum Dir{North,South} let d = Dir.Nrth;'), &
				EC_UNKNOWN_VARIANT), &
			diag_count_code(get_diags( &
				'enum Dir{North,South} let d = Dir.Nrth;'), &
				EC_UNKNOWN_VARIANT) == 1, &
			! positive: a valid variant is unaffected
			.not. diag_has_code(get_diags( &
				'enum Dir{North,South} let d = Dir.North;'), &
				EC_UNKNOWN_VARIANT), &

			! E95: duplicate enum values are a hard error unless both
			! variants sharing the value are pinned explicitly (an
			! intentional alias) -- any collision involving an
			! auto-incremented value is always accidental
			diag_has_code(get_diags( &
				'enum Card{Jack=10,Queen,King=10,Ace}'), &
				EC_DUPLICATE_ENUM_VALUE), &
			diag_count_code(get_diags( &
				'enum Card{Jack=10,Queen,King=10,Ace}'), &
				EC_DUPLICATE_ENUM_VALUE) == 1, &
			! positive: two variants both pinned explicitly to the same
			! value is an intentional alias, not an error
			.not. diag_has_code(get_diags( &
				'enum Card{Jack=10,King=10}'), &
				EC_DUPLICATE_ENUM_VALUE), &

			! E96: reverse cast EnumName(ordinal) with a constant literal
			! ordinal that doesn't match any variant
			diag_has_code(get_diags( &
				'enum Dir{North,South} Dir(99);'), &
				EC_ENUM_CAST_RANGE), &
			diag_count_code(get_diags( &
				'enum Dir{North,South} Dir(99);'), &
				EC_ENUM_CAST_RANGE) == 1, &
			! positive: a valid ordinal is unaffected
			.not. diag_has_code(get_diags( &
				'enum Dir{North,South} Dir(1);'), &
				EC_ENUM_CAST_RANGE), &

			! E97: a bare enum type name (an array of all its variants)
			! cannot be subscripted
			diag_has_code(get_diags( &
				'enum Dir{North,South} Dir[0];'), &
				EC_ENUM_INDEX), &
			diag_count_code(get_diags( &
				'enum Dir{North,South} Dir[0];'), &
				EC_ENUM_INDEX) == 1, &
			! positive: subscripting a real array (not a bare enum name) is
			! unaffected
			.not. diag_has_code(get_diags( &
				'let a = [1,2,3]; a[0];'), &
				EC_ENUM_INDEX), &

			! E98: a variable name clashes with an already-declared enum or
			! struct type name.  Checked in both source orders, and at every
			! variable-binding site (let/const/for-iterator/fn-param), plus
			! both type kinds (enum/struct)
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let Suit = 5;'), &
				EC_VAR_TYPE_CLASH), &
			diag_count_code(get_diags( &
				'enum Suit{Hearts,Clubs} let Suit = 5;'), &
				EC_VAR_TYPE_CLASH) == 1, &
			diag_has_code(get_diags( &
				'let Suit = 5; enum Suit{Hearts,Clubs}'), &
				EC_VAR_TYPE_CLASH), &
			diag_count_code(get_diags( &
				'let Suit = 5; enum Suit{Hearts,Clubs}'), &
				EC_VAR_TYPE_CLASH) == 1, &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} const Suit = 5;'), &
				EC_VAR_TYPE_CLASH), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} for Suit in [0,1] {}'), &
				EC_VAR_TYPE_CLASH), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} '// &
				'fn f(Suit: i32): i32 {return Suit;}'), &
				EC_VAR_TYPE_CLASH), &
			diag_has_code(get_diags( &
				'struct S{x:i32} let S = 5;'), &
				EC_VAR_TYPE_CLASH), &
			diag_count_code(get_diags( &
				'struct S{x:i32} let S = 5;'), &
				EC_VAR_TYPE_CLASH) == 1, &
			! positive: a primitive type name is unaffected (existing
			! behavior, unrelated to enum/struct clashes)
			.not. diag_has_code(get_diags('let i32 = 5;'), &
				EC_VAR_TYPE_CLASH), &
			! positive: a variable with an unrelated name is unaffected
			.not. diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let s = 5;'), &
				EC_VAR_TYPE_CLASH), &

			! E99: a bare enum type name is a special form, not a value.  It
			! cannot be bound, assigned, returned, or passed to a user fn or
			! non-allowlisted intrinsic -- checked at each such site
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let x = Suit;'), &
				EC_ENUM_NAME_VALUE), &
			diag_count_code(get_diags( &
				'enum Suit{Hearts,Clubs} let x = Suit;'), &
				EC_ENUM_NAME_VALUE) == 1, &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let x = [0]; x = Suit;'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs}' &
				//'fn f(): [Suit;:] { return Suit; } f();'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs}' &
				//'fn g(h: [Suit;:]): i32 { return 0; } g(Suit);'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let y = [Suit, Suit];'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs}' &
				//'struct P{s: [Suit;:],} let p = P{s = Suit};'), &
				EC_ENUM_NAME_VALUE), &
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} let r = std::reshape(Suit, [2]);'), &
				EC_ENUM_NAME_VALUE), &
			! struct methods are never intrinsics: an enum name arg is always
			! rejected, even though the method name happens to shadow an
			! allowlisted intrinsic like str()
			diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs}' &
				//'struct P{n: i32, fn str(h: [Suit;:]): i32 {return 0;}}' &
				//'let p = P{n = 1}; p.str(Suit);'), &
				EC_ENUM_NAME_VALUE), &
			! positive: the allowlisted forms are unaffected
			.not. diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs}' &
				//'for s in Suit { println(s); }'), &
				EC_ENUM_NAME_VALUE), &
			.not. diag_has_code(get_diags( &
				'enum Suit{Hearts,Clubs} size(Suit); str(Suit); println(Suit);'), &
				EC_ENUM_NAME_VALUE), &

			! file handle member access: bad member name / read-only enforcement
			diag_has_code(get_diags( &
				'let f = std::try_open("no/such/xyz","r"); f.bogus;'), &
				EC_BAD_FILE_MEMBER), &
			diag_count_code(get_diags( &
				'let f = std::try_open("no/such/xyz","r"); f.bogus;'), &
				EC_BAD_FILE_MEMBER) == 1, &
			diag_has_code(get_diags( &
				'let f = std::try_open("no/such/xyz","r"); f.eof = true;'), &
				EC_READONLY_FILE_MEMBER), &
			diag_count_code(get_diags( &
				'let f = std::try_open("no/such/xyz","r"); f.eof = true;'), &
				EC_READONLY_FILE_MEMBER) == 1, &
			! std:: immutability wins over the file read-only check -- exactly
			! one diagnostic
			diag_has_code(get_diags('std::IN.eof = true;'), EC_IMMUTABLE_VAR), &
			diag_count_code(get_diags('std::IN.eof = true;'), &
				EC_READONLY_FILE_MEMBER) == 0, &

			! rank-2+ explicit array literal: a literal-constant size
			! mismatch is caught here at parse time (E102) instead of
			! waiting for the runtime check (R21)
			diag_has_code(get_diags('let m = [1,2,3,4,5; 3,2];'), &
				EC_EXPL_ARRAY_SIZE), &
			diag_count_code(get_diags('let m = [1,2,3,4,5; 3,2];'), &
				EC_EXPL_ARRAY_SIZE) == 1, &
			! positive: a non-literal (runtime-valued) size does not trip
			! E102 -- it's still caught, but only at runtime as R21 (see
			! unit_test_runtime_errors below)
			.not. diag_has_code(get_diags('let n = 3; let m = [1,2,3,4,5; n,2];'), &
				EC_EXPL_ARRAY_SIZE), &
			! same literal-size check for a `for` loop iterating the array
			! literal directly, instead of binding it with `let` first
			diag_has_code(get_diags('for i in [1,2,3,4,5; 3,2] {}'), &
				EC_EXPL_ARRAY_SIZE), &
			diag_count_code(get_diags('for i in [1,2,3,4,5; 3,2] {}'), &
				EC_EXPL_ARRAY_SIZE) == 1, &

				! a non-integer array-literal dimension size (E103) is
				! distinct from a non-integer range length (E54)
				diag_count_code(get_diags('let a = [0; 2, 2.5];'), &
					EC_NON_INT_SIZE) == 1, &
				! non-numeric range bounds (E56) shouldn't also cascade into
				! a redundant "not an integer" (E58) diagnostic
				diag_count_code(get_diags('let a = ["a": "b"];'), &
					EC_NON_INT_RANGE) == 0, &

				! variadic arg type checking (c.f. EC_TOO_FEW_ARGS/
				! EC_TOO_MANY_ARGS spot checks above, which only cover count):
				! min()'s trailing args are checked against its own numeric
				! variadic_type, unlike e.g. writeln()'s any_type
				diag_has_code(get_diags('let a = min(1, 2, "a");'), &
					EC_BAD_ARG_TYPE), &

				! `&` reference not allowed outside of a fn parameter: return
				! type, struct member type, and fn-pointer param/return type
				! all funnel through the same check in parse_type()
				diag_has_code(get_diags( &
					'fn f(x: i32): &i32 { return x; }'), EC_REF_TYPE), &
				diag_count_code(get_diags( &
					'fn f(x: i32): &i32 { return x; }'), EC_REF_TYPE) == 1, &
				diag_has_code(get_diags('struct P{x: &i32}'), EC_REF_TYPE), &
				diag_count_code(get_diags('struct P{x: &i32}'), &
					EC_REF_TYPE) == 1, &
				diag_has_code(get_diags( &
					'fn caller(cb: fn(): &i32): i32 { return 0; }'), &
					EC_REF_TYPE), &

				! E106: a fn declaration missing its leading `fn` keyword.  The
				! detector is unambiguous (no named-argument syntax exists in
				! syntran, so a top-level `:` inside/after the parens can only be a
				! fn declaration), and recovers by parsing the rest as a normal fn
				! decl -- so exactly one E106 fires, with no E20/E28 cascade and no
				! E29 at any call site below it
				diag_has_code(get_diags( &
					'add(a: i32, b: i32): i32 { return a+b; } println(add(1, 2));'), &
					EC_MISSING_FN_KW), &
				diag_count_code(get_diags( &
					'add(a: i32, b: i32): i32 { return a+b; } println(add(1, 2));'), &
					EC_MISSING_FN_KW) == 1, &
				diag_has_code(get_diags('greet(n: str) { println(n); }'), &
					EC_MISSING_FN_KW), &
				diag_has_code(get_diags('main(): i32 { return 0; }'), &
					EC_MISSING_FN_KW), &
				diag_has_code(get_diags( &
					'struct P{x: i32, sum(): i32 {return x;}}'), &
					EC_MISSING_FN_KW), &

				! E107: switch-statement subject type can't be matched by equality
				diag_has_code(get_diags( &
					'struct P{x: i32} let p = P{x=1}; switch p { case 1 {} }'), &
					EC_BAD_SWITCH_TYPE), &
				diag_count_code(get_diags( &
					'struct P{x: i32} let p = P{x=1}; switch p { case 1 {} }'), &
					EC_BAD_SWITCH_TYPE) == 1, &
				! No cascading E108 once E107 fires (subject treated as
				! unknown_type for the rest of the switch)
				diag_count_code(get_diags( &
					'struct P{x: i32} let p = P{x=1}; switch p { case 1 {} }'), &
					EC_BAD_CASE_TYPE) == 0, &
				! An array subject is legal (whole-array equality), but only if
				! its element type supports equality
				diag_count_code(get_diags( &
					'struct P{x: i32} let p = P{x=1}; let a = [p, p]; ' &
					//'switch a { default {} }'), &
					EC_BAD_SWITCH_TYPE) == 1, &
				diag_count_code(get_diags( &
					'let a = [1,2,3]; switch a { case [1,2,3] {} default {} }'), &
					EC_BAD_SWITCH_TYPE) == 0, &

				! E108: case value type can't be compared to the switch subject
				diag_has_code(get_diags( &
					'let x = 5; switch x { case "foo" {} }'), &
					EC_BAD_CASE_TYPE), &
				diag_count_code(get_diags( &
					'let x = 5; switch x { case "foo" {} }'), &
					EC_BAD_CASE_TYPE) == 1, &
				! Whole-array equality is all-or-nothing: an array subject needs
				! array case values and vice versa, and element types must match
				diag_count_code(get_diags( &
					'let a = [1,2,3]; switch a { case 1 {} }'), &
					EC_BAD_CASE_TYPE) == 1, &
				diag_count_code(get_diags( &
					'let x = 5; switch x { case [1,2] {} }'), &
					EC_BAD_CASE_TYPE) == 1, &
				diag_count_code(get_diags( &
					'let a = [1,2,3]; switch a { case ["x"] {} }'), &
					EC_BAD_CASE_TYPE) == 1, &
				! Arrays of different enums
				diag_count_code(get_diags( &
					'enum A {X} enum B {Y} switch [A.X] { case [B.Y] {} }'), &
					EC_BAD_CASE_TYPE) == 1, &
				! Rank mismatch reuses E49, same as `subj == val`
				diag_has_code(get_diags( &
					'let a = [1,2,3]; switch a { case [1,2,3,4; 2,2] {} }'), &
					EC_BINARY_RANKS), &

				! E109: more than one `default` arm
				diag_has_code(get_diags( &
					'let x = 5; switch x { default {} default {} }'), &
					EC_DUP_DEFAULT), &
				diag_count_code(get_diags( &
					'let x = 5; switch x { default {} default {} }'), &
					EC_DUP_DEFAULT) == 1, &

				! E110: case-range bound type can't be ordered against the
				! switch subject
				diag_has_code(get_diags( &
					'let x = 5; switch x { case 1:"z" {} }'), &
					EC_BAD_CASE_RANGE_TYPE), &
				diag_count_code(get_diags( &
					'let x = 5; switch x { case 1:"z" {} }'), &
					EC_BAD_CASE_RANGE_TYPE) == 1, &
				! No cascading E110 once E107 fires (subject treated as
				! unknown_type for the rest of the switch)
				diag_count_code(get_diags( &
					'struct P{x: i32} let p = P{x=1}; switch p { case 1:2 {} }'), &
					EC_BAD_CASE_RANGE_TYPE) == 0, &
				! An array subject can't take a range either (`<` on arrays is
				! elementwise), reported once for the range, not once per bound
				diag_count_code(get_diags( &
					'let a = [1,2,3]; switch a { case 1:2 {} }'), &
					EC_BAD_CASE_RANGE_TYPE) == 1, &

				! `when` guard must be bool, reusing E52 (non-bool condition)
				! rather than a dedicated code
				diag_has_code(get_diags( &
					'switch 1 { case 1 when 7 {} }'), &
					EC_NON_BOOL_CONDITION), &

				! No stray E20/E28 cascade once E106 recovers
				diag_count_code(get_diags( &
					'add(a: i32): i32 { return a; } println(add(1));'), &
					EC_UNEXPECTED_TOKEN) == 0, &
				diag_count_code(get_diags( &
					'add(a: i32): i32 { return a; } println(add(1));'), &
					EC_UNDECLARE_VAR) == 0, &

				! Valid code must not trip the detector: a `:` inside a `[...]`
				! slice passed as a call argument, and an ordinary fn decl
				diag_count_code(get_diags( &
					'let v = [10,20,30,40]; println(v[1: 3]);'), &
					EC_MISSING_FN_KW) == 0, &
				diag_count_code(get_diags( &
					'fn add(a: i32): i32 { return a; } println(add(1));'), &
					EC_MISSING_FN_KW) == 0, &

				diag_count_code(get_diags( &
					'fn caller(cb: fn(): &i32): i32 { return 0; }'), &
					EC_REF_TYPE) == 1, &

				! E111: compound substring assignment is banned -- only plain
				! `=` is allowed on a char subscript or substring, since a
				! fixed-width character slice can't grow or shrink the way
				! a compound op like `+=` would require.  Covers a scalar
				! str's substring slice, its single-char scalar subscript
				! (a different VM opcode, OP_STORE_IDX, but the same parser
				! check), and a string array's char subscript (scalar or
				! sliced) too
				diag_count_code(get_diags( &
					'let s = "hello"; s[1:3] += "XY";'), &
					EC_COMPOUND_SUBSTR) == 1, &
				diag_has_code(get_diags( &
					'let s = "hello"; s[1] += "X";'), &
					EC_COMPOUND_SUBSTR), &
				diag_has_code(get_diags( &
					'let v = ["hello","world"]; v[0, 1:3] += "XY";'), &
					EC_COMPOUND_SUBSTR), &
				diag_has_code(get_diags( &
					'let v = ["hello","world"]; v[0, 1] += "X";'), &
					EC_COMPOUND_SUBSTR), &
				! Must stay legal: whole-string `+=` (no char subscript)
				diag_count_code(get_diags('let s = "ab"; s += "!";'), &
					EC_COMPOUND_SUBSTR) == 0, &
				diag_count_code(get_diags( &
					'let v = ["ab","cd"]; v += "!";'), &
					EC_COMPOUND_SUBSTR) == 0, &
				diag_count_code(get_diags( &
					'let v = ["ab","cd"]; v[0] += "!";'), &
					EC_COMPOUND_SUBSTR) == 0, &
				diag_count_code(get_diags( &
					'let v = ["ab","cd"]; v[0:2] += "!";'), &
					EC_COMPOUND_SUBSTR) == 0, &

				! E87/E112: a fn name used without a call, e.g. `len s`, is almost
				! always a call that is missing its parens.  It must be reported once
				! (no E20 "expected `;`" or E9 cascade from the operand that follows),
				! and the help text must suggest the call form
				diag_count_code(get_diags( &
					'let s = "abc"; let n = len s;'), &
					EC_FN_PTR_UNSUPPORTED) == 1, &
				.not. diag_has_code(get_diags( &
					'let s = "abc"; let n = len s;'), &
					EC_UNEXPECTED_TOKEN), &
				.not. diag_has_code(get_diags( &
					'let s = "abc"; let n = len s;'), &
					EC_BAD_EXPR), &
				diag_has_text(get_diags( &
					'let s = "abc"; let n = len s;'), &
					'write `'), &
				diag_count_code(get_diags('let n = size [1, 2];'), &
					EC_FN_PTR_UNSUPPORTED) == 1, &
				.not. diag_has_code(get_diags('let n = size [1, 2];'), &
					EC_UNEXPECTED_TOKEN), &
				! User fns: bare statement (also an error in the REPL, where it used
				! to silently do nothing) and juxtaposed operand
				diag_count_code(get_diags( &
					'fn hi() { println("hi"); } hi;'), &
					EC_FN_MISSING_PARENS) == 1, &
				diag_count_code(get_diags( &
					'fn dbl(n: i32): i32 { return 2 * n; } let n = dbl 3;'), &
					EC_FN_MISSING_PARENS) == 1, &
				.not. diag_has_code(get_diags( &
					'fn dbl(n: i32): i32 { return 2 * n; } let n = dbl 3;'), &
					EC_UNEXPECTED_TOKEN), &
				diag_has_code(get_diags_file( &
					'src/tests/test-src/errors/E112-fn-missing-parens.syntran'), &
					EC_FN_MISSING_PARENS), &
				diag_count_code(get_diags_file( &
					'src/tests/test-src/errors/E112-fn-missing-parens.syntran'), &
					EC_FN_MISSING_PARENS) == 1, &
				! ... and not the misleading "only allowed in the REPL" E9
				.not. diag_has_code(get_diags_file( &
					'src/tests/test-src/errors/E112-fn-missing-parens.syntran'), &
					EC_BAD_EXPR), &
				! Must stay legal: a bare fn ref as a value is a fn pointer
				.not. diag_has_code(get_diags( &
					'fn dbl(n: i32): i32 { return 2 * n; } let f = dbl; let y = f(1);'), &
					EC_FN_MISSING_PARENS), &
				.not. diag_has_code(get_diags( &
					'fn dbl(n: i32): i32 { return 2 * n; } ' // &
					'fn apply(f: fn(i32): i32, x: i32): i32 { return f(x); } ' // &
					'let y = apply(dbl, 3);'), &
					EC_FN_MISSING_PARENS), &

				! E113/E114: malformed `let`/`const` declarations get one
				! targeted diagnostic instead of a cascade of E20/E28 from
				! re-parsing the leftover tokens as new statements
				diag_count_code(get_diags('let foobar 4;'), &
					EC_MISSING_LET_EQUALS) == 1, &
				diag_count_code(get_diags('let foobar 4;'), &
					EC_UNEXPECTED_TOKEN) == 0, &
				diag_count_code(get_diags('let foobar 4;'), &
					EC_UNDECLARE_VAR) == 0, &
				diag_count_code(get_diags('let x;'), &
					EC_MISSING_LET_EQUALS) == 1, &
				diag_count_code(get_diags('let 5 = 3;'), &
					EC_MISSING_LET_NAME) == 1, &
				diag_count_code(get_diags('let 5 = 3;'), &
					EC_UNEXPECTED_TOKEN) == 0, &
				diag_count_code(get_diags('let = 3;'), &
					EC_MISSING_LET_NAME) == 1, &
				diag_count_code(get_diags('const y 2;'), &
					EC_MISSING_LET_EQUALS) == 1, &
				diag_count_code(get_diags('let x == 3;'), &
					EC_MISSING_LET_EQUALS) == 1, &
				diag_count_code(get_diags('let x: i32 = 3;'), &
					EC_MISSING_LET_EQUALS) == 1, &
				diag_has_text(get_diags('let x: i32 = 3;'), &
					'types are inferred'), &
				! A declared-but-malformed variable doesn't cascade an E28
				! when it's used afterward
				.not. diag_has_code(get_diags( &
					'let x 4; let y = x + 1;'), &
					EC_UNDECLARE_VAR), &

				! E116: a mutable `&` ref can't alias another ref to the same
				! variable, but `&const` refs can alias each other, and a
				! mutable ref can be given the same variable by value
				diag_count_code(get_diags( &
					'fn f(a: &i32, b: &i32) { a = b; } let h = 1; f(&h, &h);'), &
					EC_REF_ALIAS) == 1, &
				diag_count_code(get_diags( &
					'fn f(a: &i32, b: &const i32) { a = b; } let h = 1; f(&h, h);'), &
					EC_REF_ALIAS) == 1, &
				diag_count_code(get_diags( &
					'fn f(a: &const i32, b: &i32) { b = a; } let h = 1; f(h, &h);'), &
					EC_REF_ALIAS) == 1, &
				diag_count_code(get_diags( &
					'struct S{x: i32, fn add(o: &const S) { x += o.x; }} ' &
					//'let s = S{x=1}; s.add(s);'), &
					EC_REF_ALIAS) == 1, &
				diag_count_code(get_diags( &
					'struct S{x: i32, fn add(o: &const [S;:]) { x += o[0].x; }} ' &
					//'let a = [S{x=1}]; a[0].add(a);'), &
					EC_REF_ALIAS) == 1, &
				.not. diag_has_code(get_diags( &
					'fn f(a: &const i32, b: &const i32): i32 { return a + b; } ' &
					//'let h = 1; let y = f(h, h);'), &
					EC_REF_ALIAS), &
				.not. diag_has_code(get_diags( &
					'fn f(a: &i32, b: i32) { a = b; } let h = 1; f(&h, h);'), &
					EC_REF_ALIAS), &
				.not. diag_has_code(get_diags( &
					'fn f(a: &i32, b: &i32) { a = b; } let h = 1; let k = 2; f(&h, &k);'), &
					EC_REF_ALIAS), &

				! E117: the format string of format() has to be a literal
				diag_count_code(get_diags_file(P//'E117-format-not-literal.syntran'), &
					EC_FORMAT_NOT_LITERAL) == 1, &
				diag_has_code(get_diags('let f = "{}"; println(std::format(f, 1));'), &
					EC_FORMAT_NOT_LITERAL), &
				diag_has_code(get_diags('println(std::format("{" + "}", 1));'), &
					EC_FORMAT_NOT_LITERAL), &
				.not. diag_has_code(get_diags('println(std::format("{}", 1));'), &
					EC_FORMAT_NOT_LITERAL), &

				! E118: a bad format string or spec
				diag_count_code(get_diags_file(P//'E118-bad-format.syntran'), &
					EC_BAD_FORMAT) == 1, &
				diag_has_code(get_diags('println(std::format("{", 1));'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('println(std::format("}", 1));'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('println(std::format("{0}", 1));'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('println(std::format("{x}", 1));'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('println(std::format("{:5q}", 1));'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('println(std::format("{:.}", 1.0));'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('println(std::format("{:5 }", 1));'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('println(std::format("{:12345678}", 1));'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('println(std::format("{:.1234}", 1.0));'), EC_BAD_FORMAT), &
				.not. diag_has_code(get_diags('println(std::format("{{}}"));'), EC_BAD_FORMAT), &
				.not. diag_has_code(get_diags('println(std::format("{{{}}}", 1));'), EC_BAD_FORMAT), &
				.not. diag_has_code(get_diags('println(std::format("{:*^+#012.3e}", 1.0));'), &
					EC_BAD_FORMAT), &

				! E119: the spec has to fit the type of its value
				diag_count_code(get_diags_file(P//'E119-format-type.syntran'), &
					EC_FORMAT_TYPE) == 1, &
				diag_has_code(get_diags('println(std::format("{:x}", 1.5));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{:e}", 1));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{:.2}", 1));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{:#}", 1));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{:#}", 1.5));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{:+}", "s"));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{:05}", "s"));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{:x}", true));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{:.1}", true));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('println(std::format("{}", std::IN));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags( &
					'enum E { A, B } println(std::format("{}", [E.A, E.B]));'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags( &
					'struct S { x: i32 } println(std::format("{}", [S{x = 1}]));'), EC_FORMAT_TYPE), &
				.not. diag_has_code(get_diags('println(std::format("{:x} {:b}", 1, 2''i64));'), &
					EC_FORMAT_TYPE), &
				.not. diag_has_code(get_diags('println(std::format("{:e} {:.2E}", 1.0, 2.0f));'), &
					EC_FORMAT_TYPE), &
				.not. diag_has_code(get_diags('println(std::format("{:.2}", "str"));'), &
					EC_FORMAT_TYPE), &
				.not. diag_has_code(get_diags('println(std::format("{:>5}", true));'), &
					EC_FORMAT_TYPE), &
				.not. diag_has_code(get_diags( &
					'enum E { A, B } struct S { x: i32 } '// &
					'println(std::format("{:>5} {:<5}", E.A, S{x = 1}));'), EC_FORMAT_TYPE), &
				.not. diag_has_code(get_diags('println(std::format("{:x}", [1, 2]));'), &
					EC_FORMAT_TYPE), &

				! E120: one value for each placeholder
				diag_count_code(get_diags_file(P//'E120-format-count.syntran'), &
					EC_FORMAT_COUNT) == 1, &
				diag_has_code(get_diags('println(std::format("{}"));'), EC_FORMAT_COUNT), &
				diag_has_code(get_diags('println(std::format("", 1));'), EC_FORMAT_COUNT), &
				diag_has_code(get_diags('println(std::format("{} {}", 1));'), EC_FORMAT_COUNT), &
				diag_has_code(get_diags('println(std::format("{}", 1, 2));'), EC_FORMAT_COUNT), &
				.not. diag_has_code(get_diags('println(std::format("{{}}"));'), EC_FORMAT_COUNT), &

				! E121: std::reshape() needs an array literal for its shape
				diag_count_code(get_diags_file(P//'E121-reshape-shape-lit.syntran'), &
					EC_RESHAPE_SHAPE_LIT) == 1, &
				diag_has_code(get_diags( &
					'fn f(s: [i32; :]): i32 { let r = std::reshape([1,2,3,4], s); return 0; }'), &
					EC_RESHAPE_SHAPE_LIT), &
				diag_has_code(get_diags( &
					'fn f(): [i32; :] { return [2,2]; } println(std::reshape([1,2,3,4], f()));'), &
					EC_RESHAPE_SHAPE_LIT), &
				diag_has_code(get_diags( &
					'let m = std::reshape([1,2,3,4], [2,2]); '// &
					'println(std::reshape([1,2,3,4], std::shape(m)));'), &
					EC_RESHAPE_SHAPE_LIT), &
				diag_has_code(get_diags( &
					'let s = [2,2]; println(std::reshape([1,2,3,4], s));'), &
					EC_RESHAPE_SHAPE_LIT), &
				diag_has_code(get_diags( &
					'println(std::reshape([1,2,3,4], [0: 4]));'), EC_RESHAPE_SHAPE_LIT), &
				.not. diag_has_code(get_diags( &
					'let n = 2; println(std::reshape([1,2,3,4], [n, 2]));'), &
					EC_RESHAPE_SHAPE_LIT), &
				.not. diag_has_code(get_diags( &
					'use std::*; println(reshape([1,2,3,4], [2, 2]));'), &
					EC_RESHAPE_SHAPE_LIT), &
				diag_has_code(get_diags( &
					'use std::*; fn f(s: [i32; :]): i32 { let r = reshape([1,2,3], s); return 0; }'), &
					EC_RESHAPE_SHAPE_LIT), &

				! E122: `use std::name;` needs a real std fn
				diag_count_code(get_diags_file(P//'E122-std-unknown-name.syntran'), &
					EC_STD_UNKNOWN_NAME) == 1, &
				diag_has_code(get_diags('use std::nope;'), EC_STD_UNKNOWN_NAME), &
				.not. diag_has_code(get_diags('use std::reshape;'), EC_STD_UNKNOWN_NAME), &
				! ... and the suggestion is a std fn, not a user fn with a close name
				diag_has_text(get_diags('fn reshap2(): i32 { return 1; }'//char(10) &
					//'use std::reshap;'), 'reshape'), &
				.not. diag_has_text(get_diags('fn reshap2(): i32 { return 1; }'//char(10) &
					//'use std::reshap;'), 'did you mean `reshap2`'), &

				! E123: only `std` can be imported one name at a time
				diag_count_code(get_diags_file(P//'E123-mod-import-name.syntran'), &
					EC_MOD_IMPORT_NAME) == 1, &
				diag_has_code(get_diags('use mymath::add;', MODSRC), EC_MOD_IMPORT_NAME), &
				.not. diag_has_code(get_diags('use mymath::*;', MODSRC), EC_MOD_IMPORT_NAME), &
				.not. diag_has_code(get_diags('use mymath;', MODSRC), EC_MOD_IMPORT_NAME), &
				.not. diag_has_code(get_diags('use std::reshape;', MODSRC), EC_MOD_IMPORT_NAME), &

				! printf() and writef() check their format strings like format()
				diag_has_code(get_diags('std::printf("{}");'), EC_FORMAT_COUNT), &
				diag_has_code(get_diags('std::printf("{} {}", 1);'), EC_FORMAT_COUNT), &
				diag_has_code(get_diags('std::printf("{:x}", 1.5);'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags('std::printf("{", 1);'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('std::printf("a\qb");'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('std::format("a\");'), EC_BAD_FORMAT), &
				diag_has_code(get_diags('let s = "{}"; std::printf(s, 1);'), EC_FORMAT_NOT_LITERAL), &
				diag_has_code(get_diags( &
					'let f = open("build/x.txt", "w"); std::writef(f, "{}");'), EC_FORMAT_COUNT), &
				diag_has_code(get_diags( &
					'let f = open("build/x.txt", "w"); std::writef(f, "{:x}", 1.5);'), EC_FORMAT_TYPE), &
				diag_has_code(get_diags( &
					'let f = open("build/x.txt", "w"); std::writef(f, "}", 1);'), EC_BAD_FORMAT), &
				.not. diag_has_code(get_diags('std::printf("{{}} {:x}", 255);'), EC_FORMAT_COUNT), &
				.not. diag_has_code(get_diags( &
					'let f = open("build/x.txt", "w"); std::writef(f, "{:3}", 1);'), EC_FORMAT_COUNT), &

				! Int/float assignment is rejected at parse time (E48).  This
				! used to be marked by a "TODO: test int/float casting" note
				! in runtime_control.f90's eval_assignment_expr, with no
				! actual test anywhere covering the rejection -- compound
				! ops (`x += 1.6;`) are deliberately exempt and truncate to
				! the LHS type instead, see unit_test_compound_assignment
				diag_has_code(get_diags('let x = 1; x = 1.0;'), &
					EC_BINARY_TYPES), &
				diag_has_code(get_diags( &
					'let a = [1,2,3]; a[0] = 1.0;'), &
					EC_BINARY_TYPES), &

			! 4. direct constructor / prefix-helper spot checks.  RC_MATMUL_DIM
			! is no longer spot-checked here since it's tested end-to-end (under
			! both backends) in unit_test_runtime_errors() below.  IC_EVAL_NODE
			! (I5, err_eval_node) was retired and removed: its only emission
			! site was the deleted AST-walker's node dispatcher, which has no
			! VM counterpart -- see errors.f90's retirement comment.
			! IC_EVAL_UNARY_OP/IC_EVAL_BINARY_OP (I4/I6) are live again, now
			! emitted from do_unop/do_binop's case default in vm_exec.f90.
			index(err_eval_unary_op('?'), '['//IC_EVAL_UNARY_OP//']') > 0, &
			index(err_eval_binary_op('?'), '['//IC_EVAL_BINARY_OP//']') > 0, &
			index(warn_pre(WC_MISSING_RETURN), '['//WC_MISSING_RETURN//']') > 0 &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_error_codes

!===============================================================================

subroutine unit_test_runtime_errors(npass, nfail)

	! Tests for reachable runtime (R*) errors, mirroring unit_test_error_codes()
	! above but for errors raised during evaluation instead of parsing.
	!
	! Runtime errors halt evaluation via state%rt_halt instead of exiting the
	! process (see rt_throw() in runtime.f90).  Every row below uses
	! rt_code_both_file(), which checks that a reproduction file under
	! src/tests/test-src/errors/ (also linked as an example from
	! doc/errors.md) raises [code].
	!
	! Unlike compile-time E* diagnostics, R* diagnostics carry no
	! caret/location context (err_rt() has no span to underline), so there's
	! no analogue of diag_loc_ok() here.  Instead, the formatting check below
	! confirms every R* message goes through the shared err_rt()/err_rt_pre()
	! prefix helper.
	!
	! R23-R27 (step-is-0 family for `for` loops, range/array literals, and
	! slice subscripts) used to crash the process via internal IC_* codes in
	! the AST walker, even though a zero step is reachable from ordinary
	! syntran code whenever the step is a runtime value rather than a parsed
	! literal.  They are now caught via rt_throw()/err_rt() like every other
	! R* code; see the retirement note for IC_FOR_STEP_ZERO/_F,
	! IC_ARRAY_STEP_ZERO/_F, and IC_SUBSCRIPT_STEP_ZERO in errors.f90.
	!
	! RC_ARRAY_SIZE_MISMATCH (R21): reachable whenever a rank-2+ array
	! literal's size list is not all literal constants (e.g. a variable), so
	! the parser can't rule it out ahead of time the way it does for E102
	! (see err_expl_array_size() in errors.f90).  R21-array-size-mismatch.syntran
	! also regression-tests a bytecode-VM-only bug where OP_NEW_ARRAY pushed
	! an unset result after this exact throw instead of halting immediately
	! -- the corrupted value then crashed with an unrelated internal error
	! (I24) the moment it was subscripted, before rt_diags was ever printed.
	! R21-for-array-size-mismatch.syntran covers the same mismatch iterated
	! directly by a `for` loop instead of bound with `let` first -- a
	! separate code path (OP_FOR_SETUP's size_array case in vm_exec.f90)
	! that used to skip the check entirely, letting OP_FOR_NEXT read past
	! the end of the array literal's elements and crash with a raw
	! Fortran bounds-check abort instead of ever raising R21.
	! R21-slice-assign-size-mismatch.syntran covers a third, unrelated code
	! path: an array or string RHS assigned into a subscripted LHS slice
	! (`a[1:4] = rhs`, `s[1:3] = rhs`) now must have exactly the slice's
	! length, checked in eval_assignment_expr/eval_assign_slice_rank1
	! (runtime_control.f90/runtime_array.f90) and OP_STORE_SLICE_NAT
	! (vm_exec.f90) -- previously unchecked, so a too-short RHS read past its
	! own end (raw Fortran UB) and a too-long one silently dropped its extra
	! elements.
	!
	! Excluded from this end-to-end coverage:
	!   - RC_TRANSPOSE_RANK (R18): std::transpose()'s parameter is statically
	!     declared rank-2, and every attempt to construct a value that's
	!     dynamically rank-1 but passes that static check was rejected by the
	!     parser at compile time instead (e.g. EC_BAD_ARG_TYPE) -- confirmed by
	!     trying std::reshape() (whose result rank is unknown at parse time
	!     unless the shape argument is a literal) as the source of
	!     std::transpose()'s argument; unreachable from valid syntran code
	!   - RC_BAD_SUBSCRIPT_KIND (R20): a defensive check for subscript shapes
	!     that the parser is already expected to rule out; no valid-syntax
	!     repro found
	!   - RC_STRUCT_ARRAY_SLICE (R22): struct array slicing now works for
	!     my_struct.field[lo:hi]; site A (arr_of_structs[lo:hi].field) still
	!     throws but is not yet covered here

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'runtime errors'

	! Reproduction files live alongside the E* fixtures already used by
	! unit_test_error_codes()/unit_test_error_locations() (dir_mod.syntran/,
	! etc.)
	character(len = *), parameter :: P = 'src/tests/test-src/errors/'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Formatting: every err_rt() message carries the shared
			! "Runtime error[R#]: " prefix from err_rt_pre()
			index(err_rt(RC_MATMUL_DIM, 'x'), err_rt_pre(RC_MATMUL_DIM)) == 1, &

			! R1: matmul `@` dimension mismatch
			rt_code_both_file(P//'R1-matmul-dim.syntran', RC_MATMUL_DIM), &
			! Guard against double-emission (one throw, not one per
			! speculative re-evaluation)
			diag_count_code(get_diags_file( &
				P//'R1-matmul-dim.syntran'), &
				RC_MATMUL_DIM) == 1, &

			! R2-R5: parse_i32/i64/f32/f64 on unparseable text
			rt_code_both_file(P//'R2-parse-i32.syntran', RC_PARSE_I32), &
			rt_code_both_file(P//'R3-parse-i64.syntran', RC_PARSE_I64), &
			rt_code_both_file(P//'R4-parse-f32.syntran', RC_PARSE_F32), &
			rt_code_both_file(P//'R5-parse-f64.syntran', RC_PARSE_F64), &

			! R6-R7: open() with a bad/conflicting mode string.  These don't
			! need a real file on disk -- the mode is rejected before the
			! underlying Fortran open() call
			rt_code_both_file(P//'R6-bad-file-mode.syntran', RC_BAD_FILE_MODE), &
			rt_code_both_file(P//'R7-file-rw-mode.syntran', RC_FILE_RW_MODE), &

			! R8: open() on a path that doesn't exist
			rt_code_both_file(P//'R8-open-file.syntran', RC_OPEN_FILE), &

			! R9-R16: readln()/writeln()/eof()/close() misuse.  Each
			! reproduction file is self-contained: it opens/writes/closes its
			! own scratch file under build/ (created by the build system) so
			! no external test fixture is needed
			rt_code_both_file( &
				P//'R9-readln-not-open.syntran', RC_READLN_NOT_OPEN), &
			rt_code_both_file( &
				P//'R10-readln-not-read-mode.syntran', RC_READLN_NOT_READ_MODE), &
			rt_code_both_file( &
				P//'R11-readln-fail.syntran', RC_READLN_FAIL), &
			rt_code_both_file( &
				P//'R12-writeln-not-open.syntran', RC_WRITELN_NOT_OPEN), &
			rt_code_both_file( &
				P//'R13-writeln-not-write-mode.syntran', RC_WRITELN_NOT_WRITE_MODE), &
			rt_code_both_file( &
				P//'R14-eof-not-open.syntran', RC_EOF_NOT_OPEN), &
			rt_code_both_file( &
				P//'R15-eof-not-read-mode.syntran', RC_EOF_NOT_READ_MODE), &
			rt_code_both_file( &
				P//'R16-close-not-open.syntran', RC_CLOSE_NOT_OPEN), &

			! R30 (RC_WRITELN_FAIL) and R31 (RC_CLOSE_FAIL) convert a raw,
			! uncaught gfortran runtime abort (previously triggered by any
			! iostat failure on the write()/close() statements backing
			! writeln()/close(), with zero iostat check beforehand) into a
			! catchable diagnostic instead of crashing the whole process --
			! this is what let a transient Windows-only file I/O hiccup
			! (antivirus/indexer locking a recently-touched file, etc.) take
			! down the entire test binary with no error message.  No repro
			! file is included here: unlike every other R* code, forcing a
			! genuine OS-level write()/close() failure has no portable,
			! privilege-free, non-racy trigger (verified: /dev/full and
			! RLIMIT_FSIZE are silently absorbed by gfortran's buffered
			! formatted I/O with iostat still 0; a FIFO whose reader vanishes
			! is racy/blocking instead of deterministic). Coverage here is
			! limited to registering R30/R31 in get_all_error_codes() so the
			! generic uniqueness/format checks in unit_test_error_codes()
			! still apply

			! R17: size() dim argument out of range
			rt_code_both_file(P//'R17-size-rank-mismatch.syntran', RC_SIZE_RANK_MISMATCH), &

			! R19: std::reshape() new shape doesn't match element count
			rt_code_both_file(P//'R19-reshape-mismatch.syntran', RC_RESHAPE_MISMATCH), &

			! R34: dim argument of a reduction (sum, count, etc.) out of range
			rt_code_both_file(P//'R34-reduce-dim-range.syntran', RC_REDUCE_DIM_RANGE), &
			diag_has_code(get_diags('sum([1, 2, 3], 1);'), RC_REDUCE_DIM_RANGE), &
			diag_has_code(get_diags('sum([1, 2, 3], -1);'), RC_REDUCE_DIM_RANGE), &
			diag_has_code(get_diags('count([true], 1);'), RC_REDUCE_DIM_RANGE), &
			diag_has_code(get_diags('all([true], 1);'), RC_REDUCE_DIM_RANGE), &
			diag_has_code(get_diags('any([true], 1);'), RC_REDUCE_DIM_RANGE), &
			diag_has_code(get_diags('minval([1, 2], 1);'), RC_REDUCE_DIM_RANGE), &
			diag_has_code(get_diags('maxval([1, 2], 1);'), RC_REDUCE_DIM_RANGE), &
			diag_has_code(get_diags('product([1, 2], 1);'), RC_REDUCE_DIM_RANGE), &

			! R35: mask of sum() doesn't have the same shape as the array
			rt_code_both_file(P//'R35-mask-shape-mismatch.syntran', RC_MASK_SHAPE_MISMATCH), &
			diag_has_code(get_diags('sum([1, 2, 3], [true, false]);'), RC_MASK_SHAPE_MISMATCH), &
			diag_has_code(get_diags('sum([1, 2, 3], 0, [true, false]);'), RC_MASK_SHAPE_MISMATCH), &
			diag_has_code(get_diags('product([1, 2, 3], [true, false]);'), RC_MASK_SHAPE_MISMATCH), &
			diag_has_code(get_diags('minval([1, 2, 3], [true, false]);'), RC_MASK_SHAPE_MISMATCH), &
			diag_has_code(get_diags('maxval([1, 2, 3], 0, [true, false]);'), RC_MASK_SHAPE_MISMATCH), &
			diag_has_code(get_diags( &
				'let a = [1, 2, 3, 4; 2, 2]; minval(a, [true, false, true, false]);'), &
				RC_MASK_SHAPE_MISMATCH), &

			! R36: minval/maxval of nothing.  sum and product of nothing are fine
			rt_code_both_file(P//'R36-minmax-empty.syntran', RC_MINMAX_EMPTY), &
			diag_has_code(get_diags('minval([0: 0]);'), RC_MINMAX_EMPTY), &
			diag_has_code(get_diags('maxval([0: 0]);'), RC_MINMAX_EMPTY), &
			diag_has_code(get_diags('minval(i64([0: 0]));'), RC_MINMAX_EMPTY), &
			diag_has_code(get_diags('maxval([0: 0] * 1.0);'), RC_MINMAX_EMPTY), &
			diag_has_code(get_diags('minval([1, 2], [false, false]);'), RC_MINMAX_EMPTY), &
			diag_has_code(get_diags('maxval([1, 2], 0, [false, false]);'), RC_MINMAX_EMPTY), &
			diag_has_code(get_diags( &
				'let a = [1, 2, 3, 4; 2, 2]; minval(a, 0, a > 2);'), RC_MINMAX_EMPTY), &
			diag_has_code(get_diags( &
				'let a = [1, 2, 3, 4; 2, 2]; maxval(a[0:0, 0:2], 0);'), RC_MINMAX_EMPTY), &
			.not. diag_has_code(get_diags('sum([0: 0]);'), RC_MINMAX_EMPTY), &
			.not. diag_has_code(get_diags('product([0: 0]);'), RC_MINMAX_EMPTY), &
			.not. diag_has_code(get_diags('sum([1, 2], [false, false]);'), RC_MINMAX_EMPTY), &
			.not. diag_has_code(get_diags('minval([1, 2], [true, false]);'), RC_MINMAX_EMPTY), &

			! R37: element-wise binary operator with array operands of different
			! shapes.  Covers both the typed OP_ARR_BINOP fast path (same element
			! type) and the generic OP_BINOP path (mixed types, bool, str), plus
			! whole-array and struct-member compound assignment
			rt_code_both_file(P//'R37-binop-shape-mismatch.syntran', RC_BINOP_SHAPE_MISMATCH), &
			diag_count_code(get_diags_file( &
				P//'R37-binop-shape-mismatch.syntran'), &
				RC_BINOP_SHAPE_MISMATCH) == 1, &
			diag_has_code(get_diags('println([1, 2, 3] + [1, 2]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println([1, 2, 3] * [1, 2]);'), RC_BINOP_SHAPE_MISMATCH), &

			! The same in an expression of several operators, or of slices, which is
			! one loop in the native backend
			diag_has_code(get_diags( &
				'let u = 1.0 * [0: 10]; println(u[0: 5] + u[1: 4] * 2.0);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags( &
				'let u = 1.0 * [0: 10]; let w = 1.0 * [0: 4]; println(w * 2.0 + u[0: 5]);'), &
				RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags( &
				'let a = 1.0 * [0: 3]; let b = 1.0 * [0: 2]; println(a * 2.0 + b * 3.0);'), &
				RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println([1.0, 2.0] + [1, 2, 3]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println([1, 2, 3] == [1, 2]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println([1, 2, 3] < [1, 2]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println([1, 2, 3] % [1, 2]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println([1, 2, 3] ** [1, 2]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println([1, 2, 3] | [1, 2]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println([true, false] and [true]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('println(["a", "b"] + ["c"]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags( &
				'println([0; 2, 3] + [0; 3, 2]);'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('let a = [1, 2, 3]; a += [1, 2];'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags('let a = [1, 2, 3]; a &= [1, 2];'), RC_BINOP_SHAPE_MISMATCH), &
			diag_has_code(get_diags( &
				'struct S{v:[i32;:]} let s = S{v=[1, 2, 3]}; s.v += [1, 2];'), &
				RC_BINOP_SHAPE_MISMATCH), &
			! Conforming operands, scalars, and plain `=` (which may resize) are fine
			.not. diag_has_code(get_diags('println([1, 2, 3] + [4, 5, 6]);'), RC_BINOP_SHAPE_MISMATCH), &
			.not. diag_has_code(get_diags('println([1, 2, 3] + 1, 1 + [1, 2]);'), RC_BINOP_SHAPE_MISMATCH), &
			.not. diag_has_code(get_diags('println([0; 2, 3] + [1; 2, 3]);'), RC_BINOP_SHAPE_MISMATCH), &
			.not. diag_has_code(get_diags('let a = [1, 2, 3]; a += 1; a += [1, 1, 1];'), RC_BINOP_SHAPE_MISMATCH), &
			.not. diag_has_code(get_diags( &
				'struct S{v:[i32;:]} let s = S{v=[1, 2, 3]}; s.v = [1, 2]; s.v += [1, 1];'), &
				RC_BINOP_SHAPE_MISMATCH), &

			! R38: dot() of vectors with different lengths, for each element type
			rt_code_both_file(P//'R38-dot-size-mismatch.syntran', RC_DOT_SIZE_MISMATCH), &
			diag_count_code(get_diags_file( &
				P//'R38-dot-size-mismatch.syntran'), &
				RC_DOT_SIZE_MISMATCH) == 1, &
			diag_has_code(get_diags('println(dot([1, 2, 3], [1, 2]));'), RC_DOT_SIZE_MISMATCH), &
			diag_has_code(get_diags('println(dot([1.0, 2.0], [1.0, 2.0, 3.0]));'), RC_DOT_SIZE_MISMATCH), &
			diag_has_code(get_diags('println(dot([1.0f, 2.0f], [1.0f]));'), RC_DOT_SIZE_MISMATCH), &
			diag_has_code(get_diags( &
				'println(dot(i64([1, 2]), i64([1, 2, 3])));'), RC_DOT_SIZE_MISMATCH), &
			.not. diag_has_code(get_diags('println(dot([1, 2], [3, 4]));'), RC_DOT_SIZE_MISMATCH), &
			.not. diag_has_code(get_diags('println(dot([1.0f], [2.0f]));'), RC_DOT_SIZE_MISMATCH), &

			! R39: repeat() with a negative ncopies.  Zero is fine
			rt_code_both_file(P//'R39-repeat-negative.syntran', RC_REPEAT_NEGATIVE), &
			diag_count_code(get_diags_file( &
				P//'R39-repeat-negative.syntran'), &
				RC_REPEAT_NEGATIVE) == 1, &
			diag_has_code(get_diags('println(repeat("ab", -1));'), RC_REPEAT_NEGATIVE), &
			.not. diag_has_code(get_diags('println(repeat("ab", 0));'), RC_REPEAT_NEGATIVE), &
			.not. diag_has_code(get_diags('println(repeat("ab", 3));'), RC_REPEAT_NEGATIVE), &

			! R40: std::solve() with a non-square `A`, or a `b` with the wrong
			! number of rows, for both element types and both ranks of `b`
			rt_code_both_file(P//'R40-solve-shape.syntran', RC_SOLVE_SHAPE), &
			diag_count_code(get_diags_file( &
				P//'R40-solve-shape.syntran'), &
				RC_SOLVE_SHAPE) == 1, &
			diag_has_code(get_diags( &
				'println(std::solve([1.0, 2.0, 3.0, 4.0; 2, 2], [1.0, 2.0, 3.0]));'), &
				RC_SOLVE_SHAPE), &
			diag_has_code(get_diags( &
				'println(std::solve([1.0f, 2.0f, 3.0f, 4.0f; 2, 2], [1.0f; 3, 2]));'), &
				RC_SOLVE_SHAPE), &
			.not. diag_has_code(get_diags( &
				'println(std::solve([1.0, 0.0, 0.0, 1.0; 2, 2], [1.0, 2.0]));'), &
				RC_SOLVE_SHAPE), &
			.not. diag_has_code(get_diags( &
				'println(std::solve([1.0, 0.0, 0.0, 1.0; 2, 2], [1.0; 2, 3]));'), &
				RC_SOLVE_SHAPE), &

			! R41: std::solve() of an exactly singular matrix
			rt_code_both_file(P//'R41-solve-singular.syntran', RC_SOLVE_SINGULAR), &
			diag_count_code(get_diags_file( &
				P//'R41-solve-singular.syntran'), &
				RC_SOLVE_SINGULAR) == 1, &
			diag_has_code(get_diags( &
				'println(std::solve([0.0; 1, 1], [1.0]));'), RC_SOLVE_SINGULAR), &
			diag_has_code(get_diags( &
				'println(std::solve([1.0f, 1.0f, 1.0f, 1.0f; 2, 2], [1.0f, 2.0f]));'), &
				RC_SOLVE_SINGULAR), &
			.not. diag_has_code(get_diags( &
				'println(std::solve([2.0; 1, 1], [1.0]));'), RC_SOLVE_SINGULAR), &

			! std::lu_factor() and std::lu_solve() share R40 and R41 with
			! std::solve().  lu_factor() takes any shape, but lu_solve() needs
			! square factors and a `b` with a matching number of rows
			.not. diag_has_code(get_diags( &
				'let A = [1.0; 2, 3]; let p = std::lu_factor(&A);'), RC_SOLVE_SHAPE), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0; 3, 2]; let p = std::lu_factor(&A);'), RC_SOLVE_SHAPE), &
			diag_has_code(get_diags( &
				'let A = [1.0; 2, 3]; let b = [1.0, 2.0]; std::lu_solve(A, [0, 1], &b);'), &
				RC_SOLVE_SHAPE), &
			diag_has_code(get_diags( &
				'let A = [1.0; 2, 2]; let b = [1.0, 2.0, 3.0]; std::lu_solve(A, [0, 1], &b);'), &
				RC_SOLVE_SHAPE), &
			diag_has_code(get_diags( &
				'let A = [1.0f; 2, 2]; let b = [1.0f; 3, 2]; std::lu_solve(A, [0, 1], &b);'), &
				RC_SOLVE_SHAPE), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0, 0.0, 0.0, 1.0; 2, 2]; let b = [1.0, 2.0]; ' &
				//'std::lu_solve(A, [0, 1], &b);'), RC_SOLVE_SHAPE), &

			! A zero pivot is R41 unless the `info` arg is there.  Either way
			! the factors are written back, so lu_solve() can still be tried
			diag_has_code(get_diags( &
				'let A = [1.0, 2.0, 2.0, 4.0; 2, 2]; let p = std::lu_factor(&A);'), &
				RC_SOLVE_SINGULAR), &
			diag_has_code(get_diags( &
				'let A = [1.0f, 2.0f, 2.0f, 4.0f; 2, 2]; let p = std::lu_factor(&A);'), &
				RC_SOLVE_SINGULAR), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0, 2.0, 2.0, 4.0; 2, 2]; let i = 0; ' &
				//'let p = std::lu_factor(&A, &i);'), RC_SOLVE_SINGULAR), &
			diag_has_code(get_diags( &
				'let A = [1.0, 2.0, 2.0, 4.0; 2, 2]; let i = 0; ' &
				//'let p = std::lu_factor(&A, &i); let b = [1.0, 2.0]; ' &
				//'std::lu_solve(A, p, &b);'), RC_SOLVE_SINGULAR), &

			! R42: pivots that aren't valid for lu_solve()
			rt_code_both_file(P//'R42-lu-bad-pivots.syntran', RC_LU_BAD_PIVOTS), &
			diag_count_code(get_diags_file( &
				P//'R42-lu-bad-pivots.syntran'), &
				RC_LU_BAD_PIVOTS) == 1, &
			diag_has_code(get_diags( &
				'let A = [1.0; 2, 2]; let b = [1.0, 2.0]; std::lu_solve(A, [0], &b);'), &
				RC_LU_BAD_PIVOTS), &
			diag_has_code(get_diags( &
				'let A = [1.0; 2, 2]; let b = [1.0, 2.0]; std::lu_solve(A, [0, 1, 0], &b);'), &
				RC_LU_BAD_PIVOTS), &
			diag_has_code(get_diags( &
				'let A = [1.0; 2, 2]; let b = [1.0, 2.0]; std::lu_solve(A, [-1, 1], &b);'), &
				RC_LU_BAD_PIVOTS), &
			diag_has_code(get_diags( &
				'let A = [1.0; 2, 2]; let b = [1.0, 2.0]; std::lu_solve(A, [0, 2], &b);'), &
				RC_LU_BAD_PIVOTS), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0, 0.0, 0.0, 1.0; 2, 2]; let b = [1.0, 2.0]; ' &
				//'std::lu_solve(A, [1, 1], &b);'), RC_LU_BAD_PIVOTS), &

			! R21: rank-2+ array literal's element count doesn't match a
			! runtime-valued declared size
			rt_code_both_file( &
				P//'R21-array-size-mismatch.syntran', RC_ARRAY_SIZE_MISMATCH), &
			diag_count_code(get_diags_file( &
				P//'R21-array-size-mismatch.syntran'), &
				RC_ARRAY_SIZE_MISMATCH) == 1, &

			! R21, `for`-loop iterable form: same mismatch, but iterated
			! directly instead of bound with `let` first (regression test for
			! a bytecode-VM-only crash -- see doc comment above)
			rt_code_both_file( &
				P//'R21-for-array-size-mismatch.syntran', RC_ARRAY_SIZE_MISMATCH), &
			diag_count_code(get_diags_file( &
				P//'R21-for-array-size-mismatch.syntran'), &
				RC_ARRAY_SIZE_MISMATCH) == 1, &
			! opposite direction (too many elements for the declared size),
			! as an inline snippet since a file halts at its first runtime
			! error
			diag_has_code(get_diags( &
				'let n = 3; for i in [1,2,3,4,5; n,1] {}'), &
				RC_ARRAY_SIZE_MISMATCH), &

			! R21, LHS slice-assignment form: an array or string RHS assigned
			! into a subscripted LHS slice must have exactly the slice's
			! length.  Before this check existed, a too-short RHS made the
			! native OP_STORE_SLICE_NAT handler (vm_exec.f90) read past the
			! end of the RHS array -- raw Fortran UB, a bounds-check abort in
			! a debug build -- and a too-long RHS silently had its extra
			! elements dropped (see the fixture's header comment)
			rt_code_both_file( &
				P//'R21-slice-assign-size-mismatch.syntran', RC_ARRAY_SIZE_MISMATCH), &
			diag_count_code(get_diags_file( &
				P//'R21-slice-assign-size-mismatch.syntran'), &
				RC_ARRAY_SIZE_MISMATCH) == 1, &
			! Same mismatch, too-long direction, still OP_STORE_SLICE_NAT
			diag_has_code(get_diags( &
				'let a = [0; 5]; a[1:4] = [1,2,3,4,5];'), &
				RC_ARRAY_SIZE_MISMATCH), &
			! Rank-1 stepped fast path (eval_assign_slice_rank1,
			! runtime_array.f90), both directions
			diag_has_code(get_diags( &
				'let a = [0; 8]; a[1:2:6] = [7,8];'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags( &
				'let a = [0; 8]; a[1:2:6] = [7,8,9,10];'), &
				RC_ARRAY_SIZE_MISMATCH), &
			! General rank-2+/arr_sub path (eval_assignment_expr,
			! runtime_control.f90), both directions
			diag_has_code(get_diags( &
				'let m = [0; 3,3]; m[[0,1],0:2] = [7,8;2,1];'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags( &
				'let m = [0; 3,3]; m[[0,1],0:2] = [1,2,3,4,5,6,7,8;4,2];'), &
				RC_ARRAY_SIZE_MISMATCH), &
			! Scalar RHS still broadcasts (exempt from the length check) on
			! every path above
			diag_count_code(get_diags('let a = [0; 5]; a[1:4] = 7;'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &
			diag_count_code(get_diags('let a = [0; 8]; a[1:2:6] = 7;'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &
			diag_count_code(get_diags( &
				'let m = [0; 3,3]; m[[0,1],0:2] = 7;'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &
			! Exact-length RHS on every path stays legal
			diag_count_code(get_diags('let a = [0; 5]; a[1:4] = [1,2,3];'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &
			diag_count_code(get_diags('let a = [0; 8]; a[1:2:6] = [7,8,9];'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &
			diag_count_code(get_diags( &
				'let m = [0; 3,3]; m[[0,1],0:2] = [7,8;2,1;2,2];'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &

			! R21, substring/char-subscript slice-assignment forms: same
			! check, but on a str's substring (runtime_control.f90's
			! eval_assignment_expr str_type branch) and a str array's
			! char subscript (str_arr_char_assign).  Both used to raw-abort
			! on a Fortran "substring out of bounds" runtime error instead of
			! reaching this diagnostic
			diag_has_code(get_diags('let s = "hello"; s[1:3] = "A";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags('let s = "hello"; s[1:3] = "ABCDE";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags( &
				'let v = ["hello","world"]; v[:, 1:3] = "X";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			! The same on a struct member (str_char_assign), for both a str
			! member and an element of a [str; :] member
			diag_has_code(get_diags( &
				'struct S{s: str} let x = S{s = "hello"}; x.s[1:3] = "xyz";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags( &
				'struct S{s: str} let x = S{s = "hello"}; x.s[1:3] = "A";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags( &
				'struct S{v: [str; :]} let x = S{v = ["hello","world"]}; x.v[0, 1:3] = "XYZ";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			! Exact-length substring RHS stays legal
			diag_count_code(get_diags('let s = "hello"; s[1:3] = "XY";'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &
			diag_count_code(get_diags( &
				'let v = ["hello","world"]; v[:, 1:3] = "XY";'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &
			diag_count_code(get_diags( &
				'struct S{s: str} let x = S{s = "hello"}; x.s[1:3] = "XY";'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &

			! R21, index-array (arr_sub) character subscripts: a scatter
			! `s[[0, 2]] = rhs` needs one RHS character per index, on a str
			! (eval_assignment_expr), a str array's char subscript
			! (str_arr_char_assign) and a struct member (str_char_assign)
			diag_has_code(get_diags('let s = "hello"; s[[0, 2]] = "ABC";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags('let s = "hello"; s[[0, 2]] = "A";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags( &
				'let v = ["hello","world"]; v[1, [0, 2]] = "ABC";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_has_code(get_diags( &
				'struct S{s: str} let x = S{s = "hello"}; x.s[[0, 2]] = "ABC";'), &
				RC_ARRAY_SIZE_MISMATCH), &
			diag_count_code(get_diags('let s = "hello"; s[[0, 2]] = "AB";'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &
			diag_count_code(get_diags( &
				'let v = ["hello","world"]; v[:, [0, 2]] = "AB";'), &
				RC_ARRAY_SIZE_MISMATCH) == 0, &

			! R23-R27: step-is-0 family (for loop, range/array literal, slice
			! subscript), each for both an integer and float variant where
			! applicable
			rt_code_both_file(P//'R23-for-step-zero.syntran', RC_FOR_STEP_ZERO), &
			rt_code_both_file(P//'R24-for-step-zero-f.syntran', RC_FOR_STEP_ZERO_F), &
			rt_code_both_file(P//'R25-array-step-zero.syntran', RC_ARRAY_STEP_ZERO), &
			rt_code_both_file( &
				P//'R26-array-step-zero-f.syntran', RC_ARRAY_STEP_ZERO_F), &
			rt_code_both_file( &
				P//'R27-subscript-step-zero.syntran', RC_SUBSCRIPT_STEP_ZERO), &

			! R28: close() on std::IN/OUT/ERR is forbidden
			rt_code_both_file( &
				P//'R28-close-standard.syntran', RC_CLOSE_STANDARD), &

			! R29: std::getenv() on an unset environment variable name
			rt_code_both_file( &
				P//'R29-getenv-unset.syntran', RC_GETENV_UNSET), &

			! R43: text file operations on a binary file
			rt_code_both_file( &
				P//'R43-text-op-on-binary-file.syntran', RC_BINARY_TEXT_OP), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r43b.bin", "wb"); writeln(f, 1);'), &
				RC_BINARY_TEXT_OP), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r43c.bin", "wb"); std::write(f, 1); close(f); ' &
				//'let g = open("build/rt_file_r43c.bin", "rb"); let e = eof(g);'), &
				RC_BINARY_TEXT_OP), &
			.not. diag_has_code(get_diags( &
				'let f = open("build/rt_file_r43d.bin", "wb"); std::write(f, 1, "x", [1, 2]);'), &
				RC_BINARY_TEXT_OP), &

			! R44: a failed std::read_i32() etc.
			rt_code_both_file(P//'R44-read-fail.syntran', RC_READ_FAIL), &
			! ... including a read after readln() already hit the end of the file
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44l.txt", "w"); writeln(f, "1"); ' &
				//'close(f); let g = open("build/rt_file_r44l.txt", "r"); ' &
				//'let a = readln(g); let b = readln(g); let c = std::read_i32(g);'), &
				RC_READ_FAIL), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44b.txt", "w"); writeln(f, "1 x"); ' &
				//'close(f); let g = open("build/rt_file_r44b.txt", "r"); ' &
				//'let a = std::read_i32(g, 2);'), RC_READ_FAIL), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44c.txt", "w"); close(f); ' &
				//'let g = open("build/rt_file_r44c.txt", "r"); let a = std::read_f64(g);'), &
				RC_READ_FAIL), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44d.txt", "w"); close(f); ' &
				//'let g = open("build/rt_file_r44d.txt", "r"); let a = std::read_f64(g, -1);'), &
				RC_READ_FAIL), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44e.txt", "w"); ' &
				//'let a = std::read_f64(f);'), RC_READLN_NOT_READ_MODE), &

			! A text read is strict.  `/`, `*`, and an empty field are not special like
			! they are in a list-directed read
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44f.txt", "w"); writeln(f, "1 2 / 9"); ' &
				//'close(f); let g = open("build/rt_file_r44f.txt", "r"); ' &
				//'let a = std::read_i32(g, 4);'), RC_READ_FAIL), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44g.txt", "w"); writeln(f, "1,,3,4"); ' &
				//'close(f); let g = open("build/rt_file_r44g.txt", "r"); ' &
				//'let a = std::read_i32(g, 4);'), RC_READ_FAIL), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44h.txt", "w"); writeln(f, "3*7 9"); ' &
				//'close(f); let g = open("build/rt_file_r44h.txt", "r"); ' &
				//'let a = std::read_i32(g, 4);'), RC_READ_FAIL), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44i.txt", "w"); writeln(f, ",1 2"); ' &
				//'close(f); let g = open("build/rt_file_r44i.txt", "r"); ' &
				//'let a = std::read_i32(g, 2);'), RC_READ_FAIL), &
			! Commas, blanks, tabs, and line breaks all separate values
			.not. diag_has_code(get_diags( &
				'let f = open("build/rt_file_r44j.txt", "w"); writeln(f, "1, 2,"); ' &
				//'writeln(f, "3 ,4"); close(f); ' &
				//'let g = open("build/rt_file_r44j.txt", "r"); ' &
				//'let a = std::read_i32(g, 4);'), RC_READ_FAIL), &
			eval('let f = open("build/rt_file_r44k.txt", "w"); writeln(f, "1, 2,"); ' &
				//'writeln(f, "3 ,4 5"); close(f); ' &
				//'let g = open("build/rt_file_r44k.txt", "r"); ' &
				//'let a = std::read_i32(g, 4); a[0] + 10*a[1] + 100*a[2] + 1000*a[3];') &
				== '4321', &

			! R45: a value with no raw bytes written to a binary file
			rt_code_both_file(P//'R45-binary-write-type.syntran', RC_BINARY_WRITE_TYPE), &
			diag_has_code(get_diags( &
				'let f = open("build/rt_file_r45b.bin", "wb"); std::write(f, ["a", "b"]);'), &
				RC_BINARY_WRITE_TYPE), &

			! R46: parse_bool() on text that is not exactly true or false
			rt_code_both_file(P//'R46-parse-bool.syntran', RC_PARSE_BOOL), &
			diag_count_code(get_diags_file( &
				P//'R46-parse-bool.syntran'), &
				RC_PARSE_BOOL) == 1, &
			diag_has_code(get_diags('println(parse_bool("True"));'), RC_PARSE_BOOL), &
			diag_has_code(get_diags('println(parse_bool("t"));'), RC_PARSE_BOOL), &
			diag_has_code(get_diags('println(parse_bool(""));'), RC_PARSE_BOOL), &
			.not. diag_has_code(get_diags('println(parse_bool("true"));'), RC_PARSE_BOOL), &
			.not. diag_has_code(get_diags('println(parse_bool(" false "));'), RC_PARSE_BOOL), &

			! R47: member of an optional which is null
			rt_code_both_file(P//'R47-null-member.syntran', RC_NULL_MEMBER), &
			diag_count_code(get_diags_file(P//'R47-null-member.syntran'), RC_NULL_MEMBER) == 1, &
			diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} let n = N{v = 1, next = null}; println(n.next.v);'), &
				RC_NULL_MEMBER), &
			diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} let n = N{v = 1, next = null}; n.next.v = 2;'), &
				RC_NULL_MEMBER), &
			diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} fn f(n: N): i32 { return n.v; } ' &
				//'let n = N{v = 1, next = null}; println(f(n.next));'), RC_NULL_MEMBER), &
			.not. diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} let n = N{v = 1, next = null}; ' &
				//'n.next = N{v = 2, next = null}; println(n.next.v);'), RC_NULL_MEMBER), &

			! the moving forms of a member read: `x = x.next` and `x.next == null`
			.not. diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} let n = N{v = 1, next = null}; ' &
				//'n = n.next; println(n == null);'), RC_NULL_MEMBER), &
			diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} let n = N{v = 1, next = null}; ' &
				//'n = n.next.next;'), RC_NULL_MEMBER), &
			diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} let n = N{v = 1, next = null}; ' &
				//'println(n.next.next == null);'), RC_NULL_MEMBER), &
			diag_has_code(get_diags( &
				'struct N{v:i32, next:?N,} fn f(n: N): bool { return n.next.next != null; } ' &
				//'println(f(N{v = 1, next = null}));'), RC_NULL_MEMBER), &

			! a null in the middle of a method call receiver chain, which is moved
			! out of its variable for the call
			diag_has_code(get_diags( &
				'struct N{v:i32, next:?N, const fn len():i32{return v;}} ' &
				//'let n = N{v = 1, next = null}; println(n.next.next.len());'), RC_NULL_MEMBER), &
			diag_has_code(get_diags( &
				'struct N{v:i32, next:?N, fn set(x:i32){v = x;}} ' &
				//'let n = N{v = 1, next = null}; n.next.next.set(2);'), RC_NULL_MEMBER), &

			! R39 again, for the i64 overload of repeat()
			diag_has_code(get_diags("println(repeat(""ab"", -1'i64));"), RC_REPEAT_NEGATIVE), &
			.not. diag_has_code(get_diags("println(repeat(""ab"", 2'i64));"), RC_REPEAT_NEGATIVE), &

			! R48: an array with a negative extent, or too many elements to allocate
			rt_code_both_file(P//'R48-bad-array-size.syntran', RC_BAD_ARRAY_SIZE), &
			diag_count_code(get_diags_file(P//'R48-bad-array-size.syntran'), &
				RC_BAD_ARRAY_SIZE) == 1, &
			diag_has_code(get_diags('let n = -1; let a = [0; n];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let n = -2; let a = [0; 3, n];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags("let n = -1'i64; let a = [0.5; n];"), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [1.5; 9223372036854775807];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [0; 4611686018427387904, 4];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [0: 9223372036854775807];'), RC_BAD_ARRAY_SIZE), &
			! ... and a count that doesn't overflow, but that allocate() can't get memory for
			! (2^60 elements of 8 bytes is more than any address space), which it
			! reports with stat=
			diag_has_code(get_diags("let a = [0'i64; 0x0fffffffffffffff];"), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = ["x"; 0x0fffffffffffffff];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [0: 0x0fffffffffffffff];'), RC_BAD_ARRAY_SIZE), &
			.not. diag_has_code(get_diags('let n = 0; let a = [0; n]; println(size(a, 0));'), &
				RC_BAD_ARRAY_SIZE), &
			.not. diag_has_code(get_diags('let a = [0; 0, 9223372036854775807];'), &
				RC_BAD_ARRAY_SIZE), &
			.not. diag_has_code(get_diags('let a = [7: 3]; println(size(a, 0));'), &
				RC_BAD_ARRAY_SIZE), &

			! The negative array used to be stored with a size of -1, and then
			! crashed when it was returned into an existing variable.  The error
			! ends the program, so there is no return to check
			diag_has_code(get_diags( &
				'fn f(): [i32; :] { let n = 0; n -= 1; let a = [0; n]; return a; } ' &
				//'let b = [0]; b = f(); println(b);'), RC_BAD_ARRAY_SIZE), &

			! R49: i32() or i64() of a string that is not 1 character long
			rt_code_both_file(P//'R49-cast-str-len.syntran', RC_CAST_STR_LEN), &
			diag_count_code(get_diags_file(P//'R49-cast-str-len.syntran'), &
				RC_CAST_STR_LEN) == 1, &
			diag_has_code(get_diags('println(i32("ab"));'), RC_CAST_STR_LEN), &
			diag_has_code(get_diags('println(i32(""));'), RC_CAST_STR_LEN), &
			diag_has_code(get_diags('println(i64("ab"));'), RC_CAST_STR_LEN), &
			diag_has_code(get_diags('println(i32(["a", "bc"]));'), RC_CAST_STR_LEN), &
			diag_has_code(get_diags('println(i64(["a", "", "c"]));'), RC_CAST_STR_LEN), &
			.not. diag_has_code(get_diags('println(i32("A"));'), RC_CAST_STR_LEN), &
			.not. diag_has_code(get_diags('println(i64("A"));'), RC_CAST_STR_LEN), &
			.not. diag_has_code(get_diags('println(i32(["a", "b"]));'), RC_CAST_STR_LEN), &

			! R50: repeat() with a result that is too long.  A negative count is R39
			rt_code_both_file(P//'R50-repeat-too-long.syntran', RC_REPEAT_TOO_LONG), &
			diag_count_code(get_diags_file(P//'R50-repeat-too-long.syntran'), &
				RC_REPEAT_TOO_LONG) == 1, &
			diag_has_code(get_diags('println(repeat("ab", 0x7fffffffffffffff));'), &
				RC_REPEAT_TOO_LONG), &
			.not. diag_has_code(get_diags('println(repeat("ab", -1));'), RC_REPEAT_TOO_LONG) &
		]

	! R33: out-of-bounds subscript.  Only reachable in builds compiled with
	! -DSYNTRAN_BOUNDS_CHECK (bounds_check, compiler.F90) -- without it, the
	! repro file's `a[i]` falls straight through to a raw Fortran
	! bounds-check abort under fpm's debug profile (-fcheck=bounds), so this
	! row is appended (rather than unconditionally included in `tests` above)
	! to keep it a no-op instead of crashing the whole test process
	if (bounds_check) then
		tests = [tests, &
			rt_code_both_file(P//'R33-subscript-oob.syntran', RC_SUBSCRIPT_OOB) &
		]
	end if

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_runtime_errors

!===============================================================================

subroutine unit_test_bounds_check(npass, nfail)

	! Tests for RC_SUBSCRIPT_OOB (R33), the runtime subscript/string-index
	! bounds check gated behind -DSYNTRAN_BOUNDS_CHECK (bounds_check,
	! compiler.F90; see CLAUDE.md's "Runtime bounds checking" section).
	!
	! Every case below is a genuine out-of-bounds access, which -- without
	! the flag -- is undefined behavior that faults straight through to a
	! raw Fortran bounds-check abort under fpm's debug profile
	! (-fcheck=bounds) instead of ever reaching a diagnostic.  So unlike
	! run_group()'s usual all-or-nothing group filtering, this bails out of
	! the whole subroutine up front when the flag is off, rather than
	! skipping individual cases -- there is no way to run any of these
	! without the flag.
	!
	! Cases cover both the VM's native opcodes (OP_INDEX_NAT/
	! OP_STORE_IDX_NAT/OP_COMPOUND_IDX_NAT/OP_SLICE_NAT/OP_STR_INDEX_NAT,
	! vm_exec.f90) and the runtime_array.f90 fallback paths (rank-2+
	! subscripting, struct field arrays) that the native opcodes don't cover.

	integer, intent(inout) :: npass, nfail

	character(len = *), parameter :: label = 'bounds check'
	character(len = *), parameter :: P = 'src/tests/test-src/errors/'

	if (.not. bounds_check) return

	write(*,*) 'Unit testing '//label//' ...'

	call unit_test_coda( [ &
		! Scalar read out of bounds (OP_INDEX_NAT)
		diag_has_code(get_diags('let a = [1, 2, 3]; println(a[5]);'), &
			RC_SUBSCRIPT_OOB), &

		! Negative index (OP_INDEX_NAT)
		diag_has_code(get_diags('let a = [1, 2, 3]; println(a[-1]);'), &
			RC_SUBSCRIPT_OOB), &

		! Scalar write out of bounds (OP_STORE_IDX_NAT)
		diag_has_code(get_diags('let a = [1, 2, 3]; a[5] = 1;'), &
			RC_SUBSCRIPT_OOB), &

		! Compound assignment out of bounds (OP_COMPOUND_IDX_NAT)
		diag_has_code(get_diags('let a = [1, 2, 3]; a[5] += 1;'), &
			RC_SUBSCRIPT_OOB), &

		! Rank-2: 2nd dimension out of bounds (OP_INDEX_NAT)
		diag_has_code(get_diags( &
			'let a = [1, 2, 3, 4, 5, 6; 2, 3]; println(a[0, 5]);'), &
			RC_SUBSCRIPT_OOB), &

		! Range slice with an out-of-bounds upper bound (OP_SLICE_NAT)
		diag_has_code(get_diags('let a = [1, 2, 3, 4, 5]; println(a[0:9]);'), &
			RC_SUBSCRIPT_OOB), &

		! Scalar string char index (OP_STR_INDEX_NAT)
		diag_has_code(get_diags('let s = "abc"; println(s[9]);'), &
			RC_SUBSCRIPT_OOB), &

		! Struct field array element, out of bounds (get_val fallback path,
		! runtime_array.f90 -- not covered by any native opcode)
		diag_has_code(get_diags( &
			'struct P{v: [i32; :],} let p = P{v = [1, 2, 3]}; println(p.v[9]);'), &
			RC_SUBSCRIPT_OOB), &

		! Index-array character subscript: every index is checked, not
		! just the endpoints (str_arr_sub_indices), on a read, a write,
		! a str array element and a negative index
		diag_has_code(get_diags('let s = "abc"; println(s[[0, 9]]);'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags('let s = "abc"; println(s[[0, -1]]);'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags('let s = "abc"; s[[0, 9]] = "xy";'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags( &
			'let v = ["abc", "def"]; println(v[1, [0, 9]]);'), &
			RC_SUBSCRIPT_OOB), &

		! The character position of a string array element assignment
		! (`v[i, j] = c`) was never checked, for a global or a local
		diag_has_code(get_diags('let v = ["abc"]; v[0, 5] = "x";'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags('let v = ["abc"]; v[0, -1] = "x";'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags('let q = ["abc"]; q[0, 2147483647] = "x";'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags( &
			'fn f() { let v = ["abc"]; v[0, 5] = "x"; } f();'), &
			RC_SUBSCRIPT_OOB), &

		! Subscripts of the result of a call, and a member of its element
		diag_has_code(get_diags( &
			'fn g(): [i32; :] { return [1, 2]; } println(g()[5]);'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags( &
			'fn g(): [i32; :] { return [1, 2]; } println(g()[-1]);'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags( &
			'struct S {x: i32,} fn g(): [S; :] { return [S{x = 1}]; } println(g()[-1].x);'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags( &
			'struct S {x: i32,} fn g(): [S; :] { return [S{x = 1}]; } println(g()[1].x);'), &
			RC_SUBSCRIPT_OOB), &

		! A scalar subscript of huge() in a slice: usub = lsub + 1 wraps around,
		! which made it look like an empty range, and skipped the check
		diag_has_code(get_diags_file(P//'fuzz-slice-scalar-huge.syntran'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags( &
			'let m = [0; 3, 4]; let y = m[:, 9223372036854775807];'), &
			RC_SUBSCRIPT_OOB), &
		diag_has_code(get_diags( &
			'struct S {a: [i32; :, :],} let s = S{a = [0; 3, 4]}; '// &
			'let y = s.a[9223372036854775807, :];'), &
			RC_SUBSCRIPT_OOB) &
		], label, npass, nfail)

end subroutine unit_test_bounds_check

!===============================================================================

subroutine unit_test_blas_vendor(npass, nfail)

	! blas_vendor() is shown by `--version`.  Which vendor it finds depends on the
	! machine, so this only checks what is true for any of them

	use syntran__linalg_m, only: blas_enabled, blas_vendor

	integer, intent(inout) :: npass, nfail

	character(len = *), parameter :: label = 'blas vendor'

	! ifort 2021 rejects len(blas_vendor()) inside the array constructor as a
	! non-constant "constant expression", so call it once up here
	character(len = :), allocatable :: vendor

	write(*,*) 'Unit testing '//label//' ...'

	vendor = blas_vendor()

	call unit_test_coda( [ &
		(vendor == 'not linked') .eqv. (.not. blas_enabled), &
		len(vendor) > 0, &
		len(vendor) < 256, &
		index(vendor, achar(0)) == 0 &
		], label, npass, nfail)

end subroutine unit_test_blas_vendor

!===============================================================================

subroutine unit_test_runtime_traces(npass, nfail)

	! Tests for append_rt_trace() (vm_exec.f90): the stack trace appended to a
	! runtime (R*) diagnostic after rt_throw() halts evaluation.  Repro files
	! live under src/tests/test-src/stacktrace/.  Each one throws
	! RC_FOR_STEP_ZERO (R23, a runtime-valued `for` loop step of 0) -- unlike
	! RC_SUBSCRIPT_OOB (R33, used by unit_test_bounds_check() above), R23 needs
	! no -DSYNTRAN_BOUNDS_CHECK flag, so these run in every debug build.
	!
	! Covers: a 3-deep call chain (nested.syntran), a throw inside a `use`d
	! module's fn (module.syntran/stacktrace_mod.syntran), a throw inside an
	! #include'd fn (include.syntran/stacktrace_inc.syntran), and a throw
	! directly in a top-level `for` body after other statements
	! (loop.syntran) -- the last one checks that compile_node()'s cur_id/
	! cur_pos save/restore (compile_ctrl.f90) maps the throw to the body
	! statement's own line, not the enclosing `for` header's.

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'runtime traces'

	character(len = *), parameter :: P = 'src/tests/test-src/stacktrace/'

	type(string_vector_t) :: diag_

	write(*,*) 'Unit testing '//label//' ...'

	! nested.syntran: <main> (line 25) -> outer() (line 21) -> inner() (line
	! 12), throwing on inner()'s own `for i in [0: s: 5]` line
	diag_ = get_diags_file(P//'nested.syntran')
	call unit_test_coda( [ &
		diag_has_code(diag_, RC_FOR_STEP_ZERO), &
		diag_has_text(diag_, P//'nested.syntran:12:2'), &
		diag_has_text(diag_, 'for i in [0: s: 5]'), &
		diag_has_text(diag_, '  at inner ('//P//'nested.syntran:12)'), &
		diag_has_text(diag_, '  at outer ('//P//'nested.syntran:21)'), &
		diag_has_text(diag_, '  at <main> ('//P//'nested.syntran:25)'), &
		! Innermost frame first
		diag_text_order_ok(diag_, 'at inner', 'at outer'), &
		diag_text_order_ok(diag_, 'at outer', 'at <main>') &
		], label, npass, nfail)

	! module.syntran -> stacktrace_mod.syntran: the innermost snippet and the
	! modfn() frame should name the MODULE file, while <main> names the
	! importing file
	diag_ = get_diags_file(P//'module.syntran')
	call unit_test_coda( [ &
		diag_has_code(diag_, RC_FOR_STEP_ZERO), &
		diag_has_text(diag_, P//'stacktrace_mod.syntran:9:2'), &
		diag_has_text(diag_, '  at modfn ('//P//'stacktrace_mod.syntran:9)'), &
		diag_has_text(diag_, '  at <main> ('//P//'module.syntran:8)'), &
		diag_text_order_ok(diag_, 'at modfn', 'at <main>') &
		], label, npass, nfail)

	! include.syntran -> #include'd stacktrace_inc.syntran: same shape as the
	! module case above, but for #include instead of `use`
	diag_ = get_diags_file(P//'include.syntran')
	call unit_test_coda( [ &
		diag_has_code(diag_, RC_FOR_STEP_ZERO), &
		diag_has_text(diag_, P//'stacktrace_inc.syntran:9:2'), &
		diag_has_text(diag_, '  at incfn ('//P//'stacktrace_inc.syntran:9)'), &
		diag_has_text(diag_, '  at <main> ('//P//'include.syntran:8)'), &
		diag_text_order_ok(diag_, 'at incfn', 'at <main>') &
		], label, npass, nfail)

	! loop.syntran: no fn calls at all, so the only frame is <main> itself --
	! it must point at the inner `for j in [0: s: 2]` line (14), not the
	! outer `for i in [0: 3]` header (line 11)
	diag_ = get_diags_file(P//'loop.syntran')
	call unit_test_coda( [ &
		diag_has_code(diag_, RC_FOR_STEP_ZERO), &
		diag_has_text(diag_, P//'loop.syntran:14:2'), &
		diag_has_text(diag_, 'for j in [0: s: 2]'), &
		diag_has_text(diag_, '  at <main> ('//P//'loop.syntran:14)'), &
		.not. diag_has_text(diag_, P//'loop.syntran:11)') &
		], label, npass, nfail)

	! on-demand.syntran: std::print_trace()/std::stack_trace() (not a runtime
	! error -- these must NOT halt execution).  inner() calls
	! std::print_trace() on line 14 (smoke test only, its own stdout isn't
	! captured here) then `return`s std::stack_trace() on line 15; that str
	! flows back up through outer() (called from <main> on line 25) to
	! become the script's own result
	block
	character(len = :), allocatable :: res_
	res_ = interpret_file(P//'on-demand.syntran', quiet = .true., diags = diag_)
	call unit_test_coda( [ &
		diag_%len_ == 0, &
		index(res_, 'Stack trace:') == 1, &
		index(res_, '  at inner ('//P//'on-demand.syntran:15)') > 0, &
		index(res_, '  at outer ('//P//'on-demand.syntran:21)') > 0, &
		index(res_, '  at <main> ('//P//'on-demand.syntran:25)') > 0, &
		! Innermost frame first
		index(res_, 'at inner') < index(res_, 'at outer'), &
		index(res_, 'at outer') < index(res_, 'at <main>') &
		], label, npass, nfail)
	end block

	! caller.syntran: std::caller(depth)/std::stack_trace(skip)'s optional
	! args (rt_skip_frames(), vm_exec.f90).  <main> (line 26) -> outer()
	! (line 23) -> inner() (lines 12-17); inner() joins six results with "|":
	! caller() [default depth 1 -> outer], caller(0) [-> inner itself],
	! caller(2) [-> <main>], caller(99) [out of range -> ""],
	! stack_trace(1) [drops the innermost "at inner" line], and
	! stack_trace(99) [drops every frame, even <main>]
	block
	character(len = :), allocatable :: res_
	res_ = interpret_file(P//'caller.syntran', quiet = .true., diags = diag_)
	call unit_test_coda( [ &
		diag_%len_ == 0, &
		res_ == 'outer ('//P//'caller.syntran:23)' &
			//'|inner ('//P//'caller.syntran:13)' &
			//'|<main> ('//P//'caller.syntran:26)' &
			//'|' &
			//'|Stack trace:' &
			//line_feed//'  at outer ('//P//'caller.syntran:23)' &
			//line_feed//'  at <main> ('//P//'caller.syntran:26)' &
			//'|Stack trace:' &
		], label, npass, nfail)
	end block

	! fnptr.syntran: a call through a fn pointer (OP_CALL_PTR).  Its
	! call-site node names the *variable* holding the pointer ("f"), not
	! the fn it resolves to at runtime ("boom") -- rt_frame_fname()
	! (vm_exec.f90) must prefer prog%fn_names(fn_id) over that node's own
	! identifier, or the frame prints "at  (" with no name at all
	diag_ = get_diags_file(P//'fnptr.syntran')
	call unit_test_coda( [ &
		diag_has_code(diag_, RC_FOR_STEP_ZERO), &
		diag_has_text(diag_, P//'fnptr.syntran:10:2'), &
		diag_has_text(diag_, '  at boom ('//P//'fnptr.syntran:10)'), &
		diag_has_text(diag_, '  at <main> ('//P//'fnptr.syntran:17)'), &
		.not. diag_has_text(diag_, '  at  (') &
		], label, npass, nfail)

	! implicit-ret.syntran: a runtime error (R33, needs
	! -DSYNTRAN_BOUNDS_CHECK) at a fn's *implicit* return -- bump()'s by-ref
	! receiver writeback re-subscripts a shrunk array at OP_RET.
	! emit_fn_epilogue() (compile_ctrl.f90) must stamp that implicit return
	! with bump()'s own location, or this throws with no "-->" snippet and
	! a location-less "at bump" frame.  Skipped (like unit_test_bounds_check())
	! when the flag isn't set, since the OOB access is otherwise undefined
	! behavior that faults straight through to a raw Fortran abort
	!
	if (bounds_check) then
		diag_ = get_diags_file(P//'implicit-ret.syntran')
		call unit_test_coda( [ &
			diag_has_code(diag_, RC_SUBSCRIPT_OOB), &
			diag_has_text(diag_, P//'implicit-ret.syntran:17:2'), &
			diag_has_text(diag_, '  at bump ('//P//'implicit-ret.syntran:17)'), &
			diag_has_text(diag_, '  at <main> ('//P//'implicit-ret.syntran:32)') &
			], label, npass, nfail)
	end if

end subroutine unit_test_runtime_traces

!===============================================================================

subroutine unit_test_syntax_only(npass, nfail)

	! Tests for the `--syntax-only`/`-s` CLI option's library seam: the
	! `syntax_only` and `io` optional args on syntran_eval() and
	! syntran_interpret_file().
	!
	! Three things are asserted: (a) evaluation is really skipped -- snippets
	! that parse cleanly but fail (or produce a value) at run time produce
	! neither diagnostics nor a result under syntax_only; (b) parse/type
	! errors are still reported; (c) the `io` out-arg is exit_failure exactly
	! when the program did not run to completion.
	!
	! Note the CLI's exit code is just `io` plumbed to call exit() in
	! main.f90

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'syntax only'

	! Dummy source path so module resolution derives the right search dir for
	! the inline `use` snippet below (same trick as unit_test_error_codes())
	character(len = *), parameter :: MODSRC = &
		'src/tests/test-src/modules/_diag.syntran'

	! Runtime-error fixture shared with unit_test_runtime_errors()
	character(len = *), parameter :: P = 'src/tests/test-src/errors/'

	character(len = :), allocatable :: res_rt, res_val, res_mod, res_bad, &
		res_type, res_file, res_404

	integer :: io_rt, io_val, io_mod, io_bad, io_type, io_file, io_404

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	type(string_vector_t) :: d_rt, d_val, d_mod, d_bad, d_type, d_file, d_404

	write(*,*) 'Unit testing '//label//' ...'

	! (a) Parses clean, throws R2 at run time -- but only if it actually runs
	res_rt = eval('let x = parse_i32("abc");', quiet, &
		syntax_only = .true., diags = d_rt, io = io_rt)

	! (a) Parses clean and yields a value when evaluated
	res_val = eval('1 + 2;', quiet, syntax_only = .true., diags = d_val, io = io_val)

	! (a) A `use` import leaves an evaluatable node behind: rt_mod.syntran's
	! top-level statement must not run under syntax_only
	res_mod = eval('use rt_mod;', quiet, src_file = MODSRC, &
		syntax_only = .true., diags = d_mod, io = io_mod)

	! (b) Parse error and type error, both still reported under syntax_only
	res_bad = eval('let a = ;', quiet, syntax_only = .true., diags = d_bad, io = io_bad)
	res_type = eval('true + 4;', quiet, syntax_only = .true., diags = d_type, io = io_type)

	! (c) File mode: clean parse, and the missing-file (err_404) path
	res_file = interpret_file(P//'R2-parse-i32.syntran', quiet, &
		syntax_only = .true., diags = d_file, io = io_file)
	res_404 = interpret_file(P//'no-such-file-xyz.syntran', quiet, &
		diags = d_404, io = io_404)

	tests = &
		[   &
			! (a) syntax_only skips evaluation: no runtime diagnostic, no result
			d_rt%len_ == 0, io_rt == exit_success, res_rt == '', &
			! ... and the same snippet really does throw when it is evaluated
			diag_has_code(get_diags('let x = parse_i32("abc");'), RC_PARSE_I32), &

			! (a) no value is produced under syntax_only, unlike a real eval
			res_val == '', io_val == exit_success, d_val%len_ == 0, &
			eval('1 + 2;', quiet) == '3', &

			! (a) module-level statements from `use` do not run under
			! syntax_only, but do run otherwise
			d_mod%len_ == 0, io_mod == exit_success, res_mod == '', &
			diag_has_code(get_diags('use rt_mod;', MODSRC), RC_PARSE_I32), &

			! (b) parse errors are still reported, and (c) io is failure
			diag_has_code(d_bad, EC_UNEXPECTED_TOKEN), io_bad == exit_failure, &
			! (b) type checking still happens too -- this parses fine
			diag_has_code(d_type, EC_BINARY_TYPES), io_type == exit_failure, &

			! (c) file mode: R2 fixture parses clean, so success and silence
			d_file%len_ == 0, io_file == exit_success, &
			! (c) io is failure on a missing file, before any parse happens
			io_404 == exit_failure, d_404%len_ == 1 &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_syntax_only

!===============================================================================

subroutine unit_test_eval_api(npass, nfail)

	! Tests for the typed syntran_eval_*() wrappers (syntran.f90) and their
	! shared front end syntran_eval_value(): the new eval_bool()/eval_str(),
	! the uniform (quiet, io) tail now on every typed wrapper (previously
	! only eval_f32()/eval_f64() had it), and the want_type mismatch check
	! that replaces the old "read val%sca%<kind> without checking val%type"
	! TODO

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'eval api'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	integer :: i32_mis, i64_mis, f32_mis, f64_mis, bool_mis, str_mis, bad_parse, &
		i32_ok, arr_ok

	type(value_t) :: val_i32, val_arr

	write(*,*) 'Unit testing '//label//' ...'

	! New bool/str typed wrappers
	!
	! Type mismatches on every typed wrapper, plus a parse error and a
	! success case, all reported through the new `io` out-arg
	i32_mis = -1
	i64_mis = -1
	f32_mis = -1
	f64_mis = -1
	bool_mis = -1
	str_mis  = -1
	bad_parse = -1
	i32_ok = -1
	arr_ok = -1

	call eval_value('42;', val_i32, quiet, io = i32_ok)
	call eval_value('[1, 2, 3];', val_arr, quiet, io = arr_ok)

	tests = &
		[   &
			! New bool/str typed wrappers
			eval_bool('true;', quiet) .eqv. .true., &
			eval_bool('false;', quiet) .eqv. .false., &
			eval_bool('1 < 2;', quiet) .eqv. .true., &
			eval_str('"hello";', quiet) == 'hello', &
			eval_str('str(42);', quiet) == '42', &

			! Type mismatches: `io` is exit_failure and the result defaults
			! to 0/''/.false. rather than reading a garbage/unset sca field
			eval_i32('1.5;', quiet, io = i32_mis) == 0, i32_mis == exit_failure, &
			eval_i64('1.5;', quiet, io = i64_mis) == 0, i64_mis == exit_failure, &
			eval_f32('1;', quiet, io = f32_mis) == 0, f32_mis == exit_failure, &
			eval_f64('1;', quiet, io = f64_mis) == 0, f64_mis == exit_failure, &
			eval_bool('1;', quiet, io = bool_mis) .eqv. .false., bool_mis == exit_failure, &
			eval_str('42;', quiet, io = str_mis) == '', str_mis == exit_failure, &

			! Parse error: io is exit_failure, same as syntran_eval()'s io
			eval_i32('1 +;', quiet, io = bad_parse) == 0, bad_parse == exit_failure, &

			! Success sets io == exit_success
			eval_i32('42;', quiet, io = i32_ok) == 42, i32_ok == exit_success, &

			! syntran_eval_value() escape hatch: raw value_t access for
			! result types with no typed wrapper (here, an array)
			i32_ok == exit_success, val_i32%type == i32_type, val_i32%sca%i32 == 42, &
			arr_ok == exit_success, val_arr%type == array_type, &
			val_arr%array%type == i32_type, val_arr%array%len_ == 3_8 &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_eval_api

!===============================================================================

subroutine unit_test_error_locations(npass, nfail)

	! Companion to unit_test_error_codes() above.  That test only confirms the
	! right EC_* code surfaces for each reachable parse-time error; this test
	! confirms the rest of the diagnostic -- the reported filename, line,
	! column, and "^^^" underline span (caret position AND length) -- is
	! also correct.
	!
	! Each row reproduces one error from its own .syntran file under
	! src/tests/test-src/errors/ (also linked as an example from
	! doc/errors.md), placed on a non-trivial line/column so the line/col
	! arithmetic is actually exercised -- if every example lived on line 1,
	! this test would not be meaningful.  Expected (line, col, ncaret) values
	! were captured empirically by running the built interpreter on each file
	! and reading its rendered diagnostic, then spot-checked by eye.
	!
	! Most examples report their own location, but E70 (circular-import) is
	! detected while parsing the imported module that closes the cycle, so
	! its location is inside circular_b.syntran instead of the entry file --
	! see the comment at that row below.
	!
	! EC_BAD_ARG_RANK (E47, retired), EC_FN_PTR_STRUCT_MEMBER (E90, retired),
	! and EC_404 (E81, no source span) are excluded, same as in
	! unit_test_error_codes()
	!
	! EC_INC_READ (E67) and EC_MOD_READ (E69) are also excluded here, same as
	! in unit_test_error_codes() -- their reproduction files use a directory
	! in place of a file, and open()/read() error behavior on a directory is
	! not portable across compiler runtimes.  They are instead tested in
	! unit_test_dir_unreadable_errors() below, which only runs under gfortran

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'error locations'

	! Reproduction files live alongside the module/include fixtures already
	! used by unit_test_error_codes() (dir_mod.syntran/, etc.)
	character(len = *), parameter :: P = 'src/tests/test-src/errors/'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			diag_loc_ok(get_diags_file(P//'E1-bad-i32.syntran'), &
				EC_BAD_I32, P//'E1-bad-i32.syntran', 7, 11, 18), &
			diag_loc_ok(get_diags_file(P//'E2-bad-i64.syntran'), &
				EC_BAD_I64, P//'E2-bad-i64.syntran', 10, 12, 26), &
			diag_loc_ok(get_diags_file(P//'E3-bad-hex32.syntran'), &
				EC_BAD_HEX32, P//'E3-bad-hex32.syntran', 8, 9, 11), &
			diag_loc_ok(get_diags_file(P//'E4-bad-hex64.syntran'), &
				EC_BAD_HEX64, P//'E4-bad-hex64.syntran', 9, 9, 19), &
			diag_loc_ok(get_diags_file(P//'E5-bad-oct32.syntran'), &
				EC_BAD_OCT32, P//'E5-bad-oct32.syntran', 6, 9, 13), &
			diag_loc_ok(get_diags_file(P//'E6-bad-oct64.syntran'), &
				EC_BAD_OCT64, P//'E6-bad-oct64.syntran', 10, 9, 24), &
			diag_loc_ok(get_diags_file(P//'E7-bad-bin32.syntran'), &
				EC_BAD_BIN32, P//'E7-bad-bin32.syntran', 7, 10, 35), &
			diag_loc_ok(get_diags_file(P//'E8-bad-bin64.syntran'), &
				EC_BAD_BIN64, P//'E8-bad-bin64.syntran', 10, 10, 67), &
			diag_loc_ok(get_diags_file(P//'E9-bad-expr.syntran'), &
				EC_BAD_EXPR, P//'E9-bad-expr.syntran', 7, 1, 6), &
			diag_loc_ok(get_diags_file(P//'E10-unterminated-str.syntran'), &
				EC_UNTERMINATED_STR, P//'E10-unterminated-str.syntran', 8, 9, 25), &
			diag_loc_ok(get_diags_file(P//'E11-unterminated-raw-str.syntran'), &
				EC_UNTERMINATED_RAW_STR, P//'E11-unterminated-raw-str.syntran', 8, 9, 30), &
			diag_loc_ok(get_diags_file(P//'E12-array-struct-slice.syntran'), &
				EC_ARRAY_STRUCT_SLICE, P//'E12-array-struct-slice.syntran', 10, 16, 5), &
			diag_count_code(get_diags_file(P//'E12-array-struct-slice.syntran'), &
				EC_ARRAY_STRUCT_SLICE) == 1, &
			diag_loc_ok(get_diags_file(P//'E14-non-int-subscript.syntran'), &
				EC_NON_INT_SUBSCRIPT, P//'E14-non-int-subscript.syntran', 5, 11, 3), &
			diag_count_code(get_diags_file(P//'E14-non-int-subscript.syntran'), &
				EC_NON_INT_SUBSCRIPT) == 1, &
			diag_loc_ok(get_diags_file(P//'E15-bad-f32.syntran'), &
				EC_BAD_F32, P//'E15-bad-f32.syntran', 7, 9, 11), &
			diag_loc_ok(get_diags_file(P//'E16-bad-f64.syntran'), &
				EC_BAD_F64, P//'E16-bad-f64.syntran', 10, 9, 11), &
			diag_loc_ok(get_diags_file(P//'E17-bad-type.syntran'), &
				EC_BAD_TYPE, P//'E17-bad-type.syntran', 4, 9, 4), &
			diag_loc_ok(get_diags_file(P//'E18-bad-type-suffix.syntran'), &
				EC_BAD_TYPE_SUFFIX, P//'E18-bad-type-suffix.syntran', 8, 11, 3), &
			diag_loc_ok(get_diags_file(P//'E19-unexpected-char.syntran'), &
				EC_UNEXPECTED_CHAR, P//'E19-unexpected-char.syntran', 7, 1, 1), &
			diag_loc_ok(get_diags_file(P//'E20-unexpected-token.syntran'), &
				EC_UNEXPECTED_TOKEN, P//'E20-unexpected-token.syntran', 6, 9, 1), &
			diag_loc_ok(get_diags_file(P//'E21-void-assign.syntran'), &
				EC_VOID_ASSIGN, P//'E21-void-assign.syntran', 9, 1, 11), &
			diag_loc_ok(get_diags_file(P//'E22-redeclare-var.syntran'), &
				EC_REDECLARE_VAR, P//'E22-redeclare-var.syntran', 6, 5, 1), &
			diag_loc_ok(get_diags_file(P//'E23-redeclare-mem.syntran'), &
				EC_REDECLARE_MEM, P//'E23-redeclare-mem.syntran', 7, 2, 7), &
			diag_loc_ok(get_diags_file(P//'E24-redeclare-fn.syntran'), &
				EC_REDECLARE_FN, P//'E24-redeclare-fn.syntran', 9, 4, 1), &
			diag_loc_ok(get_diags_file(P//'E25-redeclare-intr-fn.syntran'), &
				EC_REDECLARE_INTR_FN, P//'E25-redeclare-intr-fn.syntran', 4, 4, 3), &
			diag_loc_ok(get_diags_file(P//'E26-redeclare-struct.syntran'), &
				EC_REDECLARE_STRUCT, P//'E26-redeclare-struct.syntran', 9, 8, 1), &
			diag_loc_ok(get_diags_file(P//'E27-redeclare-primitive.syntran'), &
				EC_REDECLARE_PRIMITIVE, P//'E27-redeclare-primitive.syntran', 4, 8, 3), &
			diag_loc_ok(get_diags_file(P//'E28-undeclare-var.syntran'), &
				EC_UNDECLARE_VAR, P//'E28-undeclare-var.syntran', 6, 9, 15), &
			diag_loc_ok(get_diags_file(P//'E29-undeclare-fn.syntran'), &
				EC_UNDECLARE_FN, P//'E29-undeclare-fn.syntran', 6, 1, 14), &
			diag_loc_ok(get_diags_file(P//'E30-std-only-fn.syntran'), &
				EC_STD_ONLY_FN, P//'E30-std-only-fn.syntran', 4, 9, 7), &
			diag_loc_ok(get_diags_file(P//'E31-no-return.syntran'), &
				EC_NO_RETURN, P//'E31-no-return.syntran', 4, 1, 4), &
			diag_loc_ok(get_diags_file(P//'E32-missing-return.syntran'), &
				EC_MISSING_RETURN, P//'E32-missing-return.syntran', 4, 1, 4), &
			diag_loc_ok(get_diags_file(P//'E33-bad-arg-count.syntran'), &
				EC_BAD_ARG_COUNT, P//'E33-bad-arg-count.syntran', 5, 12, 6), &
			diag_loc_ok(get_diags_file(P//'E34-too-few-args.syntran'), &
				EC_TOO_FEW_ARGS, P//'E34-too-few-args.syntran', 5, 12, 3), &
			diag_loc_ok(get_diags_file(P//'E35-too-many-args.syntran'), &
				EC_TOO_MANY_ARGS, P//'E35-too-many-args.syntran', 6, 13, 9), &
			diag_loc_ok(get_diags_file(P//'E36-bad-sub-count.syntran'), &
				EC_BAD_SUB_COUNT, P//'E36-bad-sub-count.syntran', 5, 14, 2), &
			diag_count_code(get_diags_file(P//'E36-bad-sub-count.syntran'), &
				EC_BAD_SUB_COUNT) == 1, &
			diag_loc_ok(get_diags_file(P//'E37-bad-sub-rank.syntran'), &
				EC_BAD_SUB_RANK, P//'E37-bad-sub-rank.syntran', 6, 11, 4), &
			diag_count_code(get_diags_file(P//'E37-bad-sub-rank.syntran'), &
				EC_BAD_SUB_RANK) == 1, &
			diag_loc_ok(get_diags_file(P//'E38-empty-step.syntran'), &
				EC_EMPTY_STEP, P//'E38-empty-step.syntran', 5, 12, 1), &
			diag_count_code(get_diags_file(P//'E38-empty-step.syntran'), &
				EC_EMPTY_STEP) == 1, &
			diag_loc_ok(get_diags_file(P//'E39-scalar-subscript.syntran'), &
				EC_SCALAR_SUBSCRIPT, P//'E39-scalar-subscript.syntran', 5, 11, 2), &
			diag_count_code(get_diags_file(P//'E39-scalar-subscript.syntran'), &
				EC_SCALAR_SUBSCRIPT) == 1, &
			diag_loc_ok(get_diags_file(P//'E40-bad-cat-rank.syntran'), &
				EC_BAD_CAT_RANK, P//'E40-bad-cat-rank.syntran', 6, 13, 1), &
			diag_count_code(get_diags_file(P//'E40-bad-cat-rank.syntran'), &
				EC_BAD_CAT_RANK) == 1, &
			diag_loc_ok(get_diags_file(P//'E41-bad-ret-type.syntran'), &
				EC_BAD_RET_TYPE, P//'E41-bad-ret-type.syntran', 6, 9, 3), &
			diag_loc_ok(get_diags_file(P//'E42-bad-arg-type.syntran'), &
				EC_BAD_ARG_TYPE, P//'E42-bad-arg-type.syntran', 10, 11, 3), &
			diag_loc_ok(get_diags_file(P//'E43-bad-arg-val.syntran'), &
				EC_BAD_ARG_VAL, P//'E43-bad-arg-val.syntran', 9, 3, 1), &
			diag_loc_ok(get_diags_file(P//'E44-bad-arg-ref.syntran'), &
				EC_BAD_ARG_REF, P//'E44-bad-arg-ref.syntran', 10, 3, 2), &
			diag_loc_ok(get_diags_file(P//'E45-non-name-ref.syntran'), &
				EC_NON_NAME_REF, P//'E45-non-name-ref.syntran', 9, 3, 9), &
			diag_loc_ok(get_diags_file(P//'E46-sub-ref.syntran'), &
				EC_SUB_REF, P//'E46-sub-ref.syntran', 10, 3, 6), &
			diag_loc_ok(get_diags_file(P//'E48-binary-types.syntran'), &
				EC_BINARY_TYPES, P//'E48-binary-types.syntran', 5, 11, 1), &
			diag_loc_ok(get_diags_file(P//'E49-binary-ranks.syntran'), &
				EC_BINARY_RANKS, P//'E49-binary-ranks.syntran', 6, 11, 1), &
			diag_loc_ok(get_diags_file(P//'E50-unary-types.syntran'), &
				EC_UNARY_TYPES, P//'E50-unary-types.syntran', 5, 9, 1), &
			! Type diagnostics name types the way the user writes them, not by
			! internal kind name like `array_type`/`str_type`
			diag_has_text(get_diags('let a = [1,2]; let b = a * "x";'), &
				'for types [i32; :] and str'), &
			.not. diag_has_text(get_diags('let a = [1,2]; let b = a * "x";'), &
				'array_type'), &
			.not. diag_has_text(get_diags('let a = [1,2]; let b = a * "x";'), &
				'str_type'), &
			diag_has_text(get_diags('let s = -"x";'), 'for type str'), &
			.not. diag_has_text(get_diags('let s = -"x";'), 'str_type'), &
			diag_has_text(get_diags_file(P//'E107-bad-switch-type.syntran'), &
				'has type Point, which cannot be matched'), &
			diag_has_text(get_diags_file(P//'E108-bad-case-type.syntran'), &
				'has type str, which cannot be compared to the switch subject''s type i32'), &
			.not. diag_has_text(get_diags_file(P//'E108-bad-case-type.syntran'), &
				'str_type'), &
			diag_has_text(get_diags_file(P//'E110-bad-case-range-type.syntran'), &
				'has type str, which cannot be ordered against the switch subject''s type i32'), &
			diag_loc_ok(get_diags_file(P//'E51-non-array-loop.syntran'), &
				EC_NON_ARRAY_LOOP, P//'E51-non-array-loop.syntran', 5, 10, 1), &
			diag_loc_ok(get_diags_file(P//'E52-non-bool-condition.syntran'), &
				EC_NON_BOOL_CONDITION, P//'E52-non-bool-condition.syntran', 5, 4, 1), &
			diag_loc_ok(get_diags_file(P//'E53-non-float-len-range.syntran'), &
				EC_NON_FLOAT_LEN_RANGE, P//'E53-non-float-len-range.syntran', 4, 10, 1), &
			diag_loc_ok(get_diags_file(P//'E54-non-int-len.syntran'), &
				EC_NON_INT_LEN, P//'E54-non-int-len.syntran', 4, 20, 3), &
			diag_loc_ok(get_diags_file(P//'E55-bound-type-mismatch.syntran'), &
				EC_BOUND_TYPE_MISMATCH, P//'E55-bound-type-mismatch.syntran', 4, 10, 6), &
			diag_loc_ok(get_diags_file(P//'E56-non-num-range.syntran'), &
				EC_NON_NUM_RANGE, P//'E56-non-num-range.syntran', 4, 10, 8), &
			diag_loc_ok(get_diags_file(P//'E57-non-sca-val.syntran'), &
				EC_NON_SCA_VAL, P//'E57-non-sca-val.syntran', 5, 10, 1), &
			diag_loc_ok(get_diags_file(P//'E58-non-int-range.syntran'), &
				EC_NON_INT_RANGE, P//'E58-non-int-range.syntran', 4, 15, 3), &
			diag_loc_ok(get_diags_file(P//'E59-het-array.syntran'), &
				EC_HET_ARRAY, P//'E59-het-array.syntran', 5, 13, 3), &
			diag_loc_ok(get_diags_file(P//'E60-unset-member.syntran'), &
				EC_UNSET_MEMBER, P//'E60-unset-member.syntran', 10, 9, 1), &
			diag_loc_ok(get_diags_file(P//'E61-reset-member.syntran'), &
				EC_RESET_MEMBER, P//'E61-reset-member.syntran', 10, 18, 1), &
			diag_loc_ok(get_diags_file(P//'E62-non-struct-dot.syntran'), &
				EC_NON_STRUCT_DOT, P//'E62-non-struct-dot.syntran', 5, 9, 2), &
			diag_loc_ok(get_diags_file(P//'E63-bad-member-name.syntran'), &
				EC_BAD_MEMBER_NAME, P//'E63-bad-member-name.syntran', 11, 11, 1), &
			diag_count_code(get_diags_file(P//'E63-bad-member-name.syntran'), &
				EC_BAD_MEMBER_NAME) == 1, &
			diag_loc_ok(get_diags_file(P//'E64-bad-member-name-short.syntran'), &
				EC_BAD_MEMBER_NAME_SHORT, P//'E64-bad-member-name-short.syntran', 10, 11, 1), &
			diag_loc_ok(get_diags_file(P//'E65-bad-member-type.syntran'), &
				EC_BAD_MEMBER_TYPE, P//'E65-bad-member-type.syntran', 9, 15, 3), &
			diag_loc_ok(get_diags_file(P//'E66-inc-404.syntran'), &
				EC_INC_404, P//'E66-inc-404.syntran', 6, 10, 28), &
			! EC_INC_READ (E67) excluded -- see note above
			diag_loc_ok(get_diags_file(P//'E68-mod-404.syntran'), &
				EC_MOD_404, P//'E68-mod-404.syntran', 4, 5, 22), &
			! EC_MOD_READ (E69) excluded -- see note above
			! E70: location is in the imported module that closes the cycle
			diag_loc_ok(get_diags_file(P//'E70-circular-import.syntran'), &
				EC_CIRCULAR_IMPORT, P//'circular_b.syntran', 1, 5, 10), &
			diag_loc_ok(get_diags_file(P//'E71-duplicate-import.syntran'), &
				EC_DUPLICATE_IMPORT, P//'E71-duplicate-import.syntran', 5, 5, 5), &
			diag_loc_ok(get_diags_file(P//'E72-mod-hyphen.syntran'), &
				EC_MOD_HYPHEN, P//'E72-mod-hyphen.syntran', 4, 5, 3), &
			diag_loc_ok(get_diags_file(P//'E73-mod-keyword.syntran'), &
				EC_MOD_KEYWORD, P//'E73-mod-keyword.syntran', 4, 5, 3), &
			diag_loc_ok(get_diags_file(P//'E74-mod-reserved-std.syntran'), &
				EC_MOD_RESERVED_STD, P//'E74-mod-reserved-std.syntran', 4, 5, 3), &
			diag_loc_ok(get_diags_file(P//'E75-mod-space.syntran'), &
				EC_MOD_SPACE, P//'E75-mod-space.syntran', 4, 5, 3), &
			diag_loc_ok(get_diags_file(P//'E76-alias-keyword.syntran'), &
				EC_ALIAS_KEYWORD, P//'E76-alias-keyword.syntran', 4, 12, 3), &
			diag_loc_ok(get_diags_file(P//'E77-alias-reserved-std.syntran'), &
				EC_ALIAS_RESERVED_STD, P//'E77-alias-reserved-std.syntran', 4, 12, 3), &
			diag_loc_ok(get_diags_file(P//'E78-alias-hyphen.syntran'), &
				EC_ALIAS_HYPHEN, P//'E78-alias-hyphen.syntran', 4, 12, 2), &
			diag_loc_ok(get_diags_file(P//'E79-alias-space.syntran'), &
				EC_ALIAS_SPACE, P//'E79-alias-space.syntran', 4, 12, 1), &
			diag_loc_ok(get_diags_file(P//'E80-alias-with-doublecolon.syntran'), &
				EC_ALIAS_WITH_DOUBLECOLON, P//'E80-alias-with-doublecolon.syntran', 4, 5, 3), &
			diag_loc_ok(get_diags_file(P//'E82-immutable-var.syntran'), &
				EC_IMMUTABLE_VAR, P//'E82-immutable-var.syntran', 4, 6, 2), &
			diag_loc_ok(get_diags_file(P//'E83-const-assign.syntran'), &
				EC_CONST_ASSIGN, P//'E83-const-assign.syntran', 5, 1, 1), &
			diag_loc_ok(get_diags_file(P//'E84-mutable-method-on-temp.syntran'), &
				EC_MUTABLE_METHOD_ON_TEMP, P//'E84-mutable-method-on-temp.syntran', 21, 9, 3), &
			diag_count_code(get_diags_file(P//'E84-mutable-method-on-temp.syntran'), &
				EC_MUTABLE_METHOD_ON_TEMP) == 1, &
			diag_loc_ok(get_diags_file(P//'E85-member-method-clash.syntran'), &
				EC_MEMBER_METHOD_CLASH, P//'E85-member-method-clash.syntran', 8, 5, 3), &
			diag_count_code(get_diags_file(P//'E85-member-method-clash.syntran'), &
				EC_MEMBER_METHOD_CLASH) == 1, &
			! E86 is detected while parsing the imported module, so its
			! location is inside e86_mod_return.syntran instead of the
			! E86-module-return.syntran entry file (same pattern as E70 above)
			diag_loc_ok(get_diags_file(P//'E86-module-return.syntran'), &
				EC_MODULE_RETURN, P//'e86_mod_return.syntran', 8, 2, 6), &
			diag_count_code(get_diags_file(P//'E86-module-return.syntran'), &
				EC_MODULE_RETURN) == 1, &
			diag_loc_ok(get_diags_file(P//'E87-fn-ptr-unsupported.syntran'), &
				EC_FN_PTR_UNSUPPORTED, P//'E87-fn-ptr-unsupported.syntran', 4, 9, 7), &
			diag_count_code(get_diags_file(P//'E87-fn-ptr-unsupported.syntran'), &
				EC_FN_PTR_UNSUPPORTED) == 1, &
			diag_loc_ok(get_diags_file(P//'E88-not-callable.syntran'), &
				EC_NOT_CALLABLE, P//'E88-not-callable.syntran', 5, 1, 1), &
			diag_count_code(get_diags_file(P//'E88-not-callable.syntran'), &
				EC_NOT_CALLABLE) == 1, &
			diag_loc_ok(get_diags_file(P//'E89-fn-ptr-array.syntran'), &
				EC_FN_PTR_ARRAY, P//'E89-fn-ptr-array.syntran', 9, 10, 3), &
			diag_count_code(get_diags_file(P//'E89-fn-ptr-array.syntran'), &
				EC_FN_PTR_ARRAY) == 1, &
			diag_loc_ok(get_diags_file(P//'E91-void-arg.syntran'), &
				EC_VOID_ARG, P//'E91-void-arg.syntran', 9, 9, 3), &
			diag_count_code(get_diags_file(P//'E91-void-arg.syntran'), &
				EC_VOID_ARG) == 1, &
			diag_loc_ok(get_diags_file(P//'E92-redeclare-enum.syntran'), &
				EC_REDECLARE_ENUM, P//'E92-redeclare-enum.syntran', 10, 6, 3), &
			diag_count_code(get_diags_file(P//'E92-redeclare-enum.syntran'), &
				EC_REDECLARE_ENUM) == 1, &
			diag_loc_ok(get_diags_file(P//'E93-redeclare-variant.syntran'), &
				EC_REDECLARE_VARIANT, P//'E93-redeclare-variant.syntran', 7, 2, 6), &
			diag_count_code(get_diags_file(P//'E93-redeclare-variant.syntran'), &
				EC_REDECLARE_VARIANT) == 1, &
			diag_loc_ok(get_diags_file(P//'E94-unknown-variant.syntran'), &
				EC_UNKNOWN_VARIANT, P//'E94-unknown-variant.syntran', 10, 13, 4), &
			diag_count_code(get_diags_file(P//'E94-unknown-variant.syntran'), &
				EC_UNKNOWN_VARIANT) == 1, &
			diag_loc_ok(get_diags_file(P//'E95-duplicate-enum-value.syntran'), &
				EC_DUPLICATE_ENUM_VALUE, P//'E95-duplicate-enum-value.syntran', 14, 2, 4), &
			diag_count_code(get_diags_file(P//'E95-duplicate-enum-value.syntran'), &
				EC_DUPLICATE_ENUM_VALUE) == 1, &
			diag_loc_ok(get_diags_file(P//'E96-enum-cast-range.syntran'), &
				EC_ENUM_CAST_RANGE, P//'E96-enum-cast-range.syntran', 11, 13, 2), &
			diag_count_code(get_diags_file(P//'E96-enum-cast-range.syntran'), &
				EC_ENUM_CAST_RANGE) == 1, &
			diag_loc_ok(get_diags_file(P//'E97-enum-index.syntran'), &
				EC_ENUM_INDEX, P//'E97-enum-index.syntran', 13, 2, 3), &
			diag_count_code(get_diags_file(P//'E97-enum-index.syntran'), &
				EC_ENUM_INDEX) == 1, &
			diag_loc_ok(get_diags_file(P//'E98-var-type-clash.syntran'), &
				EC_VAR_TYPE_CLASH, P//'E98-var-type-clash.syntran', 15, 2, 4), &
			diag_count_code(get_diags_file(P//'E98-var-type-clash.syntran'), &
				EC_VAR_TYPE_CLASH) == 1, &
			diag_loc_ok(get_diags_file(P//'E99-enum-name-value.syntran'), &
				EC_ENUM_NAME_VALUE, P//'E99-enum-name-value.syntran', 15, 2, 3), &
			diag_count_code(get_diags_file(P//'E99-enum-name-value.syntran'), &
				EC_ENUM_NAME_VALUE) == 1, &
			diag_loc_ok(get_diags_file(P//'E100-bad-file-member.syntran'), &
				EC_BAD_FILE_MEMBER, P//'E100-bad-file-member.syntran', 6, 11, 5), &
			diag_count_code(get_diags_file(P//'E100-bad-file-member.syntran'), &
				EC_BAD_FILE_MEMBER) == 1, &
			diag_loc_ok(get_diags_file(P//'E101-readonly-file-member.syntran'), &
				EC_READONLY_FILE_MEMBER, P//'E101-readonly-file-member.syntran', 6, 3, 3), &
			diag_count_code(get_diags_file(P//'E101-readonly-file-member.syntran'), &
				EC_READONLY_FILE_MEMBER) == 1, &
			diag_loc_ok(get_diags_file(P//'E102-expl-array-size.syntran'), &
				EC_EXPL_ARRAY_SIZE, P//'E102-expl-array-size.syntran', 9, 2, 4), &
			diag_count_code(get_diags_file(P//'E102-expl-array-size.syntran'), &
				EC_EXPL_ARRAY_SIZE) == 1, &
			diag_loc_ok(get_diags_file(P//'E103-non-int-size.syntran'), &
				EC_NON_INT_SIZE, P//'E103-non-int-size.syntran', 5, 8, 3), &
			diag_count_code(get_diags_file(P//'E103-non-int-size.syntran'), &
				EC_NON_INT_SIZE) == 1, &
			diag_loc_ok(get_diags_file(P//'E104-float-int-suffix.syntran'), &
				EC_FLOAT_INT_SUFFIX, P//'E104-float-int-suffix.syntran', 8, 11, 7), &
			diag_count_code(get_diags_file(P//'E104-float-int-suffix.syntran'), &
				EC_FLOAT_INT_SUFFIX) == 1, &
			diag_loc_ok(get_diags_file(P//'E105-ref-type.syntran'), &
				EC_REF_TYPE, P//'E105-ref-type.syntran', 5, 15, 1), &
			diag_count_code(get_diags_file(P//'E105-ref-type.syntran'), &
				EC_REF_TYPE) == 1, &
			diag_loc_ok(get_diags_file(P//'E106-missing-fn-kw.syntran'), &
				EC_MISSING_FN_KW, P//'E106-missing-fn-kw.syntran', 6, 1, 3), &
			diag_count_code(get_diags_file(P//'E106-missing-fn-kw.syntran'), &
				EC_MISSING_FN_KW) == 1, &
			diag_loc_ok(get_diags_file(P//'E107-bad-switch-type.syntran'), &
				EC_BAD_SWITCH_TYPE, P//'E107-bad-switch-type.syntran', 21, 8, 6), &
			diag_count_code(get_diags_file(P//'E107-bad-switch-type.syntran'), &
				EC_BAD_SWITCH_TYPE) == 1, &
			diag_loc_ok(get_diags_file(P//'E108-bad-case-type.syntran'), &
				EC_BAD_CASE_TYPE, P//'E108-bad-case-type.syntran', 8, 7, 5), &
			diag_count_code(get_diags_file(P//'E108-bad-case-type.syntran'), &
				EC_BAD_CASE_TYPE) == 1, &
			diag_loc_ok(get_diags_file(P//'E109-dup-default.syntran'), &
				EC_DUP_DEFAULT, P//'E109-dup-default.syntran', 12, 2, 7), &
			diag_count_code(get_diags_file(P//'E109-dup-default.syntran'), &
				EC_DUP_DEFAULT) == 1, &
			diag_loc_ok(get_diags_file(P//'E110-bad-case-range-type.syntran'), &
				EC_BAD_CASE_RANGE_TYPE, P//'E110-bad-case-range-type.syntran', 8, 9, 3), &
			diag_count_code(get_diags_file(P//'E110-bad-case-range-type.syntran'), &
				EC_BAD_CASE_RANGE_TYPE) == 1, &
			diag_loc_ok(get_diags_file(P//'E111-compound-substr.syntran'), &
				EC_COMPOUND_SUBSTR, P//'E111-compound-substr.syntran', 8, 9, 1), &
			diag_count_code(get_diags_file(P//'E111-compound-substr.syntran'), &
				EC_COMPOUND_SUBSTR) == 1, &
			diag_loc_ok(get_diags_file(P//'E112-fn-missing-parens.syntran'), &
				EC_FN_MISSING_PARENS, P//'E112-fn-missing-parens.syntran', 11, 2, 5), &
			diag_count_code(get_diags_file(P//'E112-fn-missing-parens.syntran'), &
				EC_FN_MISSING_PARENS) == 1, &
			diag_loc_ok(get_diags_file(P//'E113-missing-let-equals.syntran'), &
				EC_MISSING_LET_EQUALS, P//'E113-missing-let-equals.syntran', 6, 13, 1), &
			diag_count_code(get_diags_file(P//'E113-missing-let-equals.syntran'), &
				EC_MISSING_LET_EQUALS) == 1, &
			diag_loc_ok(get_diags_file(P//'E114-missing-let-name.syntran'), &
				EC_MISSING_LET_NAME, P//'E114-missing-let-name.syntran', 7, 6, 1), &
			diag_count_code(get_diags_file(P//'E114-missing-let-name.syntran'), &
				EC_MISSING_LET_NAME) == 1, &
			diag_loc_ok(get_diags_transpile_file(P//'E115-transpile-unsupported.syntran'), &
				EC_TRANSPILE_UNSUPPORTED, P//'E115-transpile-unsupported.syntran', 9, 15, 6), &
			diag_loc_ok(get_diags_file(P//'E116-ref-alias.syntran'), &
				EC_REF_ALIAS, P//'E116-ref-alias.syntran', 15, 11, 1), &
			diag_count_code(get_diags_file(P//'E116-ref-alias.syntran'), &
				EC_REF_ALIAS) == 1, &
			diag_loc_ok(get_diags_file(P//'E117-format-not-literal.syntran'), &
				EC_FORMAT_NOT_LITERAL, P//'E117-format-not-literal.syntran', 9, 21, 4), &
			diag_loc_ok(get_diags_file(P//'E118-bad-format.syntran'), &
				EC_BAD_FORMAT, P//'E118-bad-format.syntran', 8, 21, 21), &
			diag_loc_ok(get_diags_file(P//'E119-format-type.syntran'), &
				EC_FORMAT_TYPE, P//'E119-format-type.syntran', 6, 42, 11), &
			diag_loc_ok(get_diags_file(P//'E120-format-count.syntran'), &
				EC_FORMAT_COUNT, P//'E120-format-count.syntran', 7, 20, 22), &
			diag_loc_ok(get_diags_file(P//'E121-reshape-shape-lit.syntran'), &
				EC_RESHAPE_SHAPE_LIT, P//'E121-reshape-shape-lit.syntran', 7, 26, 5), &
			diag_loc_ok(get_diags_file(P//'E122-std-unknown-name.syntran'), &
				EC_STD_UNKNOWN_NAME, P//'E122-std-unknown-name.syntran', 6, 10, 6), &
			diag_loc_ok(get_diags_file(P//'E123-mod-import-name.syntran'), &
				EC_MOD_IMPORT_NAME, P//'E123-mod-import-name.syntran', 6, 12, 6), &
			diag_loc_ok(get_diags_file(P//'E124-file-array.syntran'), &
				EC_FILE_ARRAY, P//'E124-file-array.syntran', 6, 14, 2), &
			diag_loc_ok(get_diags_file(P//'E125-typed-array-size.syntran'), &
				EC_TYPED_ARRAY_SIZE, P//'E125-typed-array-size.syntran', 7, 20, 1), &
			diag_loc_ok(get_diags_file(P//'E126-infinite-struct.syntran'), &
				EC_INFINITE_STRUCT, P//'E126-infinite-struct.syntran', 8, 2, 4), &
			diag_loc_ok(get_diags_file(P//'E127-bad-optional.syntran'), &
				EC_BAD_OPTIONAL, P//'E127-bad-optional.syntran', 7, 7, 4), &
			diag_loc_ok(get_diags_file(P//'E128-null-array.syntran'), &
				EC_NULL_ARRAY, P//'E128-null-array.syntran', 6, 14, 4), &
			diag_loc_ok(get_diags_file(P//'E129-untyped-null.syntran'), &
				EC_UNTYPED_NULL, P//'E129-untyped-null.syntran', 9, 1, 18), &
			diag_loc_ok(get_diags_file(P//'E131-move-not-variable.syntran'), &
				EC_MOVE_NOT_VAR, P//'E131-move-not-variable.syntran', 9, 20, 6), &
			diag_loc_ok(get_diags_file(P//'E132-break-outside-loop.syntran'), &
				EC_BREAK_OUTSIDE_LOOP, P//'E132-break-outside-loop.syntran', 14, 3, 5), &
			diag_loc_ok(get_diags_file(P//'E133-if-expr-no-else.syntran'), &
				EC_IF_EXPR_NO_ELSE, P//'E133-if-expr-no-else.syntran', 7, 10, 2), &
			diag_loc_ok(get_diags_file(P//'E134-if-expr-types.syntran'), &
				EC_IF_EXPR_TYPES, P//'E134-if-expr-types.syntran', 6, 36, 5), &
			diag_loc_ok(get_diags_file(P//'E135-name-of-not-name.syntran'), &
				EC_NAME_OF_NOT_NAME, P//'E135-name-of-not-name.syntran', 8, 23, 9), &
			diag_loc_ok(get_diags_file(P//'E136-type-of-let.syntran'), &
				EC_TYPE_OF_LET, P//'E136-type-of-let.syntran', 7, 23, 19), &

			! The source is the exact bytes of the file, so a CRLF reaches the
			! lexer, and it's one line end, not two.  A lone CR is still one.  The
			! source is built here, because git may change the line ends of a file
			diag_loc_ok(get_diags('let a = 1;'//carriage_return//line_feed &
				//'let b = ;'//carriage_return//line_feed), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 2, 9, 1), &
			diag_loc_ok(get_diags('let a = 1;'//carriage_return//line_feed//line_feed &
				//'let c = 3;'//carriage_return//'let b = ;'), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 4, 9, 1), &

			! The last line has no line feed
			diag_loc_ok(get_diags('let a = 1;'//line_feed//'let b = ;'), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 2, 9, 1), &

			! A missing `;` is reported right after the last token of the
			! unfinished line, not on the token that starts a later line.  At
			! the end of the input it is already there
			diag_loc_ok(get_diags('let x = 0'), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 1, 10, 1), &
			diag_loc_ok(get_diags('let x = 0'//line_feed//line_feed), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 1, 10, 1), &
			diag_loc_ok(get_diags('let x = 0'//line_feed//'let y = 1;'), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 1, 10, 1), &
			diag_loc_ok(get_diags('let x = 0'//carriage_return//line_feed//'let y = 1;'), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 1, 10, 1), &
			diag_loc_ok(get_diags('let x = "hi"'//line_feed//'let y = 1;'), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 1, 13, 1), &
			diag_loc_ok(get_diags('fn f() {'//line_feed//tab//'let x = 0'//line_feed//'}'), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 2, 11, 1), &

			! No move when the offending token is on the same line
			diag_loc_ok(get_diags('let x = 0 1;'), &
				EC_UNEXPECTED_TOKEN, '<stdin>', 1, 11, 1) &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_error_locations

!===============================================================================

subroutine unit_test_dir_unreadable_errors(npass, nfail)

	! Companion to unit_test_error_codes() and unit_test_error_locations()
	! above.  EC_INC_READ (E67) and EC_MOD_READ (E69) fire when #include()/use
	! references a path that exists but cannot be read -- reproduced here by
	! pointing at a directory instead of a file.  open()/read() error behavior
	! on a directory isn't portable across compiler runtimes (gfortran errors
	! immediately; ifx has been observed to silently succeed with empty
	! content instead), so this test only runs under gfortran.  See
	! compiler.f90 for how fort_compiler is detected

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'unreadable dir errors'

	! Dummy source path used only so module resolution (which derives a
	! search dir from src_file) works.  The file itself need not exist
	character(len = *), parameter :: ERRSRC = &
		'src/tests/test-src/errors/_diag.syntran'
	character(len = *), parameter :: P = 'src/tests/test-src/errors/'

	logical, allocatable :: tests(:)

	if (fort_compiler /= 'gfortran') then
		write(*,*) 'Skipping '//label//' (gfortran only) ...'
		return
	end if

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			diag_has_code(get_diags('#include(".");'), EC_INC_READ), &
			diag_has_code(get_diags('use dir_mod;', ERRSRC), EC_MOD_READ), &
			diag_loc_ok(get_diags_file(P//'E67-inc-read.syntran'), &
				EC_INC_READ, P//'E67-inc-read.syntran', 6, 10, 3), &
			diag_loc_ok(get_diags_file(P//'E69-mod-read.syntran'), &
				EC_MOD_READ, P//'E69-mod-read.syntran', 5, 5, 7) &
		]
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_dir_unreadable_errors

!===============================================================================

subroutine unit_test_fuzz_regressions(npass, nfail)

	! Inputs that utils/fuzz.c found to crash the interpreter (a Fortran runtime
	! error, a signal, or `Fatal error`) instead of stopping with a coded
	! diagnostic.  The contract is that any input either runs or reports an
	! E##/R## code, so each row only needs to see the code and get back at all.
	!
	! The bad programs live in test-src/errors/fuzz-*.syntran, which keeps them
	! out of the transpile/native test scripts (they skip errors/)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'fuzz regressions'
	character(len = *), parameter :: P = 'src/tests/test-src/errors/'

	logical, allocatable :: tests(:)

	type(string_vector_t) :: diags_empty, diags_comment, diags_ws, diags_radix, diags_compound, &
		diags_unif, diags_shadow, diags_stale, diags_stale2, diags_arr_assign, &
		diags_fn_shadow, diags_deep_list, diags_scoped

	write(*,*) 'Unit testing '//label//' ...'

	! An empty program is valid, and used to compile an uninitialized node
	diags_empty   = get_diags('')
	diags_comment = get_diags('// just a comment')
	diags_ws      = get_diags('  '//char(10)//char(10))
	diags_radix    = get_diags('let x = 0x_1F; let y = 0o17; let z = 0b_101; let w = 0xff;')
	diags_compound = get_diags('let a = [1]; a += 1; a += [2]; let i = 0; i += 1;')
	diags_unif     = get_diags('let r = [0; 2]; let m = [1; 2, 3]; let e = [0; 0];')
	diags_shadow   = get_diags('let count = 5; let n = count; let count2 = count + 1;')
	diags_stale    = get_diags('let a = [0]; for i in [0] { } let q = [0];')
	diags_stale2   = get_diags('let a = [0]; for i in [0, 1] { let r = [1, 2]; }')
	diags_arr_assign = get_diags( &
		'let f = [0]; f = [1, 2]; f = 7; let g = [1.0]; g = [2.0, 3.0]; let h = [1''i64]; h = [2];')
	diags_fn_shadow = get_diags('fn sq(x: i32): i32 { return x * x; } let sq = sq;')
	diags_deep_list = get_diags_file(P//'fuzz-deep-list.syntran')
	diags_scoped    = get_diags('let c = true; if c let x = 1; else let x = 2;')

	tests = &
		[   &
			diags_empty%len_   == 0, &
			diags_comment%len_ == 0, &
			diags_ws%len_      == 0, &

			! parse_dot() didn't set the member's name before parse_subscripts()
			! read it for E36
			diag_loc_ok(get_diags_file(P//'fuzz-struct-member-sub-count.syntran'), &
				EC_BAD_SUB_COUNT, P//'fuzz-struct-member-sub-count.syntran', 10, 19, 2), &
			diag_count_code(get_diags_file(P//'fuzz-struct-member-sub-count.syntran'), &
				EC_BAD_SUB_COUNT) == 1, &
			diag_has_code(get_diags( &
				'struct C {v: [i32; :],} let c = C{v = [1, 2]}; c.v[0, 0] = 1;'), &
				EC_BAD_SUB_COUNT), &

			! A `+=` with no rhs has no lsubscripts for the E111 check to size
			diag_has_code(get_diags_file(P//'fuzz-compound-no-rhs.syntran'), &
				EC_UNEXPECTED_TOKEN), &

			! Mutually recursive parse procs that weren't `recursive`
			diag_has_code(get_diags_file(P//'fuzz-nested-size.syntran'), &
				EC_UNEXPECTED_TOKEN), &

			! #include operand that isn't a string literal, and the eof case
			diag_has_code(get_diags_file(P//'fuzz-include-eof.syntran'), &
				EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags_file(P//'fuzz-include-not-str.syntran'), &
				EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('#include('), EC_UNEXPECTED_TOKEN), &

			! A `"` as the very last char read and sliced past the end
			diag_loc_ok(get_diags_file(P//'fuzz-include-unterminated.syntran'), &
				EC_UNTERMINATED_STR, P//'fuzz-include-unterminated.syntran', 4, 10, 1), &

			! A closed string ending exactly at the end of the input is not
			! unterminated, it is just missing its `;`
			.not. diag_has_code(get_diags('"a"'), EC_UNTERMINATED_STR), &
			diag_has_code(get_diags('"a"'), EC_UNEXPECTED_TOKEN), &

			! The qualified-name copy of the E111 check also called size() on an
			! lsubscripts that wasn't allocated, for a `::` with no name after
			diag_has_code(get_diags('let s = 1; s :: += 2;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let s = "a"; s :: += "e";'), EC_UNEXPECTED_TOKEN), &

			! A fn declaration with no parens returned without a diagnostic, and
			! the compiler got a kind-0 node
			diag_has_code(get_diags('fn f'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('fn f { }'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('fn f: i32 { return 1; }'), EC_UNEXPECTED_TOKEN), &
			.not. diag_has_code(get_diags('fn f(): i32 { return 1; } println(f());'), &
				EC_UNEXPECTED_TOKEN), &

			! Recovery after a malformed struct left values with no struct name, and
			! call nodes with no receiver
			diag_has_code(get_diags_file(P//'fuzz-struct-no-name.syntran'), &
				EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags_file(P//'fuzz-call-chain-no-recv.syntran'), &
				EC_UNEXPECTED_TOKEN), &

			! A bare `0x`, `0o`, or `0b` has no digits, so it is not a literal.  It
			! used to read past the end of an empty string in rm_leading_zeros().
			! The literals that do have digits are unchanged
			diag_has_code(get_diags('let x = 0x;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let x = 0o;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let x = 0b;'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('0x'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let x = 0x_;'), EC_UNEXPECTED_TOKEN), &
			diags_radix%len_ == 0, &

			! A compound assignment can't make a scalar into an array, same as `=`
			diag_has_code(get_diags('let i = 0; i += [1];'), EC_BINARY_TYPES), &
			diag_has_code(get_diags('let i = 0; i -= [1, 2];'), EC_BINARY_TYPES), &
			diag_has_code(get_diags('let i = 0; i <<= [1];'), EC_BINARY_TYPES), &
			diag_has_code(get_diags('let s = "a"; s += ["b"];'), EC_BINARY_TYPES), &
			diags_compound%len_ == 0, &

			! A uniform array needs a size.  `[0;]` was a rank-0 array, which the
			! VM allocated twice.  Only the empty list is an error
			diag_has_code(get_diags_file(P//'fuzz-unif-no-size.syntran'), &
				EC_UNEXPECTED_TOKEN), &
			diag_count_code(get_diags('let r = [0;];'), EC_UNEXPECTED_TOKEN) == 1, &
			diag_has_code(get_diags('let r = [1, 2;];'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let r = [i32;];'), EC_UNEXPECTED_TOKEN), &
			diags_unif%len_ == 0, &

			! The element of a uniform array isn't a scalar, so the loop var over it
			! has no array to subscript
			diag_has_code(get_diags_file(P//'fuzz-for-unif-of-array.syntran'), &
				EC_NON_SCA_VAL), &

			! A global named after an intrinsic, on its own rhs, resolved to the
			! variable that was being declared in pass 1, and reached the compiler
			diag_has_code(get_diags_file(P//'fuzz-intr-name-self-ref.syntran'), &
				EC_FN_PTR_UNSUPPORTED), &
			diag_has_code(get_diags('let count = count;'), EC_FN_PTR_UNSUPPORTED), &
			diag_has_code(get_diags('let len = len;'), EC_FN_PTR_UNSUPPORTED), &
			diag_has_code(get_diags('let c = 1 + c;'), EC_UNDECLARE_VAR), &
			diag_count_code(get_diags('let c = 1 + c;'), EC_UNDECLARE_VAR) == 1, &
			diags_shadow%len_ == 0, &

			! A unary op on a fn pointer copied its fn_ret onto itself, and freed it
			! twice when it had an array or struct in it
			diag_has_code(get_diags_file(P//'fuzz-unary-fn-ptr.syntran'), &
				EC_UNARY_TYPES), &
			diag_has_code(get_diags( &
				'fn g(): [i32; :] { return [1]; } let y = -g;'), EC_UNARY_TYPES), &
			diag_has_code(get_diags( &
				'fn g(): [i32; :] { return [1]; } let y = !g;'), EC_UNARY_TYPES), &
			diag_has_code(get_diags( &
				'fn g(): [i32; :] { return [1]; } let y = not g;'), EC_UNARY_TYPES), &

			! `a[...` is parsed speculatively as an assignment, then rewound and
			! re-parsed.  An E20 at the end of the input was dropped by the de-dupe
			! in match() on the second try, and the program ran or hit the compiler
			diag_has_code(get_diags_file(P//'fuzz-subscript-eof-e20.syntran'), &
				EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let a = [5]; let b = a[0'), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let a = [5]; let b = a[foo('), EC_UNEXPECTED_TOKEN), &
			diag_has_code(get_diags('let a = [5]; let b = a[0:'), EC_UNEXPECTED_TOKEN), &

			! A dot after a fn-typed member copied its value onto its parent, and
			! freed the fn pointer's return type twice
			diag_has_code(get_diags_file(P//'fuzz-fn-member-dot.syntran'), &
				EC_NON_STRUCT_DOT), &

			! An undeclared name that ends an #include'd file was located in the
			! includer's text, since the current token is already the includer's.
			! The includer's leading blank line made underline() read text(0:0)
			diag_loc_ok(get_diags_file(P//'fuzz-include-eof-name.syntran'), &
				EC_UNDECLARE_VAR, P//'fuzz-include-eof-name-inc.syntran', 1, 1, 1), &

			! A for loop over an explicit array literal copied the stale array of a
			! reused stack slot onto its loop var, so the next array literal
			! allocated an already allocated `val`
			diags_stale%len_ == 0, &
			diags_stale2%len_ == 0, &
			eval('let a = [7]; for i in [1, 2] { } let q = [3, 4]; q[1];') == '4', &

			! `(a = 1)` of a scalar onto an array has the value of the whole array,
			! not the scalar, which made the evaluator hit I2 or read a `left` that
			! was never allocated
			eval('let i = [1, 2]; let b = (i = 7) + 1; all(b == [8, 8]);') == 'true', &
			eval('let i = [1, 2]; all((i = 7) == [7, 7]);') == 'true', &
			eval('let i = [1, 2]; let b = (i = 3) / 2; all(b == [1, 1]);') == 'true', &
			eval('fn f(): bool { let i = [1, 2]; return all((i = 5) == [5, 5]); } f();') == 'true', &
			eval('let i = [1, 2]; i = 3; all(i == [3, 3]);') == 'true', &

			! Whole-array `=` needs element types that agree, like a scalar `=` does.
			! `ints = [true]` used to reach the evaluator and die with I34
			diag_has_code(get_diags('let f = [0]; f = [true];'), EC_BINARY_TYPES), &
			diag_has_code(get_diags('let f = [0]; f = [1.5];'), EC_BINARY_TYPES), &
			diag_has_code(get_diags('let f = [0]; f = ["a"];'), EC_BINARY_TYPES), &
			diag_has_code(get_diags('let f = [0]; let g = [true]; f = g;'), EC_BINARY_TYPES), &
			diags_arr_assign%len_ == 0, &

			! A global named after a fn, on its own rhs, took the fn ref that pass 0
			! had typed it with, and allocated its fn_params a second time
			diags_fn_shadow%len_ == 0, &
			eval('fn sq(x: i32): i32 { return x * x; } let sq = sq; sq(3);') == '9', &

			! The element count of a stepped array was (u - l + s - sign(1,s)) / s,
			! which overflowed for a big step and allocated too few elements
			eval('let s = 0x7fffffff; let a = [0: s: 5]; size(a, 0);') == '1', &
			eval('let a = [10: 0x7fffffff: 20]; a[0];') == '10', &
			eval('let a = [5: -0x7fffffff: 0]; a[0];') == '5', &
			eval('let a = [0: 0x40000000: 0x7fffffff]; a[1];') == '1073741824', &
			eval('let a = [0: -0x40000000: -0x7fffffff]; a[1];') == '-1073741824', &
			eval('let a = [0: 0x7fffffffffffffff: 5''i64]; size(a, 0);') == '1', &
			eval('let a = [0: 0x4000000000000000: 0x7fffffffffffffff]; size(a, 0);') == '2', &
			eval('let a = [5: 1: 0]; size(a, 0);') == '0', &
			eval('let a = [0: 3: 10]; size(a, 0);') == '4', &
			eval('let a = [10: -3: 0]; a[3];') == '1', &

			! The unstepped `[lb: ub]` of two i32 bounds counts in i64, since
			! ub - lb overflows an i32 at 2**31 elements.  That isn't tested
			! here, because any input that overflows allocates >= 8 GB, which
			! gets the Linux CI jobs OOM-killed
			diag_has_code(get_diags('let a = [0: 1: 0x7fffffffffffffff];'), RC_BAD_ARRAY_SIZE), &

			! The same count sets the number of iterations of a for loop
			eval('let n = 0; for i in [0: 0x7fffffff: 5] { n += 1; } n;') == '1', &
			eval('let n = 0; for i in [0: 0x40000000: 0x7fffffff] { n += i; } n;') == '1073741824', &
			eval('let n = 0; for i in [0: -0x40000000: -0x7fffffff] { n += 1; } n;') == '2', &
			eval('let n = 0; for i in [5: 1: 0] { n += 1; } n;') == '0', &
			eval('let n = 0; for i in [10: -3: 0] { n += i; } n;') == '22', &
			eval('let n = 0; for i in [0: 0x4000000000000000: 0x7fffffffffffffff] { n += 1; } n;') == '2', &

			! Freeing a struct that nests one level per node recursed once per node,
			! and overflowed the stack at ~30k of them
			diags_deep_list%len_ == 0, &

			! A braceless `if`/`else`/`while`/`case`/`default` body didn't have a scope,
			! so its `let` leaked out to code where it never ran, and read an
			! unallocated value
			diag_has_code(get_diags_file(P//'fuzz-if-let-scope.syntran'), &
				EC_UNDECLARE_VAR), &
			diag_has_code(get_diags('let c = true; if c let x = 1; x;'), EC_UNDECLARE_VAR), &
			diag_has_code(get_diags('let c = true; if c {} else let x = 1; x;'), &
				EC_UNDECLARE_VAR), &
			diag_has_code(get_diags('let c = false; while c let x = 1; x;'), EC_UNDECLARE_VAR), &
			diag_has_code(get_diags('let c = 1; switch c { case 0 let x = 1; } x;'), &
				EC_UNDECLARE_VAR), &
			diag_has_code(get_diags('let c = 1; switch c { default let x = 1; } x;'), &
				EC_UNDECLARE_VAR), &
			diags_scoped%len_ == 0, &
			eval('let n = 0; if (true) n += 1; while n < 3 n += 1; n;') == '3', &

			! A zero-length name is an error in libgfortran's get_environment_variable
			diag_has_code(get_diags('let v = std::getenv("");'), RC_GETENV_UNSET), &
			eval('std::hasenv("");') == 'false', &

			! `break` and `continue` in a fn body outside of a loop left the fn without a
			! value, and the caller hit I33
			diag_has_code(get_diags_file(P//'fuzz-break-in-fn.syntran'), EC_BREAK_OUTSIDE_LOOP), &
			diag_count_code(get_diags_file(P//'fuzz-break-in-fn.syntran'), &
				EC_BREAK_OUTSIDE_LOOP) == 2, &
			diag_has_code(get_diags('fn f() { { break; } }'), EC_BREAK_OUTSIDE_LOOP), &
			! ... but a loop in the fn body, at any depth, is fine, also with a switch
			.not. diag_has_code(get_diags('fn f() { for i in [0: 3] { if i == 1 break; } }'), &
				EC_BREAK_OUTSIDE_LOOP), &
			.not. diag_has_code(get_diags('fn f() { while true { { continue; } } }'), &
				EC_BREAK_OUTSIDE_LOOP), &
			.not. diag_has_code(get_diags( &
				'fn f(n: i32) { while true { switch n { case 3 { break; } } } }'), &
				EC_BREAK_OUTSIDE_LOOP), &
			! ... and the loop doesn't extend past its own body, or into a later fn
			diag_has_code(get_diags('fn f() { for i in [0: 3] { } continue; }'), &
				EC_BREAK_OUTSIDE_LOOP), &
			diag_has_code(get_diags('fn f() { while true { break; } } fn g() { break; }'), &
				EC_BREAK_OUTSIDE_LOOP), &
			! ... and at the top level, `break` still leaves a block
			.not. diag_has_code(get_diags('let n = 1; { n += 1; break; n += 1; }'), &
				EC_BREAK_OUTSIDE_LOOP), &

			! The length of a sliced str overflowed for a step near the max i64
			eval('let s = "hello"; s[:0x7fffffffffffffff:];') == 'h', &
			eval('let s = "hello"; s[:-0x7fffffffffffffff-1:];') == 'o', &
			eval('let s = "hello"; s[:0x7fffffffffffffff:2];') == 'h', &
			eval('let s = "hello"; s[4:-0x7fffffffffffffff-1:-2];') == 'o', &
			eval('let s = "hello"; s[0:2:5];') == 'hlo', &
			eval('let s = "hello"; s[4:-1:-1];') == 'olleh', &
			eval('let s = "hello"; s[4:-2:-1];') == 'olh', &

			! repeat() overflowed the length of its result.  An empty str is fine
			diag_has_code(get_diags_file(P//'fuzz-repeat-huge.syntran'), RC_REPEAT_TOO_LONG), &
			diag_has_code(get_diags('repeat("ab", 0x7fffffffffffffff);'), RC_REPEAT_TOO_LONG), &
			.not. diag_has_code(get_diags('repeat("", 0x7fffffffffffffff);'), RC_REPEAT_TOO_LONG), &
			.not. diag_has_code(get_diags('repeat("ab", 3);'), RC_REPEAT_TOO_LONG), &

			! The element count of a float range overflowed an i32 (default
			! kind ceiling()), or wasn't finite, and then the fill loop ran off
			! the end of its allocation
			diag_has_code(get_diags_file(P//'fuzz-float-range-huge.syntran'), RC_BAD_ARRAY_SIZE), &
			diag_count_code(get_diags_file(P//'fuzz-float-range-huge.syntran'), &
				RC_BAD_ARRAY_SIZE) == 1, &
			diag_has_code(get_diags('let a = [0.0: 1e-300: 5.0];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [0.0f: 1e-30f: 5.0f];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [0.0: 1.0: 0.0/0.0];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [0.0: 1.0: 1.0/0.0];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [0.0: 1.0/0.0: 5.0];'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('let a = [-1e308: 1.0: 1e308];'), RC_BAD_ARRAY_SIZE), &
			.not. diag_has_code(get_diags('let a = [0.0: 0.5: 2.0];'), RC_BAD_ARRAY_SIZE), &
			eval('size([0.0: 0.5: 2.0], 0);') == '4', &
			eval('size([1.0: -0.5: -1.0], 0);') == '4', &
			eval('size([5.0: 1.0: 0.0], 0);') == '0', &
			eval('size([0.0f: 0.5f: 2.0f], 0);') == '4', &

			! A for loop over a float range had the same i32 overflow in its trip
			! count.  A count over 2**31 used to run the body 0 times, and one that
			! wasn't finite was garbage
			diag_has_code(get_diags('for x in [0.0: 1e-300: 5.0] { }'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('for x in [0.0f: 1e-30f: 5.0f] { }'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('for x in [0.0: 1.0: 0.0/0.0] { }'), RC_BAD_ARRAY_SIZE), &
			diag_has_code(get_diags('for x in [0.0: 1.0/0.0: 5.0] { }'), RC_BAD_ARRAY_SIZE), &
			eval('let n = 0; for x in [0.0: 0.5: 2.0] { n += 1; } n;') == '4', &
			eval('let n = 0; for x in [5.0: 1.0: 0.0] { n += 1; } n;') == '0' &
		]
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_fuzz_regressions

!===============================================================================

subroutine unit_test_transpile(npass, nfail)

	! The Fortran backend.  These only check the generated source and the
	! diagnostics, which doesn't need a Fortran compiler.  Compiling and running
	! the generated programs and comparing their output with the interpreter's is
	! utils/test-transpile.sh

	use syntran__transpile_m, only: transpile_rt_units_ok

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'Fortran transpiler'
	character(len = *), parameter :: P = 'src/tests/test-src/errors/'
	character(len = *), parameter :: T = 'src/tests/test-src/'

	character(len = 8) :: sub_text
	logical :: keeps_subnormals
	logical, allocatable :: tests(:)
	real :: sub_val

	write(*,*) 'Unit testing '//label//' ...'

	! A build with fast-math flushes subnormals to zero, including the ones that
	! the interpreter reads from a literal, so there's no subnormal for the
	! emitter to see there.  Read one at run time, like the interpreter does
	sub_text = '1.0e-45'
	read(sub_text, *) sub_val
	keeps_subnormals = sub_val /= 0 .and. abs(sub_val) < tiny(sub_val)

	tests = &
		[   &
			! The generated program has the runtime, a main procedure, and a
			! program to call it
			index(transpile_src('let x = 1;'), 'module syntran_rt') > 0, &
			index(transpile_src('let x = 1;'), 'subroutine syntran_main()') > 0, &

			! The first thing in the file says what it is, not the runtime
			index(transpile_src('let x = 1;'), &
				'! Generated by `syntran --transpile`.') == 1, &
			index(transpile_src('let x = 1;'), 'program syntran_program') > 0, &

			! The notes for syntran developers aren't in what users get, and the
			! comment that says where it's from is inside its module
			index(transpile_src('let x = 1;'), 'gen_transpile_rt') == 0, &
			index(transpile_src('let x = 1;'), 'INTERNAL') == 0, &
			index(transpile_src('let x = 1;'), 'split_units') == 0, &
			index(transpile_src('let x = 1;'), 'module syntran_prog'//line_feed// &
				line_feed//'    ! Generated by `syntran --transpile`') > 0, &

			! A variable has its own name, unless it's shadowed, in which case the
			! one that shadows it is named by its slot so that it can't clash,
			! even across types
			index(transpile_src('let x = 1; { let x = "s"; println(x); } return x;'), &
				'integer(int32) :: x'//line_feed) > 0, &
			index(transpile_src('let x = 1; { let x = "s"; println(x); } return x;'), &
				'character(len = :), allocatable :: x_g6') > 0, &
			index(transpile_src('let x = 1; { let x = 2.0; } return x;'), &
				'real(real64) :: x_g6') > 0, &
			index(transpile_src('let x = 1; { let x = 2.0; } return x;'), 'x_g5') == 0, &

			! Names that are reserved in Fortran, which are intrinsic fns that the
			! generated code uses, or that could be taken for a name that the
			! emitter makes up
			index(transpile_src('let size = 1; return size;'), ':: size_g5') > 0, &
			index(transpile_src('let int32 = 1; return int32;'), ':: int32_g5') > 0, &
			index(transpile_src('let it_t1 = 1; return it_t1;'), ':: it_t1_g5') > 0, &
			index(transpile_src('let p_a = 1; return p_a;'), ':: p_a_g5') > 0, &
			index(transpile_src('let r = 1; return r;'), ':: r_g5') > 0, &
			index(transpile_src('let x1 = 1; return x1;'), ':: x1'//line_feed) > 0, &
			index(transpile_src('let point_2d = 1; return point_2d;'), &
				':: point_2d'//line_feed) > 0, &

			! Fortran is case insensitive
			index(transpile_src('let x = 1; let X = 2; return x + X;'), &
				':: x'//line_feed) > 0, &
			index(transpile_src('let x = 1; let X = 2; return x + X;'), ':: X_g6') > 0, &

			! A local doesn't have the name of a global that is hidden by it, and a
			! fn doesn't have the name of a global
			index(transpile_src('let n = 1; fn f(n: i32): i32 { return n; } return f(n);'), &
				'value :: n_l1') > 0, &
			index(transpile_src('let f = 1; fn f(a: i32): i32 { return a; } return f;', &
				shake_fns = .false.), 'function f_f') > 0, &

			! A fn that nothing calls is left out, unless it's asked to be kept.  One
			! that is only called by another that is kept is in too, and so is one
			! that is only named as a value
			index(transpile_src('fn f(): i32 { return 1; } fn g(): i32 { return 2; } ' &
				//'println(g());'), 'function f(') == 0, &
			index(transpile_src('fn f(): i32 { return 1; } fn g(): i32 { return 2; } ' &
				//'println(g());'), 'function g(') > 0, &
			index(transpile_src('fn f(): i32 { return 1; } fn g(): i32 { return 2; } ' &
				//'println(g());', shake_fns = .false.), 'function f(') > 0, &
			index(transpile_src('fn f(): i32 { return 1; } fn g(): i32 { return f(); } ' &
				//'println(g());'), 'function f(') > 0, &
			index(transpile_src('fn f(): i32 { return 1; } fn g(): i32 { return f(); } ' &
				//'fn h(): i32 { return g(); } println(1);'), 'function g(') == 0, &
			index(transpile_src('fn f(x: i32): i32 { return x; } ' &
				//'fn call(h: fn(i32): i32): i32 { return h(1); } println(call(f));'), &
				'function f(') > 0, &

			! The literals are as they are in the source, and of the default kind
			! if it's int32
			index(transpile_src('let x = 1.5e-3; return x;'), '1.5e-3_real64') > 0, &
			index(transpile_src("let x = 3'f64; return x;"), '3.0_real64') > 0, &
			index(transpile_src('let x = 1_000.5; return x;'), '1000.5_real64') > 0, &
			index(transpile_src('let x = 2d3; return x;'), '2e3_real64') > 0, &
			index(transpile_src('let x = 1.5f; return x;'), '1.5_real32') > 0, &

			! A subnormal is written as its bits, which can't be flushed to zero
			(.not. keeps_subnormals .or. &
				index(transpile_src("let x = 1.0e-45'f32; return x;"), &
				'transfer(1, 0.0_real32)') > 0), &
			index(transpile_src('let x = 7; return x;'), '= 7'//line_feed) > 0, &
			index(transpile_src("let x = 7'i64; return x;"), '7_int64') > 0, &

			! The result of the program is printed like the CLI does, unless it
			! is told not to
			index(transpile_src('let x = 1;'), 'call rt_result(') > 0, &
			index(transpile_src('let x = 1;', print_result = .false.), 'call rt_result(') == 0, &
			index(transpile_src('let x = 1;'), 'call rt_result(trim(adjustl(') == 0, &
			index(transpile_src('let x = 1;', trim_result = .true.), &
				'call rt_result(trim(adjustl(') > 0, &

			! A loop has no value, so the interpreter prints an invalid value
			index(transpile_src('let x = 0; while (x < 3) x += 1;'), &
				'Error: <invalid_value>') > 0, &

			! A user fn is a recursive procedure.  A scalar parameter is `value`, so
			! it isn't copied by hand even when the body assigns to it, but an
			! array that is assigned to is
			index(transpile_src('fn f(a: i32): i32 { return a; } return f(1);'), &
				'recursive function f(') > 0, &
			index(transpile_src('fn f(a: i32): i32 { return a; } return f(1);'), &
				'integer(int32), value :: a') > 0, &
			index(transpile_src('fn f(a: i32): i32 { a += 1; return a; } return f(1);'), &
				'a_a') == 0, &
			index(transpile_src('fn f(a: [i32; :]): i32 { a[0] = 1; return a[0]; } ' &
				//'return f([1, 2]);'), 'a_a') > 0, &
			eval('fn f(a: i32): i32 { a += 1; return a; } let b = 4; return f(b) * 10 + b;', &
				.true.) == '54', &

			! A `return` that ends a procedure is dropped, but not one that is
			! nested in something
			index(transpile_src('fn f(a: i32): i32 { return a; } return f(1);'), &
				'return'//line_feed//'    end function') == 0, &
			index(transpile_src('let x = 1; return x;'), &
				'return'//line_feed//'    end subroutine syntran_main') == 0, &
			index(transpile_src('fn f(a: i32): i32 { if (a > 0) { return 1; } return 2; } ' &
				//'return f(1);'), '            return') > 0, &

			! A result that is a literal is trimmed when it's transpiled
			index(transpile_src('println("a");', trim_result = .true.), &
				"call rt_result('')") > 0, &
			index(transpile_src('println("a");', trim_result = .true.), &
				'call rt_result(trim(adjustl(') == 0, &
			index(transpile_src('return "  hi  ";', trim_result = .true.), &
				"call rt_result('hi')") > 0, &
			index(transpile_src('return "  hi  ";'), "call rt_result('  hi  ')") > 0, &

			! A user's name can't clash with the runtime's names, whatever its case
			index(transpile_src('fn rt_str(x: i32): i32 { return x; } return rt_str(1);'), &
				'urt_str(') > 0, &
			index(transpile_src('let RT_print = 1; return RT_print;'), ':: uRT_print'//line_feed) > 0, &

			! Arrays are 1-based in Fortran, but 0-based in syntran
			index(transpile_src('let a = [1, 2, 3]; return a[0];'), '(1)') > 0, &
			index(transpile_src('let a = [1, 2, 3]; return a[1:3];'), '(2:3)') > 0, &

			! Literals are folded: a widened i32 literal is an i64 literal, a dim
			! has its 1 added, and the bounds of a range loop are constants
			index(transpile_src('let a = [1, 2]; return size(a, 0) == 2;'), &
				'dim = 1, kind = int64) == 2_int64') > 0, &
			index(transpile_src('let a = [1, 2]; return size(a) == 2;'), &
				'int(2, int64)') == 0, &
			index(transpile_src('let t = 0; for i in [0: 4] { t += i; }'), &
				'do i = 0, 3') > 0, &
			index(transpile_src('let t = 0; for i in [0: 2: 10] { t += i; }'), &
				'do i = 0, 9, 2') > 0, &
			index(transpile_src('let t = 0; for i in [10: -3: 0] { t += i; }'), &
				'do i = 10, 1, -3') > 0, &
			index(transpile_src("let t = 0; for i in [0'i64: 3'i64] { t += 1; }"), &
				'do i = 0_int64, 2_int64') > 0, &
			index(transpile_src('let n = 4; let t = 0; for i in [0: n] { t += i; }'), &
				'do i = 0, n - 1') > 0, &

			! The loop variable is the do variable, unless the body assigns to it or
			! passes it by reference, which Fortran doesn't allow.  A fn's too
			index(transpile_src('let t = 0; for i in [0: 4] { t += i; }'), 'it_t') == 0, &
			index(transpile_src('let t = 0; for i in [0: 4] { i += 1; t += i; }'), &
				'do it_t1 = 0, 3') > 0, &
			index(transpile_src('fn f(x: &i32) { x += 1; } let t = 0; for i in [0: 4] ' &
				//'{ f(&i); t += i; }'), 'do it_t1 = 0, 3') > 0, &
			index(transpile_src('fn f(n: i32): i32 { let t = 0; for i in [0: n] ' &
				//'{ t += i; } return t; } return f(3);'), 'do i = 0, n - 1') > 0, &
			index(transpile_src('fn f(n: i32): i32 { let t = 0; for i in [0: n] ' &
				//'{ i += 1; t += i; } return t; } return f(3);'), 'do it_t') > 0, &

			! The type spec of an array constructor is only there when it's needed
			index(transpile_src('let a = [1, 2, 3]; return a;'), 'a = [1, 2, 3]') > 0, &
			index(transpile_src('let a = [1.5, 2.5]; return a;'), '[1.5_real64, 2.5_real64]') > 0, &
			index(transpile_src('let a = [true, false]; return a;'), '[.true., .false.]') > 0, &
			index(transpile_src('let a = ["a", "b"]; return a;'), '[rt_str_t ::') > 0, &
			index(transpile_src('let a = [1, 2, 3]; return a;'), 'integer(int32) :: 1') == 0, &

			! println() is one call, with its arguments joined and adjacent literals
			! made one
			index(transpile_src('let x = 1; println("a", x);'), &
				"call rt_println('a' // rt_str(x))") > 0, &
			index(transpile_src('println("a", "b", "c");'), "call rt_println('abc')") > 0, &
			index(transpile_src('println();'), "call rt_println('')") > 0, &
			index(transpile_src('println("it''s");'), "call rt_println('it''s')") > 0, &
			index(transpile_src('let x = 1; println(x, "a", "b", x);'), &
				"call rt_println(rt_str(x) // 'ab' // rt_str(x))") > 0, &
			index(transpile_src('let x = 1; println("a", x);'), 'rt_print(') == 0, &

			! Parentheses are only there where Fortran needs them to read the
			! operations as syntran's tree does
			index(transpile_src('let a=1;let b=2;let c=3;let d=4; return a + b + c + d;'), &
				'rt_str(a + b + c + d)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a - (b - c);'), &
				'rt_str(a - (b - c))') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a - b - c;'), &
				'rt_str(a - b - c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return (a + b) * c;'), &
				'rt_str((a + b) * c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a + b * c;'), &
				'rt_str(a + b * c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a / b * c;'), &
				'rt_str(a / b * c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a / (b * c);'), &
				'rt_str(a / (b * c))') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return -a * b;'), &
				'rt_str((-a) * b)') > 0, &
			index(transpile_src('let a=1;let b=2; return a - -b;'), 'rt_str(a - (-b))') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a * b ** c;'), &
				'rt_str(a * b ** c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return (a * b) ** c;'), &
				'rt_str((a * b) ** c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a ** b ** c;'), &
				'rt_str(a ** b ** c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a ** (b ** c);'), &
				'rt_str(a ** b ** c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return (a ** b) ** c;'), &
				'rt_str((a ** b) ** c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a ** (b * c);'), &
				'rt_str(a ** (b * c))') > 0, &
			index(transpile_src('let a=1;let b=2; return -a ** b;'), '-a ** b') > 0, &
			index(transpile_src('let a=1;let b=2; return (-a) ** b;'), '(-a) ** b') > 0, &
			index(transpile_src('let a=1;let b=2; return a ** -b;'), 'a ** (-b)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return (a + b) % c;'), &
				'mod(a + b, c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3; return a + b == c;'), &
				'(a + b == c)') > 0, &
			index(transpile_src('let a=true;let b=false;let c=true; return (a and b) or c;'), &
				'a .and. b .or. c') > 0, &
			index(transpile_src('let a=true;let b=false;let c=true; return a and (b or c);'), &
				'a .and. (b .or. c)') > 0, &
			index(transpile_src('let a=1;let b=2;let c=3;let d=4; return (a == b) == (c == d);'), &
				'a == b .eqv. c == d') > 0, &
			index(transpile_src('let a=1;let b=2; return (a < b) == (b < a) != true;'), &
				'.neqv.') > 0, &
			index(transpile_src('let a=1; let x = 2.5; return a + x;'), &
				'real(a, real64) + x') > 0, &
			index(transpile_src('fn f(ok: bool): i32 { if (ok) return 1; return 0; } ' &
				//'let a = 1; return f(a == 1);'), 'f(a == 1)') > 0, &
			index(transpile_src('let a = 1.5; return abs(a - 2.0);'), 'abs(a - 2.0_real64)') > 0, &

			! Only the parts of the runtime that a program uses, and what they use,
			! are in it.  The runtime can be split into units and put back
			transpile_rt_units_ok(), &
			index(transpile_src('println(1);'), 'function rt_str_i32(') > 0, &
			index(transpile_src('println(1);'), 'subroutine rt_println(') > 0, &
			index(transpile_src('println(1);'), 'rt_str_a_i32_1') == 0, &
			index(transpile_src('println(1);'), 'rt_open') == 0, &
			index(transpile_src('println(1);'), 'rt_readln') == 0, &
			index(transpile_src('println(1);'), 'rt_reshape_str') == 0, &
			index(transpile_src('println(1);'), 'subroutine rt_result(') > 0, &
			index(transpile_src('println(1);', print_result = .false.), &
				'subroutine rt_result(') == 0, &
			! A generic interface keeps its specifics, and they keep what they call
			index(transpile_src('println([1, 2]);'), 'function rt_str_a_i64_2(') > 0, &
			index(transpile_src('println([1, 2]);'), 'function rt_join(') > 0, &
			index(transpile_src('let f = open("x.txt", "r"); close(f);'), &
				'function rt_open(') > 0, &
			index(transpile_src('let f = open("x.txt", "r"); close(f);'), &
				'function rt_str_a_i64_2(') == 0, &

			! print() and write() are println() and writeln() without the line end.
			! A number or a bool has a call of its own for write(), because a binary
			! file gets its raw bytes.  Text is joined into one call
			index(transpile_src('std::print("a", 1);'), "call rt_print_raw('a' // rt_str(1))") > 0, &
			index(transpile_src('std::print("a", 1);'), 'rt_print(') == 0, &
			index(transpile_src('std::print();'), "call rt_print_raw('')") > 0, &
			index(transpile_src('let f = open("x.txt", "w"); std::write(f, "a", "b"); close(f);'), &
				"call rt_write(f, 'ab')") > 0, &
			index(transpile_src('let f = open("x.txt", "w"); std::write(f, "a", 1, 2.5, "b"); close(f);'), &
				'call rt_write_i32(f, 1)') > 0, &
			index(transpile_src('let f = open("x.txt", "w"); std::write(f, "a", 1, 2.5, "b"); close(f);'), &
				'call rt_write_f64(f, 2.5_real64)') > 0, &
			index(transpile_src('let f = open("x.txt", "w"); std::write(f, [1, 2]); close(f);'), &
				'call rt_write_a_i32_1(f, [1, 2])') > 0, &
			index(transpile_src('let f = open("x.txt", "w"); std::write(f); close(f);'), &
				"call rt_write(f, '')") > 0, &
			index(transpile_src('let f = open("x.txt", "wb"); std::write(f, 1); close(f);'), &
				"'wb'") > 0, &
			index(transpile_src('println(1);'), 'rt_write') == 0, &
			index(transpile_src('println(1);'), 'function rt_fmt') == 0, &

			! format() is a concatenation of the text around its placeholders and the
			! call of the runtime fn of each value, which is only there if it is used
			index(transpile_src('println(std::format("a{:5}b", 42));'), &
				"('a' // rt_fmt_i32(42, '5') // 'b')") > 0, &
			index(transpile_src('println(std::format("{:.2}", 1.5));'), &
				"rt_fmt_f64(1.5_real64, '.2')") > 0, &
			index(transpile_src('println(std::format("{:.2}", 1.5));'), &
				'function rt_fmt_f64(') > 0, &
			index(transpile_src('println(std::format("{:.2}", 1.5));'), &
				'function rt_fmt_f32(') == 0, &
			index(transpile_src('println(std::format("{:.2}", 1.5));'), &
				'rt_fmt_a_') == 0, &
			index(transpile_src('println(std::format("{:.2}", 1.5));'), &
				'function rt_fmt_a_f64_1(') == 0, &
			index(transpile_src('println(std::format("{:3}", [1, 2]));'), &
				"rt_fmt_a_i32_1([1, 2], '3')") > 0, &
			index(transpile_src('println(std::format("{}", [1, 2]));'), &
				'function rt_fmt_join(') > 0, &
			index(transpile_src('println(std::format("{}", 7));'), &
				'rt_fmt_i32') == 0, &
			index(transpile_src('println(std::format("{:>4}", "ab"));'), &
				"rt_fmt_str('ab', '>4')") > 0, &
			index(transpile_src('println(std::format("{{}}"));'), "'{}'") > 0, &
			index(transpile_src('enum E { A } println(std::format("{:>4}", E.A));'), &
				'rt_fmt_str(E_en1_str(0), ') > 0, &
			index(transpile_src('println(1);'), 'subroutine rt_fmt_parse(') == 0, &

			! std::read_<type>() reads one value, or an array of n of them
			index(transpile_src('let f = open("x.txt", "r"); println(std::read_i32(f));'), &
				'rt_read_i32(f)') > 0, &
			index(transpile_src('let f = open("x.txt", "r"); println(std::read_f64(f, 3));'), &
				'rt_read_a_f64(f, 3)') > 0, &
			index(transpile_src('let f = open("x.txt", "r"); println(std::read_f64(f, 3));'), &
				'function rt_read_a_i32(') == 0, &

			! The helpers of structs and enums are only there if they are used, and
			! those they use come with them
			index(transpile_src('struct P{x:i32} let p = P{x = 1}; println(p.x);'), &
				'P_st1_str') == 0, &
			index(transpile_src('struct P{x:i32} let p = P{x = 1}; println(p.x);'), &
				'type :: P_st1') > 0, &
			index(transpile_src('struct P{x:i32} let p = P{x = 1}; println(p);'), &
				'function P_st1_str(') > 0, &
			index(transpile_src('struct P{x:i32} let p = P{x = 1}; println(p);'), &
				'P_st1_join') == 0, &
			index(transpile_src('struct P{x:i32} let ps = [P{x = 1}]; println(ps);'), &
				'function P_st1_join(') > 0, &
			index(transpile_src('struct P{x:i32} let ps = [P{x = 1}]; println(ps);'), &
				'function P_st1_str(') > 0, &
			index(transpile_src('struct P{x:i32} let ps = [P{x = 1}]; println(ps);'), &
				'P_st1_fill') == 0, &
			index(transpile_src('struct P{x:i32} let ps = [P{x = 1}; 3]; println(size(ps));'), &
				'function P_st1_fill(') > 0, &
			index(transpile_src('enum Dir { N, S } let x = 1; println(x);'), &
				'Dir_en1_') == 0, &
			index(transpile_src('enum Dir { N, S } let d = Dir.S; println(d);'), &
				'function Dir_en1_str(') > 0, &
			index(transpile_src('enum Dir { N, S } let d = Dir.S; println(d);'), &
				'Dir_en1_val') == 0, &
			index(transpile_src('enum Dir { N, S } let d = Dir.S; println(i32(d));'), &
				'function Dir_en1_val(') > 0, &

			! The programs which the transpiler tests compare between backends
			! still need to work as programs in the interpreter, with no failed
			! checks of their own.  The generated programs are compared with the
			! interpreter's output by utils/test-transpile.sh
			interpret_file(T//'transpile/test-01.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-02.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-03.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-04.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-05.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-06.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-08.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-09.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-11.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-12.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-15.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-16.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-17.syntran', .true.) == '0', &
			interpret_file(T//'transpile/test-18.syntran', .true.) == '0', &
			transpiles_ok(T//'transpile/test-01.syntran'), &
			transpiles_ok(T//'transpile/test-02.syntran'), &
			transpiles_ok(T//'transpile/test-03.syntran'), &
			transpiles_ok(T//'transpile/test-04.syntran'), &
			transpiles_ok(T//'transpile/test-05.syntran'), &
			transpiles_ok(T//'transpile/test-06.syntran'), &
			transpiles_ok(T//'transpile/test-07.syntran'), &
			transpiles_ok(T//'transpile/test-08.syntran'), &
			transpiles_ok(T//'transpile/test-09.syntran'), &
			transpiles_ok(T//'transpile/test-10.syntran'), &
			transpiles_ok(T//'transpile/test-11.syntran'), &
			transpiles_ok(T//'transpile/test-12.syntran'), &
			transpiles_ok(T//'transpile/test-15.syntran'), &
			transpiles_ok(T//'transpile/test-16.syntran'), &
			transpiles_ok(T//'transpile/test-17.syntran'), &
			transpiles_ok(T//'transpile/test-18.syntran'), &

			! Most of the tests programs are supported
			transpiles_ok(T//'fns/test-01.syntran'), &
			transpiles_ok(T//'recursion/test-01.syntran'), &
			transpiles_ok(T//'while-loops/test-01.syntran'), &
			transpiles_ok(T//'for-loops/test-01.syntran'), &
			transpiles_ok(T//'var-scopes/test-01.syntran'), &
			transpiles_ok(T//'switch/test-01.syntran'), &
			transpiles_ok(T//'switch/test-09.syntran'), &

			! An enum value is the index of its variant, with helper fns for its name
			! and its backing value
			index(transpile_src('enum Dir { N, S = 5 } let d = Dir.S; println(d);'), &
				'function Dir_en') > 0, &
			index(transpile_src('enum Dir { N, S = 5 } let d = Dir.S; println(i32(d));'), &
				'_val(') > 0, &

			! A struct is a derived type with a component for each member, named by
			! its index, and fns for its string
			index(transpile_src('struct P{x:i32, s:str} let p = P{x = 1, s = "a"}; ' &
				//'println(p.x);'), 'type :: P_st1') > 0, &
			index(transpile_src('struct P{x:i32, s:str} let p = P{x = 1, s = "a"}; ' &
				//'println(p.s);'), ':: p'//line_feed) > 0, &
			index(transpile_src('struct P{x:i32} let p = P{x = 1}; p.x = 2;'), &
				'%x = 2') > 0, &
			index(transpile_src('struct P{a:i32, A:i32} let p = P{a = 1, A = 2}; p.a = 2;'), &
				'%m1 = 2') > 0, &

			! The loop variable of a `for` over an array of structs is a struct, which
			! its members can be read from
			eval('struct P{n: i32} let ps = [P{n = 4}, P{n = 5}]; let t = 0; ' &
				//'for p in ps { t += p.n; } return t;', .true.) == '9', &

			! A module's fns, its variables, and its own imports.  Its init code runs
			! where it is imported
			transpiles_ok(T//'modules/test-01.syntran'), &
			transpiles_ok(T//'modules/test-modvar-01.syntran'), &
			transpiles_ok(T//'modules/test-alias-01.syntran'), &
			transpiles_ok(T//'modules/subdir/deep/test-grandparent.syntran'), &

			! A module with struct methods that is imported twice, directly and through
			! another module, has its methods parsed twice under one name
			transpiles_ok(T//'modules/test-method-diamond.syntran'), &
			! Likewise for plain fns, which an import also keys by name
			transpiles_ok(T//'modules/test-fn-diamond.syntran'), &
			transpiles_ok(T//'modules/test-fn-diamond-qual.syntran'), &

			! A switch is a named block that each arm leaves once it has run, with
			! the subject stored once.  An array subject compares the shape and the
			! elements
			index(transpile_src('let x = 2; let r = 0; switch x { case 1 { r = 1; } ' &
				//'case 2:5 { r = 2; } default { r = 3; } } return r;'), &
				'sw_blk1: block') > 0, &
			index(transpile_src('let x = 2; let r = 0; switch x { case 1 { r = 1; } ' &
				//'default { r = 3; } } return r;'), 'exit sw_blk') > 0, &
			index(transpile_src('let a = [1, 2]; let r = 0; switch a { case [1, 2] ' &
				//'{ r = 1; } } return r;'), 'rt_arr_eq(') > 0, &

			! A string with a step can't be a Fortran substring, so it's a call, for
			! reading and for assigning
			index(transpile_src('let s = "abc"; println(s[:-1:]);'), 'rt_str_step(') > 0, &
			index(transpile_src('let s = "abc"; s[:-1:] = "xyz"; println(s);'), &
				'call rt_str_step_set(') > 0, &
			index(transpile_src('let v = ["ab", "cd"]; v[0: 2, :-1:] = "xy"; println(v);'), &
				'call rt_str_step_set(') > 0, &
			.not. diag_has_code(get_diags_transpile('let s = "abc"; println(s[:-1:]);'), &
				EC_TRANSPILE_UNSUPPORTED), &

			! An index array of a string is a call too, since Fortran has no
			! vector subscript of a substring: a gather for reading, a scatter
			! for assigning, on a string, on a str array element, on a slice of
			! strings, and on a struct member
			index(transpile_src('let s = "abc"; let a = [2, 0]; println(s[a]);'), &
				'rt_str_idx(') > 0, &
			index(transpile_src('let s = "abc"; s[[2, 0]] = "xy"; println(s);'), &
				'call rt_str_idx_set(') > 0, &
			index(transpile_src('let v = ["ab", "cd"]; println(v[1, [1, 0]]);'), &
				'rt_str_idx(') > 0, &
			index(transpile_src('let v = ["ab", "cd"]; v[1, [1, 0]] = "xy"; println(v);'), &
				'call rt_str_idx_set(') > 0, &
			index(transpile_src('let v = ["ab", "cd"]; v[0: 2, [1, 0]] = "xy"; println(v);'), &
				'call rt_str_idx_set(') > 0, &
			index(transpile_src('struct S{s: str} let x = S{s = "abc"}; ' &
				//'x.s[[2, 0]] = "xy"; println(x.s);'), &
				'call rt_str_idx_set(') > 0, &
			.not. diag_has_code(get_diags_transpile( &
				'let s = "abc"; println(s[[2, 0]]); s[[1, 0]] = "xy";'), &
				EC_TRANSPILE_UNSUPPORTED), &
			.not. diag_has_code(get_diags_transpile( &
				'let v = ["ab", "cd"]; v[0: 2, [1, 0]] = "xy"; println(v);'), &
				EC_TRANSPILE_UNSUPPORTED), &
			! The substring of a slice of strings is not supported, with a
			! step or an index array
			diag_has_code(get_diags_transpile( &
				'let v = ["ab", "cd"]; println(v[:, [1, 0]]);'), &
				EC_TRANSPILE_UNSUPPORTED), &

			! A recursive struct is unsupported, and must not hang the emitter.  The
			! type-name empty array `[Name; 0]` is supported for a plain struct,
			! an enum, and the other element types
			diag_has_text(get_diags_transpile( &
				'struct T{v:i32, kids:[T; :],} let t = T{v = 1, kids = [T; 0]};'), &
				'a recursive struct'), &
			diag_has_text(get_diags_transpile('struct A{b:[B; :],} struct B{a:[A; :],}'), &
				'a recursive struct'), &
			diag_has_text(get_diags_transpile( &
				'struct T{v:i32, next:?T,} let t = T{v = 1, next = null};'), &
				'a recursive struct'), &
			diag_has_text(get_diags_transpile( &
				'struct P{x:i32,} struct S{p:?P,} let s = S{p = P{x = 1}};'), &
				'an optional struct member'), &
			diag_has_text(get_diags_transpile( &
				'struct P{x:i32,} let p = P{x = 1}; println(p == null);'), &
				'the `null` literal'), &
			index(transpile_src('struct P{x:i32,} let a = [P; 0]; println(size(a, 0));'), &
				' :: ]') > 0, &
			.not. diag_has_code(get_diags_transpile( &
				'struct P{x:i32,} enum C{R,G} let a = [P; 0]; let b = [C; 0]; ' &
				//'let c = [str; 0, 0]; let d = [f64; 0];'), EC_TRANSPILE_UNSUPPORTED), &

			! Unsupported constructs are diagnostics.  Everything else in the
			! program is still checked, one diagnostic per statement
			diag_has_code(get_diags_transpile_file(P//'E115-transpile-unsupported.syntran'), &
				EC_TRANSPILE_UNSUPPORTED), &
			diag_count_code(get_diags_transpile_file(P//'E115-transpile-unsupported.syntran'), &
				EC_TRANSPILE_UNSUPPORTED) == 4, &
			! The rank of `b` is part of the overload, so only a vector or a matrix is
			! accepted by std::solve() and std::lu_solve().  A rank-3 `b` used to be
			! accepted, and only its first column was solved
			diag_has_code(get_diags( &
				'let A = [1.0, 0.0, 0.0, 1.0; 2, 2]; println(std::solve(A, [1.0; 2, 2, 2]));'), &
				EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'let A = [1.0f, 0.0f, 0.0f, 1.0f; 2, 2]; println(std::solve(A, [1.0f; 2, 2, 2]));'), &
				EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'let A = [1.0, 0.0, 0.0, 1.0; 2, 2]; println(std::solve(A, 1.0));'), &
				EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'let A = [1.0; 2, 2]; let b = [1.0; 2, 2, 2]; std::lu_solve(A, [0, 1], &b);'), &
				EC_BAD_ARG_TYPE), &
			diag_has_code(get_diags( &
				'let A = [1.0f; 2, 2]; let b = [1.0f; 2, 2, 2]; std::lu_solve(A, [0, 1], &b);'), &
				EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0, 0.0, 0.0, 1.0; 2, 2]; println(std::solve(A, [1.0, 2.0]));'), &
				EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0, 0.0, 0.0, 1.0; 2, 2]; println(std::solve(A, [1.0; 2, 3]));'), &
				EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0f, 0.0f, 0.0f, 1.0f; 2, 2]; println(std::solve(A, [1.0f; 2, 3]));'), &
				EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0, 0.0, 0.0, 1.0; 2, 2]; let b = [1.0, 2.0]; std::lu_solve(A, [0, 1], &b);'), &
				EC_BAD_ARG_TYPE), &
			.not. diag_has_code(get_diags( &
				'let A = [1.0, 0.0, 0.0, 1.0; 2, 2]; let b = [1.0; 2, 3]; std::lu_solve(A, [0, 1], &b);'), &
				EC_BAD_ARG_TYPE), &

			! std::lu_factor() and std::lu_solve() (by-ref intrinsics) aren't
			! transpiled yet.  The diagnostic names the fn, not its mangled
			! overload
			diag_has_code(get_diags_transpile( &
				'let A = [2.0; 1, 1]; let p = std::lu_factor(&A);'), &
				EC_TRANSPILE_UNSUPPORTED), &
			diag_has_text(get_diags_transpile( &
				'let A = [2.0; 1, 1]; let p = std::lu_factor(&A);'), &
				'the intrinsic fn `lu_factor`'), &
			diag_has_text(get_diags_transpile( &
				'let A = [2.0f; 1, 1]; let b = [1.0f]; std::lu_solve(A, [0], &b);'), &
				'the intrinsic fn `lu_solve`'), &
			! ... and structs, modules, file I/O, and fn pointers, which are supported,
			! are not
			transpiles_ok(T//'fns/test-24.syntran'), &
			index(transpile_src('fn f(x: i32): i32 { return x; } fn g(h: fn(i32): i32): i32 ' &
				//'{ return h(1); } return g(f);'), 'abstract interface') > 0, &
			transpiles_ok(T//'struct/test-01.syntran'), &
			transpiles_ok(T//'modules/boxuser.syntran'), &
			transpiles_ok(T//'io/test-01.syntran'), &

			! ... but a transpile-only diagnostic isn't an error when evaluating
			.not. diag_has_code(get_diags_file(P//'E115-transpile-unsupported.syntran'), &
				EC_TRANSPILE_UNSUPPORTED), &

			! A program with a parse error is reported as usual, instead
			.not. diag_has_code(get_diags_transpile('let x = ;'), EC_TRANSPILE_UNSUPPORTED), &
			transpile_is_empty('let x = ;'), &

			! format() emits its first value once, so a hoisted fn call temp isn't
			! repeated and the fn doesn't run twice
			index(transpile_src('fn f(): [i32; :] { return [1, 2]; } ' &
				//'let s = std::format("{}", f()[0]);'), 'sc_t1 = f()') > 0, &
			index(transpile_src('fn f(): [i32; :] { return [1, 2]; } ' &
				//'let s = std::format("{}", f()[0]);'), 'sc_t2 = f()') == 0, &

			! write() of a value that is only text goes through rt_write_text(), which
			! a binary file refuses like the interpreter does.  A scalar string is
			! the same in either kind of file
			index(transpile_src('let f = open("a.bin", "wb"); std::write(f, ["a", "b"]);'), &
				'call rt_write_text(f, ') > 0, &
			index(transpile_src('let f = open("a.bin", "wb"); std::write(f, "a", "b");'), &
				'rt_write_text') == 0, &

			! An `if` used as a value assigns a temporary ahead of its statement
			index(transpile_src('let c = true; let a = if c {1} else {2};'), &
				'if_t1 = 1') > 0, &

			! Nothing is generated for a program with diagnostics
			transpile_is_empty('let c = std::caller();') &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_transpile

!===============================================================================

subroutine unit_test_native_rt(npass, nfail)

	! The C runtime of the native backend (src/rt/syntran_crt.c) has to write
	! the same numbers as the Fortran runtime, since the interpreter's output is
	! the reference.  This compares the values that the two strings read back
	! as, not the text, so it doesn't depend on how a particular Fortran
	! compiler spells a number (the sign of zero, the width of an exponent,
	! etc.).  Byte-for-byte parity is checked by `utils/test-transpile.sh
	! --backend native`.  This doesn't need LLVM, because the runtime is
	! compiled into the library either way

	use, intrinsic :: iso_c_binding
	use, intrinsic :: ieee_arithmetic
	use syntran_rt, only: rt_str_f32, rt_str_f64

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	interface
		function sy_fmt_f64(x, buf) bind(c, name = "sy_fmt_f64")
			import :: c_double, c_char, c_int
			real(c_double), value :: x
			character(kind = c_char) :: buf(*)
			integer(c_int) :: sy_fmt_f64
		end function sy_fmt_f64

		function sy_fmt_f32(x, buf) bind(c, name = "sy_fmt_f32")
			import :: c_float, c_char, c_int
			real(c_float), value :: x
			character(kind = c_char) :: buf(*)
			integer(c_int) :: sy_fmt_f32
		end function sy_fmt_f32
	end interface

	character(len = *), parameter :: label = 'native C runtime number formatting'

	integer :: i
	integer(kind = 8) :: bits
	logical, allocatable :: tests(:)
	real(kind = 8) :: x64
	real(kind = 4) :: x32

	real(kind = 8), parameter :: specials64(*) = [ &
		0.0d0, 1.0d0, -1.0d0, 1.5d0, 0.1d0, 1.0d0 / 3.0d0, 1.0d20, 1.0d-20, 1.0d100, &
		1.0d-100, 1.0d300, 1.0d-300, 5.0d-324, tiny(1.0d0), huge(1.0d0), &
		2.0d0 ** (-24), 2.0d0 ** (-20), 123456789.123456789d0, 9.9999999999999995d0, &
		99999999999999.99d0, 0.5d0, 9.5d-1, 1.0d99, 9.999999999999999d99, 1.0d-99, &
		4.0d-300, 1.7976931348623157d308 ]
	real(kind = 4), parameter :: specials32(*) = [ &
		0.0, 1.0, -1.0, 1.5, 0.1, 1.0 / 3.0, 1.0e20, 1.0e-20, 1.0e30, 1.0e-30, &
		1.0e-45, tiny(1.0), huge(1.0), 2.0 ** (-24), 16777216.0, 0.5, 9.5e-1, &
		9.9999995e-1, 1.17549435e-38 ]

	write(*,*) 'Unit testing '//label//' ...'

	tests = [logical ::]

	do i = 1, size(specials64)
		tests = [tests, same_f64(c_f64(specials64(i)), rt_str_f64(specials64(i))), &
			same_f64(c_f64(-specials64(i)), rt_str_f64(-specials64(i)))]
	end do
	do i = 1, size(specials32)
		tests = [tests, same_f32(c_f32(specials32(i)), rt_str_f32(specials32(i))), &
			same_f32(c_f32(-specials32(i)), rt_str_f32(-specials32(i)))]
	end do

	! Not a number, and infinity
	x64 = ieee_value(x64, ieee_quiet_nan)
	tests = [tests, same_f64(c_f64(x64), rt_str_f64(x64))]
	x64 = ieee_value(x64, ieee_positive_inf)
	tests = [tests, same_f64(c_f64(x64), rt_str_f64(x64)), &
		same_f64(c_f64(-x64), rt_str_f64(-x64))]
	x32 = ieee_value(x32, ieee_quiet_nan)
	tests = [tests, same_f32(c_f32(x32), rt_str_f32(x32))]
	x32 = ieee_value(x32, ieee_positive_inf)
	tests = [tests, same_f32(c_f32(x32), rt_str_f32(x32)), &
		same_f32(c_f32(-x32), rt_str_f32(-x32))]

	! Every kind of exponent, from random bit patterns (xorshift, so that they
	! are the same on every run).  Not numbers are left to the cases above
	bits = 88172645463325252_8
	do i = 1, 4000
		bits = ieor(bits, ishft(bits, 13))
		bits = ieor(bits, ishft(bits, -7))
		bits = ieor(bits, ishft(bits, 17))
		x64 = transfer(bits, x64)
		if (ieee_is_nan(x64)) cycle
		tests = [tests, same_f64(c_f64(x64), rt_str_f64(x64))]

		x32 = transfer(int(ishft(bits, -32), 4), x32)
		if (ieee_is_nan(x32)) cycle
		tests = [tests, same_f32(c_f32(x32), rt_str_f32(x32))]
	end do

	call unit_test_coda(tests, label, npass, nfail)

contains

	function c_f64(x) result(s)
		real(kind = 8), intent(in) :: x
		character(len = :), allocatable :: s
		character(kind = c_char) :: buf(40)
		integer :: j, n
		n = sy_fmt_f64(real(x, c_double), buf)
		allocate(character(len = n) :: s)
		do j = 1, n
			s(j:j) = buf(j)
		end do
	end function c_f64

	function c_f32(x) result(s)
		real(kind = 4), intent(in) :: x
		character(len = :), allocatable :: s
		character(kind = c_char) :: buf(40)
		integer :: j, n
		n = sy_fmt_f32(real(x, c_float), buf)
		allocate(character(len = n) :: s)
		do j = 1, n
			s(j:j) = buf(j)
		end do
	end function c_f32

	function same_f64(a, b) result(same)
		! Do two strings read back as the same f64?  Zeros of either sign are the
		! same, and so are two NaNs
		character(len = *), intent(in) :: a, b
		logical :: same
		integer :: ios_a, ios_b
		real(kind = 8) :: x, y
		read(a, *, iostat = ios_a) x
		read(b, *, iostat = ios_b) y
		if (ios_a /= 0 .or. ios_b /= 0) then
			! huge() prints as 1.797693134862316+308, which is above huge().
			! gfortran reads it as infinity but Intel reports an overflow, so
			! compare the mantissas and the exponents instead
			same = same_parts(a, b)
			return
		end if
		same = x == y .or. (ieee_is_nan(x) .and. ieee_is_nan(y))
	end function same_f64

	function same_parts(a, b) result(same)
		! Do two `d.ddd[E]+xxx` strings have the same mantissa and exponent?
		character(len = *), intent(in) :: a, b
		logical :: same
		integer :: ea, eb
		real(kind = 8) :: ma, mb
		logical :: ok_a, ok_b
		call split_es(a, ma, ea, ok_a)
		call split_es(b, mb, eb, ok_b)
		same = ok_a .and. ok_b .and. ma == mb .and. ea == eb
	end function same_parts

	subroutine split_es(str, m, e, ok)
		character(len = *), intent(in) :: str
		real(kind = 8), intent(out) :: m
		integer, intent(out) :: e
		logical, intent(out) :: ok
		character(len = :), allocatable :: t
		integer :: i, k, ios_m, ios_e
		m = 0
		e = 0
		t = trim(adjustl(str))
		k = 0
		do i = 2, len(t)
			if (any(t(i:i) == ['E', 'e', '+', '-'])) then
				k = i
				exit
			end if
		end do
		ok = k > 0
		if (.not. ok) return
		read(t(1: k-1), *, iostat = ios_m) m
		if (any(t(k:k) == ['E', 'e'])) k = k + 1
		read(t(k:), *, iostat = ios_e) e
		ok = ios_m == 0 .and. ios_e == 0
	end subroutine split_es

	function same_f32(a, b) result(same)
		character(len = *), intent(in) :: a, b
		logical :: same
		integer :: ios_a, ios_b
		real(kind = 4) :: x, y
		read(a, *, iostat = ios_a) x
		read(b, *, iostat = ios_b) y
		same = ios_a == 0 .and. ios_b == 0
		if (.not. same) return
		same = x == y .or. (ieee_is_nan(x) .and. ieee_is_nan(y))
	end function same_f32

end subroutine unit_test_native_rt

!===============================================================================

subroutine unit_test_native_rt_format(npass, nfail)

	! format() in the C runtime of the native backend has to give the same
	! strings as rt_fmt_val() of the Fortran runtime, for every kind of value and
	! spec.  The arrays and joining are covered by utils/test-transpile.sh

	use, intrinsic :: iso_c_binding
	use, intrinsic :: ieee_arithmetic
	use syntran_rt, only: rt_fmt_val, rt_fmt_spec, rt_fmt_spec_t

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	interface
		function sy_format_test(kind, ival, bits, rval, sval, spec, out) &
				bind(c, name = "sy_format_test")
			import :: c_int32_t, c_int64_t, c_double, c_char
			integer(c_int32_t), value :: kind, bits
			integer(c_int64_t), value :: ival
			real(c_double), value :: rval
			character(kind = c_char) :: sval(*), out(*)
			integer(c_int32_t) :: spec(*)
			integer(c_int32_t) :: sy_format_test
		end function sy_format_test
	end interface

	character(len = *), parameter :: label = 'native C runtime format()'

	character(len = 12), parameter :: int_specs(*) = [character(len = 12) :: &
		'', '5', '<5', '^7', '*^9', '+', '05', '+06', 'x', 'X', '#x', '#010b', 'o', '#o', &
		'b', '08b', '#X', '>8x', '+x', '-<6', '3']
	character(len = 12), parameter :: real_specs(*) = [character(len = 12) :: &
		'', '.2', '.0', '10.3', '<10.1', '^12.2', '+.3', '010.2', '+08.1', 'e', 'E', '.3e', &
		'.0e', '12.2e', '+e', '015e', '.12', '8']
	character(len = 12), parameter :: text_specs(*) = [character(len = 12) :: &
		'', '8', '<8', '^9', '-^9', '.3', '*>8.2', '2']

	integer :: i, j
	integer(kind = 8), parameter :: ints(*) = [0_8, 1_8, -1_8, 255_8, -255_8, 2147483647_8, &
		-2147483647_8 - 1_8, 1234567890123_8, huge(1_8), -huge(1_8) - 1_8]
	character(len = 400) :: probe
	logical :: exact_fixed
	logical, allocatable :: tests(:)
	real(kind = 8) :: reals(18)
	type(rt_fmt_spec_t) :: sp

	write(*,*) 'Unit testing '//label//' ...'

	tests = [logical ::]

	! Fortran's F editing isn't exact for every compiler.  ifx pads a number with
	! more than ~39 digits with zeros, where C prints all of them.  The C runtime
	! is the right one, but the Fortran runtime is the reference here, so the
	! fixed-point format of a huge number can only be compared if it is exact
	write(probe, '(f400.0)') 2.d0 ** 1000
	exact_fixed = trim(probe(len_trim(probe) - 5: len_trim(probe))) == '069376'

	do i = 1, size(ints)
		do j = 1, size(int_specs)
			call check('i', ints(i), 64, 0.d0, '', trim(int_specs(j)))
			if (abs(ints(i)) <= 2147483648_8) &
				call check('i', ints(i), 32, 0.d0, '', trim(int_specs(j)))
		end do
	end do

	reals = [0.d0, sign(0.d0, -1.d0), 1.5d0, -1.5d0, 0.1d0, 1.d0 / 3.d0, 1.d20, 1.d-20, &
		123456.789d0, 5.d-324, huge(1.d0), 2.5d0, 0.5d0, 0.125d0, 9.995d0, 1.d-5, &
		ieee_value(1.d0, ieee_quiet_nan), ieee_value(1.d0, ieee_positive_inf)]
	do i = 1, size(reals)
		do j = 1, size(real_specs)
			sp = rt_fmt_spec(trim(real_specs(j)))
			if (.not. exact_fixed .and. abs(reals(i)) >= 1.d30 .and. sp%prec >= 0 &
				.and. sp%ty /= 'e' .and. sp%ty /= 'E' .and. ieee_is_finite(reals(i))) cycle
			call check('r', 0_8, 64, reals(i), '', trim(real_specs(j)))
			call check('r', 0_8, 64, -reals(i), '', trim(real_specs(j)))
			if (abs(reals(i)) < 1.d30 .or. .not. ieee_is_finite(reals(i))) &
				call check('r', 0_8, 32, real(real(reals(i), 4), 8), '', trim(real_specs(j)))
		end do
	end do

	do j = 1, size(text_specs)
		call check('b', 1_8, 32, 0.d0, '', trim(text_specs(j)))
		call check('b', 0_8, 32, 0.d0, '', trim(text_specs(j)))
		call check('s', 0_8, 64, 0.d0, 'hello', trim(text_specs(j)))
		call check('s', 0_8, 64, 0.d0, '', trim(text_specs(j)))
		call check('s', 0_8, 64, 0.d0, 'a', trim(text_specs(j)))
	end do

	call unit_test_coda(tests, label, npass, nfail)

contains

	subroutine check(kind, ival, bits, rval, sval, spec)
		character(len = 1), intent(in) :: kind
		integer(kind = 8), intent(in) :: ival
		integer, intent(in) :: bits
		real(kind = 8), intent(in) :: rval
		character(len = *), intent(in) :: sval, spec

		character(kind = c_char) :: out(1024)
		character(len = :), allocatable :: c_str, f_str
		integer :: k, n
		integer(c_int32_t) :: sp_c(8)
		type(rt_fmt_spec_t) :: sp

		sp = rt_fmt_spec(spec)
		sp_c = [iachar(sp%fill), iachar(sp%align), iachar(sp%ty), &
			merge(1, 0, sp%plus), merge(1, 0, sp%alt), merge(1, 0, sp%zero), &
			sp%width, sp%prec]

		n = sy_format_test(int(iachar(kind), c_int32_t), int(ival, c_int64_t), &
			int(bits, c_int32_t), real(rval, c_double), sval//c_null_char, sp_c, out)
		allocate(character(len = n) :: c_str)
		do k = 1, n
			c_str(k:k) = out(k)
		end do

		f_str = rt_fmt_val(kind, ival, bits, rval, sval, sp)
		tests = [tests, c_str == f_str]
		if (c_str /= f_str) then
			write(*,*) 'format mismatch, kind ', kind, ', bits ', bits, ', spec "'//spec//'":'
			write(*,*) '  ival = ', ival, ', rval = ', rval, ', sval = "'//sval//'"'
			write(*,*) '  C       "'//c_str//'"'
			write(*,*) '  Fortran "'//f_str//'"'
		end if
	end subroutine check

end subroutine unit_test_native_rt_format

!===============================================================================

subroutine unit_test_native_rt_linalg(npass, nfail)

	! The linear algebra of the C runtime of the native backend.  The library is
	! built without SY_BLAS, so these are its portable loops, which are what a
	! program is linked with if syntran has no BLAS.  norm2() is the same as
	! gfortran's, but for a few ulps, which depend on whether the compiler fuses
	! multiplications and additions.  The rest is checked by its residual, since
	! the interpreter may call BLAS and LAPACK

	use, intrinsic :: iso_c_binding

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	type, bind(c) :: arr_head
		integer(c_int64_t) :: len_
		integer(c_int32_t) :: rank_, elem
		type(c_ptr) :: data
	end type arr_head

	interface
		function sy_norm2_f64(x, n) bind(c, name = "sy_norm2_f64")
			import :: c_double, c_int64_t
			real(c_double) :: x(*)
			integer(c_int64_t), value :: n
			real(c_double) :: sy_norm2_f64
		end function sy_norm2_f64

		function sy_norm2_f32(x, n) bind(c, name = "sy_norm2_f32")
			import :: c_float, c_int64_t
			real(c_float) :: x(*)
			integer(c_int64_t), value :: n
			real(c_float) :: sy_norm2_f32
		end function sy_norm2_f32

		subroutine sy_gemm_f64(m, n, k, a, b, c) bind(c, name = "sy_gemm_f64")
			import :: c_double, c_int
			integer(c_int), value :: m, n, k
			real(c_double) :: a(*), b(*), c(*)
		end subroutine sy_gemm_f64

		subroutine sy_gemm_f32(m, n, k, a, b, c) bind(c, name = "sy_gemm_f32")
			import :: c_float, c_int
			integer(c_int), value :: m, n, k
			real(c_float) :: a(*), b(*), c(*)
		end subroutine sy_gemm_f32

		function sy_arr_new(elem, rank_, sizes) bind(c, name = "sy_arr_new")
			import :: c_int32_t, c_int64_t, c_ptr
			integer(c_int32_t), value :: elem, rank_
			integer(c_int64_t) :: sizes(*)
			type(c_ptr) :: sy_arr_new
		end function sy_arr_new

		subroutine sy_arr_free(a) bind(c, name = "sy_arr_free")
			import :: c_ptr
			type(c_ptr), value :: a
		end subroutine sy_arr_free

		function sy_solve(a, b) bind(c, name = "sy_solve")
			import :: c_ptr
			type(c_ptr), value :: a, b
			type(c_ptr) :: sy_solve
		end function sy_solve

		function sy_lu_factor(a, info) bind(c, name = "sy_lu_factor")
			import :: c_ptr, c_int32_t
			type(c_ptr), value :: a
			integer(c_int32_t) :: info
			type(c_ptr) :: sy_lu_factor
		end function sy_lu_factor

		subroutine sy_lu_solve(a, ipiv, b) bind(c, name = "sy_lu_solve")
			import :: c_ptr
			type(c_ptr), value :: a, ipiv, b
		end subroutine sy_lu_solve

		function sy_transpose(a) bind(c, name = "sy_transpose")
			import :: c_ptr
			type(c_ptr), value :: a
			type(c_ptr) :: sy_transpose
		end function sy_transpose
	end interface

	character(len = *), parameter :: label = 'native C runtime linear algebra'

	integer, parameter :: n = 6, nrhs = 2, m = 4, k = 5

	integer :: i, j, it
	integer(kind = 8) :: bits
	logical, allocatable :: tests(:)
	real(kind = 8) :: a(n, n), b(n, nrhs), x(n, nrhs), r(m, n), c(m, 3), ac(m, k), bc(k, 3)
	real(kind = 8) :: v64(40), u
	real(kind = 4) :: v32(40), ac32(m, k), bc32(k, 3), c32(m, 3)
	type(c_ptr) :: pa, pb, px, pp
	real(kind = 8), pointer :: fa(:), fb(:), fx(:)
	integer(c_int32_t), pointer :: fp(:)
	integer(c_int32_t) :: info

	write(*,*) 'Unit testing '//label//' ...'

	tests = [logical ::]

	! norm2(), of values of every magnitude and with zeros
	bits = 88172645463325252_8
	do it = 1, 200
		do i = 1, size(v64)
			bits = ieor(bits, ishft(bits, 13))
			bits = ieor(bits, ishft(bits, -7))
			bits = ieor(bits, ishft(bits, 17))
			u = real(iand(bits, 2147483647_8), 8) / 2147483648.d0 - 0.5d0
			v64(i) = u * 10.d0 ** (mod(it * 7 + i, 41) - 20)
			if (mod(i + it, 9) == 0) v64(i) = 0
			v32(i) = real(u * 10.d0 ** (mod(it * 5 + i, 21) - 10), 4)
			if (mod(i + it, 7) == 0) v32(i) = 0
		end do
		tests = [tests, &
			abs(sy_norm2_f64(v64, int(size(v64), 8)) - norm2(v64)) <= 8 * epsilon(1.d0) * norm2(v64), &
			abs(sy_norm2_f32(v32, int(size(v32), 8)) - norm2(v32)) <= 8 * epsilon(1.e0) * norm2(v32)]
	end do
	v64 = 0
	tests = [tests, sy_norm2_f64(v64, int(size(v64), 8)) == 0.d0]

	! The matrix product, which is the sum over the inner index in order
	do j = 1, k
		do i = 1, m
			ac(i, j) = sin(real(3 * i + j, 8))
		end do
	end do
	do j = 1, 3
		do i = 1, k
			bc(i, j) = cos(real(i - 2 * j, 8))
		end do
	end do
	call sy_gemm_f64(m, 3, k, ac, bc, c)
	tests = [tests, maxval(abs(c - matmul(ac, bc))) < 1.d-14]
	ac32 = real(ac, 4)
	bc32 = real(bc, 4)
	call sy_gemm_f32(m, 3, k, ac32, bc32, c32)
	tests = [tests, maxval(abs(c32 - matmul(ac32, bc32))) < 1.e-5]

	! solve(), with a matrix that is dominated by its diagonal
	do j = 1, n
		do i = 1, n
			a(i, j) = sin(real(i * 7 + j * 3, 8))
		end do
		a(j, j) = a(j, j) + 10
	end do
	do j = 1, nrhs
		do i = 1, n
			b(i, j) = cos(real(i + 5 * j, 8))
		end do
	end do

	pa = la_new_f64([n, n], a)
	pb = la_new_f64([n, nrhs], b)
	px = sy_solve(pa, pb)
	x = reshape(la_f64_of(px), [n, nrhs])
	tests = [tests, maxval(abs(matmul(a, x) - b)) < 1.d-12]
	call sy_arr_free(px)

	! lu_factor() and lu_solve() in place.  The pivots are 0-based
	pp = sy_lu_factor(pa, info)
	tests = [tests, info == 0]
	call c_f_pointer(la_data_of(pp), fp, [n])
	tests = [tests, all(fp >= 0) .and. all(fp < n)]
	call sy_lu_solve(pa, pp, pb)
	x = reshape(la_f64_of(pb), [n, nrhs])
	tests = [tests, maxval(abs(matmul(a, x) - b)) < 1.d-12]
	call sy_arr_free(pp)
	call sy_arr_free(pa)
	call sy_arr_free(pb)

	! A zero pivot is reported in info
	a = 0
	pa = la_new_f64([n, n], a)
	pp = sy_lu_factor(pa, info)
	tests = [tests, info == 1]
	call sy_arr_free(pp)
	call sy_arr_free(pa)

	! transpose()
	do j = 1, n
		do i = 1, m
			r(i, j) = real(i * 10 + j, 8)
		end do
	end do
	pa = la_new_f64([m, n], r)
	px = sy_transpose(pa)
	tests = [tests, all(reshape(la_f64_of(px), [n, m]) == transpose(r))]
	call sy_arr_free(px)
	call sy_arr_free(pa)

	call unit_test_coda(tests, label, npass, nfail)

contains

	function la_new_f64(sz, vals) result(p)
		! A new f64 array of the given shape, with these values in storage order
		integer, intent(in) :: sz(2)
		real(kind = 8), intent(in) :: vals(:,:)
		type(c_ptr) :: p
		integer(c_int64_t) :: sizes(2)
		type(arr_head), pointer :: h
		real(kind = 8), pointer :: d(:)
		sizes = int(sz, c_int64_t)
		p = sy_arr_new(3_c_int32_t, 2_c_int32_t, sizes)
		call c_f_pointer(p, h)
		call c_f_pointer(h%data, d, [size(vals)])
		d = reshape(vals, [size(vals)])
	end function la_new_f64

	function la_f64_of(p) result(d)
		! The values of an f64 array in storage order
		type(c_ptr), intent(in) :: p
		real(kind = 8), allocatable :: d(:)
		type(arr_head), pointer :: h
		real(kind = 8), pointer :: dp(:)
		call c_f_pointer(p, h)
		call c_f_pointer(h%data, dp, [int(h%len_)])
		d = dp
	end function la_f64_of

	function la_data_of(p) result(q)
		! The data of an array
		type(c_ptr), intent(in) :: p
		type(c_ptr) :: q
		type(arr_head), pointer :: h
		call c_f_pointer(p, h)
		q = h%data
	end function la_data_of

end subroutine unit_test_native_rt_linalg

!===============================================================================

subroutine unit_test_native(npass, nfail)

	! The native backend.  These only check the diagnostics and the LLVM IR,
	! which doesn't need a C compiler.  Linking and running the compiled
	! programs and comparing their output with the interpreter's is
	! `utils/test-transpile.sh --backend native`.  Without LLVM there is
	! nothing to test, besides saying so

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'native backend'

	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	if (.not. native_available) then
		tests = [native_ndiags('let x = 1;') == 1]
		call unit_test_coda(tests, label//' (no LLVM)', npass, nfail)
		return
	end if

	tests = &
		[   &
			! The top-level statements are main(), and printing is a call of the
			! runtime
			index(native_ir('println("hi");'), 'i32 @main(i32') > 0, &
			index(native_ir('println("hi");'), '@sy_println') > 0, &
			index(native_ir('println("hi");'), 'declare void @sy_println(') > 0, &

			! A string literal is a constant of the program
			index(native_ir('println("needle");'), 'needle') > 0, &

			! The program's result is printed unless it's quiet.  A literal is
			! folded into the call, so only the call is there
			index(native_ir('1 + 2;'), '@sy_result') > 0, &

			! No program is compiled when there is an unsupported construct
			native_ir_is_empty('let a = [1, 2]; for x in a[0] { }'), &

			! A runtime error says where it is: the table of the locations of the
			! statements and the stack of the calls are handed to the runtime
			index(native_ir('fn f(n: i32): i32 { if (n == 0) { return 0; } return f(n - 1) + 1; } ' &
				//'println(f(3));'), '@sy_frames_grow') > 0, &
			index(native_ir('println(std::args());'), '@sy_set_trace') > 0, &

			! By default, a subscript isn't checked, even in a build with
			! SYNTRAN_BOUNDS_CHECK
			index(native_ir('let a = [1, 2, 3]; let i = size(std::args()); println(a[i]);'), &
				'@sy_oob') == 0, &

			! But a compiled program can check or not, whatever the build
			index(native_ir('let a = [1, 2, 3]; let i = size(std::args()); println(a[i]);', &
				.true.), '@sy_oob') > 0, &
			index(native_ir('let a = [1, 2, 3]; let i = size(std::args()); println(a[i]);', &
				.true.), '@sy_set_bounds') > 0, &
			index(native_ir('let a = [1, 2, 3]; let i = size(std::args()); println(a[i]);', &
				.false.), '@sy_oob') == 0, &
			index(native_ir('let a = [1, 2, 3]; let i = size(std::args()); println(a[i]);', &
				.false.), '@sy_set_bounds') == 0, &

			! A step of zero is an error of the loop or the array, which the code checks for
			index(native_ir('let s = 0; for i in [0: s: 5] { println(i); }'), &
				'for loop step is 0') > 0, &
			index(native_ir('let s = 0; let a = [0: s: 5]; println(a);'), 'array step is 0') > 0, &
			index(native_ir('let s = 0.0; for i in [0.0: s: 5.0] { println(i); }'), &
				'for loop step is 0.0') > 0, &

			! A fn is compiled, and the optimizer sees through a call of it
			index(native_ir('fn f(n: i32): i32 { return n + 1; } println(f(2));'), &
				'@sy_str_i32(i32 3)') > 0, &
			index(native_ir('let t = 0; for i in [0: 4] { t += i; } println(t);'), &
				'@sy_str_i32(i32 6)') > 0, &

			! Unsupported constructs are diagnosed once per statement
			diag_count_code(get_diags_native('let a = [1, 2]; for x in a[0] { } ' &
				//'for y in a[1] { }'), EC_NATIVE_UNSUPPORTED) == 2, &
			diag_has_text(get_diags_native('let a = [1, 2]; for x in a[0] { }'), &
				'not supported by the native backend'), &

			! An invalid program is not a native diagnostic
			.not. diag_has_code(get_diags_native('let x = ;'), EC_NATIVE_UNSUPPORTED), &

			! Arrays are heap objects made by the runtime, and so are the results
			! of operations on them
			index(native_ir('let a = [1, 2, 3]; println(a[1]);'), '@sy_arr_new') > 0, &
			index(native_ir('let a = [0: 4]; println(a);'), '@sy_arr_range_i32') > 0, &
			index(native_ir('let a = [1, 2]; let b = a + a; println(b);'), &
				'@sy_arr_like') > 0, &
			index(native_ir('let a = [1, 2, 3, 4, 5]; println(a[1: 3]);'), &
				'@sy_arr_slice') > 0, &

			! Operators on arrays are one loop, which reads a slice in place instead
			! of copying it.  A slice is never copied, and whole arrays have no views
			index(native_ir('let u = 1.0 * [0: 9]; let v = u[1: 8] * 2.0 + u[0: 7]; println(v);'), &
				'@sy_slice_view') > 0, &
			index(native_ir('let u = 1.0 * [0: 9]; let v = u[1: 8] * 2.0 + u[0: 7]; println(v);'), &
				'@sy_arr_slice(') == 0, &
			index(native_ir('let u = 1.0 * [0: 9]; let v = u * 2.0 + u; println(v);'), &
				'@sy_slice_view') == 0, &

			! A fn can take and return an array, which it owns a copy of
			index(native_ir('fn f(a: [i32; :]): [i32; :] { a[0] = 1; return a; } ' &
				//'println(f([1, 2]));'), '@sy_arr_dup') > 0, &

			! A `switch` is compiled
			.not. native_ir_is_empty('let x = 2; switch x { case 1 { println("a"); } ' &
				//'default { println("b"); } }'), &

			! A matrix product and the linear algebra fns are compiled, and call the runtime
			index(native_ir('let a = [1.0, 2.0, 3.0, 4.0; 2, 2]; println(a @ a);'), &
				'@sy_matmul') > 0, &
			index(native_ir('let a = [1.0, 2.0, 3.0, 4.0; 2, 2]; println(std::transpose(a));'), &
				'@sy_transpose') > 0, &
			index(native_ir('let a = [1.0, 2.0, 3.0, 4.0; 2, 2]; let b = [1.0, 2.0]; ' &
				//'println(std::solve(a, b));'), '@sy_solve') > 0, &
			index(native_ir('println(sind(30.0), cosd(60.0), tand(45.0));'), &
				'@sy_sind_f64') > 0, &
			index(native_ir('println(std::format("{:5}|", 7));'), '@sy_format_join') > 0, &
			.not. diag_has_code(get_diags_native('let a = [1, 2]; a = 3;'), EC_NATIVE_UNSUPPORTED), &

			! A reduction along a dimension or with a mask is done by the runtime
			index(native_ir('let a = [1, 2, 3, 4; 2, 2]; println(sum(a, 0), sum(a, a > 1));'), &
				'@sy_arr_reduce') > 0, &

			! The subscripts of the result of a call, and a slice of a member
			index(native_ir('fn f(): [i32; :] { return [1, 2]; } println(f()[1]);'), &
				'@sy_arr_new') > 0, &
			index(native_ir('struct P { d: [i32; :], } let p = P{d = [1, 2, 3]}; ' &
				//'p.d[0: 2] += 1; println(p.d[1: 3]);'), '@sy_arr_slice_set') > 0, &

			! The arguments of the program come from main()
			index(native_ir('println(std::args());'), '@sy_args') > 0, &

			! A struct is a heap object that the runtime describes, and a method is a
			! fn that takes its receiver by reference
			index(native_ir('struct P { x: i32, } let p = P{x = 1}; println(p);'), &
				'@sy_struct_new') > 0, &
			index(native_ir('struct P { x: i32, } let p = P{x = 1}; println(p);'), &
				'@sy_struct_str') > 0, &
			.not. native_ir_is_empty('struct C { n: i32, fn inc() { n += 1; } } ' &
				//'let c = C{n = 0}; c.inc(); c.inc(); println(c.n);'), &
			index(native_ir('struct P { x: i32, } let p = P{x = 1}; let q = p; ' &
				//'q.x = 2; println(p.x);'), '@sy_struct_dup') > 0, &

			! An optional struct can be `null`, which a member access checks for
			index(native_ir('struct N { v: i32, next: ?N, } let n = N{v = 1, next = null}; ' &
				//'println(n.v);'), 'cannot access a member of null') > 0, &

			! An enum is the index of its variant, and its names are a table
			index(native_ir('enum E { A, B = 5, } let e = E.B; println(i32(e), e);'), &
				'E.B') > 0, &
			.not. native_ir_is_empty('enum E { A, B, } let a = [E.A, E.B]; println(a);'), &

			! The fns that look at the stack of calls are compiled
			.not. native_ir_is_empty('fn f(): str { return std::caller(); } println(f()); ' &
				//'std::print_trace("x"); println(std::stack_trace(1));'), &

			! A subscript of the result of a call through a fn pointer variable
			.not. native_ir_is_empty('fn mk(n: i32): [i32; :] { return [n, n + 1]; } ' &
				//'let f = mk; println(f(3)[1]);'), &

			! std::PI is a constant.  LLVM 18 prints it as 0x400921FB54442D18, and
			! newer LLVMs as f0x400921FB54442D18
			index(native_ir('println(std::PI);'), '0x400921FB54442D18') > 0, &

			! A fn pointer is the address of a fn, which can be a variable, a
			! parameter, or a member of a struct.  It prints as its type
			.not. native_ir_is_empty('fn sq(x: i32): i32 { return x * x; } ' &
				//'let f = sq; println(f(3));'), &
			.not. native_ir_is_empty('fn sq(x: i32): i32 { return x * x; } ' &
				//'fn app(g: fn(i32): i32, x: i32): i32 { return g(x); } println(app(sq, 4));'), &
			.not. native_ir_is_empty('fn g(): i32 { return 1; } ' &
				//'struct S { f: fn(): i32, } let s = S{f = g}; println(s.f());'), &
			index(native_ir('fn sq(x: i32): i32 { return x * x; } let f = sq; println(f);'), &
				'fn(i32): i32') > 0, &
			.not. native_ir_is_empty('fn a(): i32 { return 1; } fn b(): i32 { return 2; } ' &
				//'let f = a; println(f == b);'), &

			! A file handle is a heap object that the runtime makes, and writing
			! and reading it are calls of the runtime
			index(native_ir('let f = open("x.txt", "w"); writeln(f, 1); close(f);'), &
				'@sy_file_open') > 0, &
			index(native_ir('let f = open("x.txt", "w"); writeln(f, 1); close(f);'), &
				'@sy_file_wi32') > 0, &
			index(native_ir('let f = open("x.txt", "r"); while not eof(f) { println(readln(f)); } ' &
				//'close(f);'), '@sy_file_readln') > 0, &
			index(native_ir('let f = open("x.bin", "wb"); std::write(f, [1.5, 2.5]); close(f);'), &
				'@sy_file_warr') > 0, &
			.not. native_ir_is_empty('let f = std::try_open("x", "r"); println(f.is_open, f.eof, ' &
				//'f.name, std::exists("x"));'), &
			.not. native_ir_is_empty('let f = open("x.bin", "rb"); println(std::read_i32(f), ' &
				//'std::read_f64(f, 2));'), &
			.not. native_ir_is_empty('writeln(std::OUT, "hi"); let s = readln(); println(eof());'), &

			! An `if` used as a value, which owns a str, array, or struct that it's made
			! from a variable's
			.not. native_ir_is_empty('let s = "x"; let a = [1]; let c = true; ' &
				//'println(if c {s} else {"y"}, if c {a} else {[2]});'), &
			.not. native_ir_is_empty('struct P{v:i32,} let p = P{v = 1}; ' &
				//'let m = if true {null} else {p}; println(m == null);'), &

			! A module that is imported twice, directly and through another module, has
			! each of its fns parsed twice under one name
			native_file_ok('src/tests/test-src/modules/test-fn-diamond.syntran'), &
			native_file_ok('src/tests/test-src/modules/test-fn-diamond-qual.syntran') &
		]

	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_native

!===============================================================================

subroutine unit_test_args(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'std::args() intrinsic function'

	logical, allocatable :: tests(:)
	type(string_vector_t) :: script_args

	write(*,*) 'Unit testing '//label//' ...'

	! Test with no arguments
	script_args = new_string_vector()
	tests = &
		[   &
			eval_with_args('size(std::args());', script_args) == '0', &
			eval_with_args('let a = std::args(); size(a);', script_args) == '0' &
		]
	call unit_test_coda(tests, label//' (empty)', npass, nfail)

	! Test with arguments
	script_args = new_string_vector()
	call script_args%push('hello')
	call script_args%push('world')
	call script_args%push('42')

	tests = &
		[   &
			eval_with_args('size(std::args());', script_args) == '3', &
			eval_with_args('let a = std::args(); a[0];', script_args) == 'hello', &
			eval_with_args('let a = std::args(); a[1];', script_args) == 'world', &
			eval_with_args('let a = std::args(); a[2];', script_args) == '42', &
			eval_with_args('let a = std::args(); size(a);', script_args) == '3' &
		]
	call unit_test_coda(tests, label//' (with args)', npass, nfail)

	! Test with string containing spaces
	script_args = new_string_vector()
	call script_args%push('hello world')
	call script_args%push('foo bar baz')

	tests = &
		[   &
			eval_with_args('size(std::args());', script_args) == '2', &
			eval_with_args('let a = std::args(); a[0];', script_args) == 'hello world', &
			eval_with_args('let a = std::args(); a[1];', script_args) == 'foo bar baz', &
			eval_with_args('let a = std::args(); len(a[0]);', script_args) == '11' &
		]
	call unit_test_coda(tests, label//' (with spaces)', npass, nfail)

	! Test that user can define their own args() function
	tests = &
		[   &
			eval('fn args(): i32 { return 42; } args();') == '42' &
		]
	call unit_test_coda(tests, label//' (user-defined args)', npass, nfail)

	! Test coexistence of std::args() and user-defined args() in the same program
	script_args = new_string_vector()
	call script_args%push('foo')
	call script_args%push('bar')

	tests = &
		[   &
			eval_with_args('fn args(): i32 { return 42; } args() + size(std::args());', &
				script_args) == '44', &
			eval_with_args('fn args(): str { return "hello"; } let a = std::args(); args() + a[0];', &
				script_args) == 'hellofoo' &
		]
	call unit_test_coda(tests, label//' (coexistence)', npass, nfail)

end subroutine unit_test_args

!===============================================================================

subroutine unit_tests(iostat)

	implicit none

	integer, intent(out) :: iostat

	!********

	integer :: npass, nfail

	write(*,*) repeat('=', 60)
	write(*,*) 'Running syntran unit tests ...'
	write(*,*)

	npass = 0
	nfail = 0

	if (run_group('levenshtein')) call unit_test_levenshtein(npass, nfail)
	if (run_group('synup')) call unit_test_synup(npass, nfail)
	if (run_group('overload_display_name')) call unit_test_overload_display_name(npass, nfail)
	if (run_group('unqualified_name')) call unit_test_unqualified_name(npass, nfail)
	if (run_group('bbcode_escape')) call unit_test_bbcode_escape(npass, nfail)
	if (run_group('help_topic')) call unit_test_help_topic(npass, nfail)
	if (run_group('bin_arith')) call unit_test_bin_arith(npass, nfail)
	if (run_group('paren_arith')) call unit_test_paren_arith(npass, nfail)
	if (run_group('unary_arith')) call unit_test_unary_arith(npass, nfail)
	if (run_group('bool')) call unit_test_bool(npass, nfail)
	if (run_group('comparisons')) call unit_test_comparisons(npass, nfail)
	if (run_group('comp_f32')) call unit_test_comp_f32(npass, nfail)
	if (run_group('comp_f64')) call unit_test_comp_f64(npass, nfail)
	if (run_group('bad_syntax')) call unit_test_bad_syntax(npass, nfail)
	if (run_group('return_paths')) call unit_test_return_paths(npass, nfail)
	if (run_group('error_codes')) call unit_test_error_codes(npass, nfail)
	if (run_group('transpile')) call unit_test_transpile(npass, nfail)
	if (run_group('native_rt')) call unit_test_native_rt(npass, nfail)
	if (run_group('native_rt_format')) call unit_test_native_rt_format(npass, nfail)
	if (run_group('native_rt_linalg')) call unit_test_native_rt_linalg(npass, nfail)
	if (run_group('native')) call unit_test_native(npass, nfail)
	if (run_group('runtime_errors')) call unit_test_runtime_errors(npass, nfail)
	if (run_group('bounds_check')) call unit_test_bounds_check(npass, nfail)
	if (run_group('blas_vendor')) call unit_test_blas_vendor(npass, nfail)
	if (run_group('runtime_traces')) call unit_test_runtime_traces(npass, nfail)
	if (run_group('syntax_only')) call unit_test_syntax_only(npass, nfail)
	if (run_group('eval_api')) call unit_test_eval_api(npass, nfail)
	if (run_group('error_locations')) call unit_test_error_locations(npass, nfail)
	if (run_group('dir_unreadable_errors')) call unit_test_dir_unreadable_errors(npass, nfail)
	if (run_group('fuzz_regressions')) call unit_test_fuzz_regressions(npass, nfail)
	if (run_group('assignment')) call unit_test_assignment(npass, nfail)
	if (run_group('comments')) call unit_test_comments(npass, nfail)
	if (run_group('blocks')) call unit_test_blocks(npass, nfail)
	if (run_group('f32_1')) call unit_test_f32_1(npass, nfail)
	if (run_group('f64_1')) call unit_test_f64_1(npass, nfail)
	if (run_group('str')) call unit_test_str(npass, nfail)
	if (run_group('raw_str')) call unit_test_raw_str(npass, nfail)
	if (run_group('substr')) call unit_test_substr(npass, nfail)
	if (run_group('if_else')) call unit_test_if_else(npass, nfail)
	if (run_group('if_expr')) call unit_test_if_expr(npass, nfail)
	if (run_group('for_1')) call unit_test_for_1(npass, nfail)
	if (run_group('for')) call unit_test_for(npass, nfail)
	if (run_group('while')) call unit_test_while(npass, nfail)
	if (run_group('var_scopes')) call unit_test_var_scopes(npass, nfail)
	if (run_group('f32_2')) call unit_test_f32_2(npass, nfail)
	if (run_group('array_i32_1')) call unit_test_array_i32_1(npass, nfail)
	if (run_group('array_i32_2')) call unit_test_array_i32_2(npass, nfail)
	if (run_group('array_f32_1')) call unit_test_array_f32_1(npass, nfail)
	if (run_group('array_f32_2')) call unit_test_array_f32_2(npass, nfail)
	if (run_group('array_str')) call unit_test_array_str(npass, nfail)
	if (run_group('array_bool')) call unit_test_array_bool(npass, nfail)
	if (run_group('nd_i32')) call unit_test_nd_i32(npass, nfail)
	if (run_group('intr_fns')) call unit_test_intr_fns(npass, nfail)
	if (run_group('intr_id_coverage')) call unit_test_intr_id_coverage(npass, nfail)
	if (run_group('fns')) call unit_test_fns(npass, nfail)
	if (run_group('repl_fns')) call unit_test_repl_fns(npass, nfail)
	if (run_group('repl_directives')) call unit_test_repl_directives(npass, nfail)
	if (run_group('repl_structs')) call unit_test_repl_structs(npass, nfail)
	if (run_group('linalg_fns')) call unit_test_linalg_fns(npass, nfail)
	if (run_group('comp_ass')) call unit_test_comp_ass(npass, nfail)
	if (run_group('comp_ass_arr')) call unit_test_comp_ass_arr(npass, nfail)
	if (run_group('io')) call unit_test_io(npass, nfail)
	if (run_group('format')) call unit_test_format(npass, nfail)
	if (run_group('i64')) call unit_test_i64(npass, nfail)
	if (run_group('include')) call unit_test_include(npass, nfail)
	if (run_group('rhs_slc_1')) call unit_test_rhs_slc_1(npass, nfail)
	if (run_group('arr_comp')) call unit_test_arr_comp(npass, nfail)
	if (run_group('arr_op')) call unit_test_arr_op(npass, nfail)
	if (run_group('lhs_slc_1')) call unit_test_lhs_slc_1(npass, nfail)
	if (run_group('control')) call unit_test_control(npass, nfail)
	if (run_group('switch')) call unit_test_switch(npass, nfail)
	if (run_group('struct')) call unit_test_struct(npass, nfail)
	if (run_group('struct_arr1')) call unit_test_struct_arr1(npass, nfail)
	if (run_group('struct_arr2')) call unit_test_struct_arr2(npass, nfail)
	if (run_group('struct_arr3')) call unit_test_struct_arr3(npass, nfail)
	if (run_group('struct_str')) call unit_test_struct_str(npass, nfail)
	if (run_group('struct_str_sub')) call unit_test_struct_str_sub(npass, nfail)
	if (run_group('struct_long')) call unit_test_struct_long(npass, nfail)
	if (run_group('methods')) call unit_test_methods(npass, nfail)
	if (run_group('ufcs')) call unit_test_ufcs(npass, nfail)
	if (run_group('enum')) call unit_test_enum(npass, nfail)
	if (run_group('enum_long')) call unit_test_enum_long(npass, nfail)
	if (run_group('f64_mix')) call unit_test_f64_mix(npass, nfail)
	if (run_group('literals')) call unit_test_literals(npass, nfail)
	if (run_group('bitwise')) call unit_test_bitwise(npass, nfail)
	if (run_group('bit_ass')) call unit_test_bit_ass(npass, nfail)
	if (run_group('bitwise_2')) call unit_test_bitwise_2(npass, nfail)
	if (run_group('ref')) call unit_test_ref(npass, nfail)
	if (run_group('move')) call unit_test_move(npass, nfail)
	if (run_group('system')) call unit_test_system(npass, nfail)
	if (run_group('lex_dump')) call unit_test_lex_dump(npass, nfail)
	if (run_group('parse_dump')) call unit_test_parse_dump(npass, nfail)
	if (run_group('recursion')) call unit_test_recursion(npass, nfail)
	if (run_group('args')) call unit_test_args(npass, nfail)
	if (run_group('reshape')) call unit_test_reshape(npass, nfail)
	if (run_group('transpose')) call unit_test_transpose(npass, nfail)
	if (run_group('shape')) call unit_test_shape(npass, nfail)
	if (run_group('modules')) call unit_test_modules(npass, nfail)
	if (run_group('dict')) call unit_test_dict(npass, nfail)

	! TODO: add tests that mock interpreting one line at a time (as opposed to
	! whole files)

	if (run_group('pow_scalar')) call unit_test_pow_scalar(npass, nfail)
	if (run_group('mixed_i32i64')) call unit_test_mixed_i32i64(npass, nfail)
	if (run_group('arr_binop')) call unit_test_arr_binop(npass, nfail)
	if (run_group('bool_arr_binop')) call unit_test_bool_arr_binop(npass, nfail)
	if (run_group('native_array_ctor')) call unit_test_native_array_ctor(npass, nfail)
	if (run_group('mixed_float_int')) call unit_test_mixed_float_int(npass, nfail)
	if (run_group('deep_recursion')) call unit_test_deep_recursion(npass, nfail)
	if (run_group('matmul')) call unit_test_matmul(npass, nfail)

	call log_test_summary(npass, nfail)
	iostat = nfail

end subroutine unit_tests

!===============================================================================

!===============================================================================

subroutine unit_test_pow_scalar(npass, nfail)

	! Same-type scalar ** tests (exercises OP_POW_* specialized opcodes).
	! Existing tests cover mixed-type power (i64**i32, etc.) and array power;
	! these add same-type scalar cases not previously tested.

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'scalar power (specialized opcodes)'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! i32 ** i32 (existing tests only have compound **= or mixed types)
			eval('2 ** 10;')  == '1024', &
			eval('3 ** 3;')   == '27',   &
			eval('2 ** 0;')   == '1',    &
			! i64 ** i64 (existing tests have i64**i32 mixed, not same-type)
			eval('i64(200000) ** i64(2);') == '40000000000', &
			eval('i64(3) ** i64(10);')     == '59049',       &
			! f32 ** f32 (4.0f is f32, 0.5f is f32)
			eval('abs(4.0f ** 0.5f - 2.0f) < 1.0e-5f;') == 'true', &
			! f64 ** f64 (undecorated 2.0 is f64 in Syntran)
			eval('abs(4.0 ** 0.5 - 2.0) < 1.0e-12;') == 'true', &
			eval('abs(9.0 ** 0.5 - 3.0) < 1.0e-12;') == 'true', &
			.false.  &
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_pow_scalar

!===============================================================================

subroutine unit_test_mixed_i32i64(npass, nfail)

	! Mixed i32/i64 scalar arithmetic and comparisons (exercises OP_*_I32_I64
	! and OP_*_I64_I32 specialized opcodes).

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'mixed i32/i64 (specialized opcodes)'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Arithmetic: i32 op i64 -> i64
			eval('let a = i32(3); let b = i64(5); a + b;') == '8', &
			eval('let a = i32(3); let b = i64(5); a - b;') == '-2', &
			eval('let a = i32(3); let b = i64(5); a * b;') == '15', &
			eval('let a = i32(10); let b = i64(3); a / b;') == '3', &
			eval('let a = i32(10); let b = i64(3); a % b;') == '1', &
			! Arithmetic: i64 op i32 -> i64
			eval('let a = i64(8123123123); let b = i32(3); a + b;') == '8123123126', &
			eval('let a = i64(8123123123); let b = i32(3); a - b;') == '8123123120', &
			eval('let a = i64(8123123123); let b = i32(2); a * b;') == '16246246246', &
			eval('let a = i64(8123123123); let b = i32(3); a / b;') == '2707707707', &
			eval('let a = i64(8123123123); let b = i32(3); a % b;') == '2', &
			! Comparisons: i32 op i64
			eval('let a = i32(3); let b = i64(5); a < b;')  == 'true',  &
			eval('let a = i32(5); let b = i64(3); a < b;')  == 'false', &
			eval('let a = i32(3); let b = i64(5); a <= b;') == 'true',  &
			eval('let a = i32(3); let b = i64(3); a <= b;') == 'true',  &
			eval('let a = i32(5); let b = i64(3); a > b;')  == 'true',  &
			eval('let a = i32(3); let b = i64(5); a > b;')  == 'false', &
			eval('let a = i32(5); let b = i64(3); a >= b;') == 'true',  &
			eval('let a = i32(3); let b = i64(3); a >= b;') == 'true',  &
			eval('let a = i32(3); let b = i64(3); a == b;') == 'true',  &
			eval('let a = i32(3); let b = i64(4); a == b;') == 'false', &
			eval('let a = i32(3); let b = i64(4); a != b;') == 'true',  &
			eval('let a = i32(3); let b = i64(3); a != b;') == 'false', &
			! Comparisons: i64 op i32
			eval('let a = i64(5); let b = i32(3); a < b;')  == 'false', &
			eval('let a = i64(3); let b = i32(5); a < b;')  == 'true',  &
			eval('let a = i64(3); let b = i32(3); a <= b;') == 'true',  &
			eval('let a = i64(5); let b = i32(3); a > b;')  == 'true',  &
			eval('let a = i64(3); let b = i32(3); a >= b;') == 'true',  &
			eval('let a = i64(3); let b = i32(3); a == b;') == 'true',  &
			eval('let a = i64(3); let b = i32(4); a != b;') == 'true',  &
			.false.  &
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_mixed_i32i64

!===============================================================================

subroutine unit_test_arr_binop(npass, nfail)

	! Same-type f64 array binop tests that aren't covered elsewhere.
	! (i32/f32/i64 array arithmetic and comparisons are tested in
	! unit_test_arr_op and unit_test_arr_comp; f64 array +, <, > are also
	! there.  Only the remaining f64 array ops are genuinely new.)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'f64 array binops (specialized opcodes)'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! f64 array arithmetic (undecorated 2.0 is f64 in Syntran)
			eval('all([4.0, 9.0] - [1.0, 4.0] == [3.0, 5.0]);') == 'true', &
			eval('all([2.0, 3.0] * [4.0, 5.0] == [8.0, 15.0]);') == 'true', &
			eval('all([9.0, 6.0] / [3.0, 2.0] == [3.0, 3.0]);')  == 'true', &
			eval('all([7.0, 5.0] % [3.0, 2.0] == [1.0, 1.0]);')  == 'true', &
			! f64 array comparisons not covered by existing tests (<=, >=, ==, !=)
			eval('[1.0, 2.0] <= [1.0, 1.0];') == '[true, false]', &
			eval('[2.0, 1.0] >= [1.0, 2.0];') == '[true, false]', &
			eval('[1.0, 2.0] == [1.0, 3.0];') == '[true, false]', &
			eval('[1.0, 2.0] != [1.0, 3.0];') == '[false, true]', &
			.false.  &
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_arr_binop

!===============================================================================

subroutine unit_test_bool_arr_binop(npass, nfail)

	! Bool array binop tests (OP_ARR_BINOP with bool element type).
	! Exercises the bool_type extension in arr_binop_typed_opcode and
	! do_array_binop_typed (==, !=, and, or for bool arrays).

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'bool array binops (specialized opcodes)'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! ==: element-wise bool equality
			eval('[true, false, true] == [true, true, false];')  == '[true, false, false]', &
			eval('[false, false] == [false, true];')             == '[true, false]', &
			! !=: element-wise bool inequality
			eval('[true, false, true] != [true, true, false];')  == '[false, true, true]', &
			! and: element-wise logical and
			eval('[true, false, true] and [true, true, false];') == '[true, false, false]', &
			! or: element-wise logical or
			eval('[true, false, true] or [false, false, true];') == '[true, false, true]', &
			! all/any over bool array binop result
			eval('all([true, true] == [true, true]);')           == 'true', &
			eval('any([false, true] != [true, true]);')          == 'true', &
			.false.  &
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_bool_arr_binop

!===============================================================================

subroutine unit_test_native_array_ctor(npass, nfail)

	! Tests for OP_UNIF_ARRAY_NAT (uniform-fill arrays) and OP_BOUND_ARRAY_NAT
	! (integer range arrays), which bypass eval_array_expr.

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'native array construction (unif + bound)'

	logical, parameter :: quiet = .true.
	real(kind = 8), parameter :: tol = 1.d-10
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! unif_array: bool fill
			eval('let a = [false; 4]; all(a == [false, false, false, false]);') == 'true', &
			eval('let a = [true; 3];  all(a == [true, true, true]);')           == 'true', &
			! unif_array: i32 fill
			eval('let a = [7; 5]; sum(a);')                                     == '35', &
			eval('let a = [0; 0]; size(a, 0);')                                 == '0', &
			! unif_array: i64 fill
			eval('let a = [1''i64; 4]; sum(a);')                              == '4', &
			! unif_array: f32 fill
			abs(eval_f32('let a = [0.5f; 4]; sum(a);', quiet) - 2.0) < real(tol, 4), &
			! unif_array: f64 fill
			abs(eval_f64('let a = [1.0; 3]; sum(a);', quiet) - 3.d0) < tol, &
			! unif_array: 2D
			eval('let a = [9; 2, 3]; size(a, 0);')                             == '2', &
			eval('let a = [9; 2, 3]; size(a, 1);')                             == '3', &
			eval('let a = [9; 2, 3]; a[0, 1];')                                == '9', &
			! unif_array: rank above OP_UNIF_ARRAY_NAT's native buffer size
			! (MAX_NAT_UNIF_RANK) must fall back to OP_NEW_ARRAY instead of
			! overflowing the native handler's fixed-size local buffer
			eval('let a = [9; 2,2,2,2,2,2,2,2,2]; a[0,0,0,0,0,0,0,0,0];')       == '9', &
			eval('let a = [9; 2,2,2,2,2,2,2,2,2]; size(a, 8);')                == '2', &
			! bound_array: i32
			eval('let a = [0:5]; a[0];')                                        == '0', &
			eval('let a = [0:5]; a[4];')                                        == '4', &
			eval('let a = [0:5]; size(a, 0);')                                  == '5', &
			eval('let a = [3:8]; sum(a);')                                       == '25', &
			eval('let a = [5:5]; size(a, 0);')                                  == '0', &
			eval('let a = [5:3]; size(a, 0);')                                  == '0', &
			! bound_array: i64
			eval('let a = [0''i64 : 5''i64]; a[4];')                       == '4', &
			eval('let a = [0''i64 : 4''i64]; sum(a);')                     == '6', &
			.false.  &
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_native_array_ctor

!===============================================================================

subroutine unit_test_mixed_float_int(npass, nfail)

	! Mixed float/integer scalar arithmetic and comparison tests.
	! Exercises OP_*_F32_I32, OP_*_I32_F32, OP_*_F32_I64, OP_*_I64_F32,
	! OP_*_F64_I32, OP_*_I32_F64, OP_*_F64_I64, OP_*_I64_F64.
	! Note: == and != are NOT valid between mixed float/int types in syntran.

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'mixed float/int (specialized opcodes)'

	logical, parameter :: quiet = .true.
	real(kind = 8), parameter :: tol = 1.d-10
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! --- f64 op i32 ---
			abs(eval_f64('2.0 + 3;',  quiet) - 5.d0)  < tol, &
			abs(eval_f64('2.0 - 3;',  quiet) + 1.d0)  < tol, &
			abs(eval_f64('2.0 * 3;',  quiet) - 6.d0)  < tol, &
			abs(eval_f64('7.0 / 2;',  quiet) - 3.5d0) < tol, &
			abs(eval_f64('7.0 % 3;',  quiet) - 1.d0)  < tol, &
			eval('2.0 < 3;',   quiet) == 'true',  &
			eval('3.0 <= 3;',  quiet) == 'true',  &
			eval('4.0 > 3;',   quiet) == 'true',  &
			eval('3.0 >= 4;',  quiet) == 'false', &
			! --- i32 op f64 ---
			abs(eval_f64('3 + 2.0;',  quiet) - 5.d0)  < tol, &
			abs(eval_f64('5 - 2.0;',  quiet) - 3.d0)  < tol, &
			abs(eval_f64('3 * 2.0;',  quiet) - 6.d0)  < tol, &
			abs(eval_f64('7 / 2.0;',  quiet) - 3.5d0) < tol, &
			abs(eval_f64('7 % 3.0;',  quiet) - 1.d0)  < tol, &
			eval('2 < 3.0;',   quiet) == 'true',  &
			eval('4 > 3.0;',   quiet) == 'true',  &
			eval('3 <= 3.0;',  quiet) == 'true',  &
			eval('3 >= 4.0;',  quiet) == 'false', &
			! --- f64 op i64 ---
			abs(eval_f64('2.0 + 3''i64;', quiet) - 5.d0) < tol, &
			abs(eval_f64('2.0 * 3''i64;', quiet) - 6.d0) < tol, &
			eval('2.0 < 3''i64;',  quiet) == 'true',  &
			eval('4.0 > 3''i64;',  quiet) == 'true',  &
			! --- i64 op f64 ---
			abs(eval_f64('3''i64 + 2.0;', quiet) - 5.d0) < tol, &
			abs(eval_f64('3''i64 * 2.0;', quiet) - 6.d0) < tol, &
			eval('2''i64 < 3.0;',  quiet) == 'true',  &
			eval('4''i64 > 3.0;',  quiet) == 'true',  &
			! --- f32 op i32 ---
			abs(eval_f32('2.0f + 3;', quiet) - 5.0) < real(tol, 4), &
			abs(eval_f32('2.0f * 3;', quiet) - 6.0) < real(tol, 4), &
			abs(eval_f32('7.0f / 2;', quiet) - 3.5) < real(tol, 4), &
			eval('2.0f < 3;',  quiet) == 'true',  &
			eval('4.0f > 3;',  quiet) == 'true',  &
			! --- i32 op f32 ---
			abs(eval_f32('3 + 2.0f;', quiet) - 5.0) < real(tol, 4), &
			abs(eval_f32('3 * 2.0f;', quiet) - 6.0) < real(tol, 4), &
			eval('2 < 3.0f;',  quiet) == 'true',  &
			eval('4 > 3.0f;',  quiet) == 'true',  &
			! --- f32 op i64 ---
			abs(eval_f32('2.0f + 3''i64;', quiet) - 5.0) < real(tol, 4), &
			eval('2.0f < 3''i64;',  quiet) == 'true',  &
			! --- i64 op f32 ---
			abs(eval_f32('3''i64 + 2.0f;', quiet) - 5.0) < real(tol, 4), &
			eval('2''i64 < 3.0f;',  quiet) == 'true',  &
			.false.  &
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_mixed_float_int

!===============================================================================

subroutine unit_test_deep_recursion(npass, nfail)

	! Test that the VM's growable call-frame / for-iterator / loop-context stacks
	! handle recursion and loop nesting well past their initial capacities.
	! The initial caps are INIT_FRAMES_CAP=64 and INIT_FORS_CAP=16; these tests
	! use depths large enough to trigger at least one doubling pass.

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'deep recursion / loop nesting (growable VM stacks)'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Recursion past INIT_FRAMES_CAP (64): sum_to(400) = 400*401/2 = 80200
			eval('fn sum_to(n: i32): i32 { if n <= 0 { return 0; } return n + sum_to(n - 1); } sum_to(400);') == '80200', &
			! Deeply nested for loops past INIT_FORS_CAP (16): 20 nested for loops,
			! each iterating once ([0:1] = one iteration in Syntran bound_array).
			! Body increments s; expect s == 1.
			eval('let s = 0;' // &
			     'for i0 in [0:1] { for i1 in [0:1] { for i2 in [0:1] { for i3 in [0:1] {' // &
			     'for i4 in [0:1] { for i5 in [0:1] { for i6 in [0:1] { for i7 in [0:1] {' // &
			     'for i8 in [0:1] { for i9 in [0:1] { for i10 in [0:1] { for i11 in [0:1] {' // &
			     'for i12 in [0:1] { for i13 in [0:1] { for i14 in [0:1] { for i15 in [0:1] {' // &
			     'for i16 in [0:1] { for i17 in [0:1] { for i18 in [0:1] { for i19 in [0:1] {' // &
			     's = s + 1; }}}}}}}}}}}}}}}}}}}}' // &
			     's;') == '1', &
			! Regression test: recursion past INIT_FRAMES_CAP (64) through a
			! by-ref method call whose receiver is subscripted (a[1]).  Each
			! live frame at depths > 64 carries frame_t%recv_slots, which
			! grow_frames() must move into the doubled frame array instead of
			! dropping -- otherwise OP_RET's by-ref writeback dereferences an
			! absent slots/pos optional in set_val (runtime_array.f90) once
			! the frame stack grows past its initial capacity.
			eval('struct C{n:i32, fn go(d:i32){ n += rec(d); }}' // &
			     'fn rec(d:i32):i32 { if (d <= 0) { return 0; } return rec(d-1); }' // &
			     'let a = [C{n=1}, C{n=2}]; a[1].go(200); a[1].n;') == '2', &
			.false.  &
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_deep_recursion

!===============================================================================

subroutine unit_test_matmul(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'matmul @ operator'

	logical, parameter :: quiet = .true.
	logical, allocatable :: tests(:)

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! ---- vector @ vector (dot product) -> scalar ----
			eval_i32('[1, 2, 3] @ [4, 5, 6];') == 1*4 + 2*5 + 3*6, &
			eval_i32('[0, 0, 0] @ [1, 2, 3];') == 0, &
			eval_i32('[3, 3] @ [3, 3];') == 18, &
			eval_i64('[i64(2), i64(3)] @ [i64(4), i64(5)];') == int(2*4 + 3*5, 8), &
			abs(eval_f32('[1.0f, 2.0f] @ [3.0f, 4.0f];') - (1.0*3.0 + 2.0*4.0)) < 1.0e-6, &
			abs(eval_f64('[1.0, 2.0] @ [3.0, 4.0];') - (1.0d0*3.0d0 + 2.0d0*4.0d0)) < 1.0d-12, &

			! ---- matrix @ vector -> vector ----
			eval('[1, 2, 3, 4; 2, 2] @ [1, 0];') == '[1, 2]', &
			eval('[1, 2, 3, 4; 2, 2] @ [0, 1];') == '[3, 4]', &
			eval('[1, 2, 3, 4; 2, 2] @ [1, 1];') == '[4, 6]', &
			eval('[1, 0, 0, 1; 2, 2] @ [5, 7];') == '[5, 7]',  &   ! identity

			! ---- vector @ matrix -> vector ----
			eval('[1, 0] @ [1, 2, 3, 4; 2, 2];') == '[1, 3]', &
			eval('[0, 1] @ [1, 2, 3, 4; 2, 2];') == '[2, 4]', &

			! ---- matrix @ matrix -> matrix (check element-by-element) ----
			! A = [[1,3],[2,4]], B = [[1,3],[2,4]], C = A*B = [[7,15],[10,22]]
			eval_i32('let c = [1, 2, 3, 4; 2, 2] @ [1, 2, 3, 4; 2, 2]; c[0,0];') == 7, &
			eval_i32('let c = [1, 2, 3, 4; 2, 2] @ [1, 2, 3, 4; 2, 2]; c[1,0];') == 10, &
			eval_i32('let c = [1, 2, 3, 4; 2, 2] @ [1, 2, 3, 4; 2, 2]; c[0,1];') == 15, &
			eval_i32('let c = [1, 2, 3, 4; 2, 2] @ [1, 2, 3, 4; 2, 2]; c[1,1];') == 22, &

			! identity: A @ I2 = A
			eval_i32('let a = [1, 2, 3, 4; 2, 2]; let b = [1, 0, 0, 1; 2, 2]; let c = a @ b; c[0,0];') == 1, &
			eval_i32('let a = [1, 2, 3, 4; 2, 2]; let b = [1, 0, 0, 1; 2, 2]; let c = a @ b; c[1,0];') == 2, &
			eval_i32('let a = [1, 2, 3, 4; 2, 2]; let b = [1, 0, 0, 1; 2, 2]; let c = a @ b; c[0,1];') == 3, &
			eval_i32('let a = [1, 2, 3, 4; 2, 2]; let b = [1, 0, 0, 1; 2, 2]; let c = a @ b; c[1,1];') == 4, &

			! ---- non-square matrices ----
			! A is 2x3 (col-major flat [1,2,3,4,5,6] = [[1,3,5],[2,4,6]])
			! B is 3x2 (col-major flat [7,8,9,10,11,12] = [[7,10],[8,11],[9,12]])
			! C = A @ B is 2x2: C[0,0]=1*7+3*8+5*9=76, C[1,0]=2*7+4*8+6*9=100
			!                    C[0,1]=1*10+3*11+5*12=103, C[1,1]=2*10+4*11+6*12=136
			eval_i32('let a = [1,2,3,4,5,6; 2,3]; let b = [7,8,9,10,11,12; 3,2]; let c = a @ b; c[0,0];') &
				== 1*7 + 3*8 + 5*9, &
			eval_i32('let a = [1,2,3,4,5,6; 2,3]; let b = [7,8,9,10,11,12; 3,2]; let c = a @ b; c[1,0];') &
				== 2*7 + 4*8 + 6*9, &
			eval_i32('let a = [1,2,3,4,5,6; 2,3]; let b = [7,8,9,10,11,12; 3,2]; let c = a @ b; c[0,1];') &
				== 1*10 + 3*11 + 5*12, &
			eval_i32('let a = [1,2,3,4,5,6; 2,3]; let b = [7,8,9,10,11,12; 3,2]; let c = a @ b; c[1,1];') &
				== 2*10 + 4*11 + 6*12, &

			! ---- chained @ ----
			eval_i32('[1, 2] @ ([2, 0, 0, 3; 2, 2] @ [1, 1]);') == 1*(2+0) + 2*(0+3), &

			! ---- precedence: @ binds like *, so a + b @ c = a + (b @ c) ----
			eval_i32('1 + [1, 0] @ [2, 3];') == 1 + 2, &

			! ---- float matrix @ vector ----
			eval('[1.0f, 0.0f, 0.0f, 1.0f; 2, 2] @ [3.0f, 5.0f];') &
				== '[3.000000E+00, 5.000000E+00]', &

			.false.  & ! no trailing comma needed
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_matmul

!===============================================================================

subroutine unit_test_reshape(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'std::reshape() intrinsic function'

	logical, allocatable :: tests(:)
	logical, parameter :: quiet = .true.

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Basic 1-D -> 2-D reshape: shape metadata
			eval('size(std::reshape([0,1,2,3,4,5], [2,3]), 0);', quiet) == '2', &
			eval('size(std::reshape([0,1,2,3,4,5], [2,3]), 1);', quiet) == '3', &

			! Element access -- column-major: m[r,c] = flat_index r + size(0)*c.
			! Must use a let binding; direct subscript of fn-call result not supported.
			eval('let m = std::reshape([0,1,2,3,4,5], [2,3]); m[0,0];', quiet) == '0', &
			eval('let m = std::reshape([0,1,2,3,4,5], [2,3]); m[1,0];', quiet) == '1', &
			eval('let m = std::reshape([0,1,2,3,4,5], [2,3]); m[0,1];', quiet) == '2', &
			eval('let m = std::reshape([0,1,2,3,4,5], [2,3]); m[1,2];', quiet) == '5', &

			! Identity reshape (1-D to 1-D, same length)
			eval('let v = std::reshape([0,1,2,3,4,5], [6]); v[5];', quiet) == '5', &
			eval('size(std::reshape([0,1,2,3,4,5], [6]), 0);', quiet) == '6', &

			! A runtime value inside the shape literal is fine
			eval('let n = 3; size(std::reshape([0,1,2,3,4,5], [2, n]), 1);', quiet) == '3', &

			! With `use std::*;`, the prefix is optional.  User fns and legacy
			! intrinsics are not shadowed by it
			eval('use std::*; size(reshape([0,1,2,3,4,5], [2,3]), 1);', quiet) == '3', &
			eval('use std::*; size(transpose(reshape([0,1,2,3,4,5], [2,3])), 0);', quiet) == '3', &
			eval('use std::*; fn shape(): i32 { return 7; } shape();', quiet) == '7', &
			eval('use std::*; abs(-3);', quiet) == '3', &

			! `use std::name;` is the same, but for one name only
			eval('use std::reshape; size(reshape([0,1,2,3,4,5], [2,3]), 1);', quiet) == '3', &
			eval('use std::reshape; use std::transpose; ' &
				//'size(transpose(reshape([0,1,2,3,4,5], [2,3])), 0);', quiet) == '3', &
			eval('use std::shape; fn shape(): i32 { return 7; } shape();', quiet) == '7', &
			diag_has_code(get_diags( &
				'use std::reshape; let t = transpose([1,2,3,4]);'), EC_STD_ONLY_FN), &

			! sum() of reshaped array (sum works on a temporary directly)
			eval('sum(std::reshape([0,1,2,3,4,5], [3,2]));', quiet) == '15', &

			! 3-D reshape: size queries
			eval('size(std::reshape([0,1,2,3,4,5,6,7], [2,2,2]), 0);', quiet) == '2', &
			eval('size(std::reshape([0,1,2,3,4,5,6,7], [2,2,2]), 1);', quiet) == '2', &
			eval('size(std::reshape([0,1,2,3,4,5,6,7], [2,2,2]), 2);', quiet) == '2', &

			! f32 element type preserved
			eval('let m = std::reshape([1.0f, 2.0f, 3.0f, 4.0f], [2, 2]); i32(m[0, 1]);', quiet) == '3', &

			! Reshape of a range array (upper bound is exclusive, so [0:6] = 6 elements)
			eval('size(std::reshape([0:6], [2,3]), 0);', quiet) == '2', &
			eval('let m = std::reshape([0:6], [2,3]); m[1,2];', quiet) == '5', &

			! User can still define their own reshape() function without std::
			eval('fn reshape(): i32 { return 99; } reshape();', quiet) == '99', &

			.false.  &  ! no trailing comma needed
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_reshape

!===============================================================================

subroutine unit_test_transpose(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'std::transpose() intrinsic function'

	logical, allocatable :: tests(:)
	logical, parameter :: quiet = .true.

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Shape swap: transpose of 2x3 is 3x2
			eval('size(std::transpose(std::reshape([0,1,2,3,4,5],[2,3])),0);', quiet) == '3', &
			eval('size(std::transpose(std::reshape([0,1,2,3,4,5],[2,3])),1);', quiet) == '2', &

			! Element permutation (column-major).
			! m = [0,1,2; 3,4,5] (2x3): m[1,0]=1, m[0,1]=2, m[1,2]=5
			! t = transpose(m) (3x2): t[0,1]=m[1,0]=1, t[1,0]=m[0,1]=2, t[2,1]=m[1,2]=5
			eval('let m = std::reshape([0,1,2,3,4,5],[2,3]); let t = std::transpose(m); t[0,0];', quiet) == '0', &
			eval('let m = std::reshape([0,1,2,3,4,5],[2,3]); let t = std::transpose(m); t[0,1];', quiet) == '1', &
			eval('let m = std::reshape([0,1,2,3,4,5],[2,3]); let t = std::transpose(m); t[1,0];', quiet) == '2', &
			eval('let m = std::reshape([0,1,2,3,4,5],[2,3]); let t = std::transpose(m); t[2,1];', quiet) == '5', &

			! Square matrix: transpose of 2x2 [0,1;2,3] swaps off-diagonals.
			! m[0,1]=2, m[1,0]=1 so t[0,1]=m[1,0]=1, t[1,0]=m[0,1]=2
			eval('let t = std::transpose(std::reshape([0,1,2,3],[2,2])); t[0,1];', quiet) == '1', &
			eval('let t = std::transpose(std::reshape([0,1,2,3],[2,2])); t[1,0];', quiet) == '2', &

			! sum() of transposed array (works on temporary directly)
			eval('sum(std::transpose(std::reshape([0,1,2,3,4,5],[2,3])));', quiet) == '15', &

			! f32 element type preserved through transpose.
			! m[0,1]=3.0f so t[1,0]=m[0,1]=3
			eval('let t = std::transpose(std::reshape([1.0f,2.0f,3.0f,4.0f],[2,2])); i32(t[1,0]);', quiet) == '3', &

			! Double transpose is identity
			eval('let m = std::reshape([0,1,2,3,4,5],[2,3]); let t = std::transpose(std::transpose(m)); t[1,0];', quiet) == '1', &
			eval('let m = std::reshape([0,1,2,3,4,5],[2,3]); let t = std::transpose(std::transpose(m)); size(t,0);', quiet) == '2', &
			eval('let m = std::reshape([0,1,2,3,4,5],[2,3]); let t = std::transpose(std::transpose(m)); size(t,1);', quiet) == '3', &

			! User can still define their own transpose() without std::
			eval('fn transpose(): i32 { return 7; } transpose();', quiet) == '7', &

			! Struct elements: transpose permutes %struct(:) by hand since
			! composite elements don't live in an array_t buffer (previously
			! SIGSEGV -- see src/core.f90 TODO history).  Same 2x3 source/
			! indices as the i32 case above.
			eval('struct S{x:i32,}' &
				//'let a = [S{x=0},S{x=1},S{x=2},S{x=3},S{x=4},S{x=5}];' &
				//'let t = std::transpose(std::reshape(a,[2,3])); t[0,1].x;', &
				quiet) == '1', &
			eval('struct S{x:i32,}' &
				//'let a = [S{x=0},S{x=1},S{x=2},S{x=3},S{x=4},S{x=5}];' &
				//'let t = std::transpose(std::reshape(a,[2,3])); t[1,0].x;', &
				quiet) == '2', &
			eval('struct S{x:i32,}' &
				//'let a = [S{x=0},S{x=1},S{x=2},S{x=3},S{x=4},S{x=5}];' &
				//'let t = std::transpose(std::reshape(a,[2,3])); t[2,1].x;', &
				quiet) == '5', &

			! Printing/stringifying a transposed struct array must not crash
			! (was an unallocated %struct dereferenced in value_to_str())
			eval('struct S{x:i32,}' &
				//'let a = [S{x=0},S{x=1},S{x=2},S{x=3}];' &
				//'let t = std::transpose(std::reshape(a,[2,2])); len(str(t)) > 0;', &
				quiet) == 'true', &

			! Enum elements: same permutation, plus the result must still
			! compare equal to an enum literal (exercises struct/enum identity
			! propagation through resolve_overload, not just the runtime fix)
			eval('enum E{A,B,X}' &
				//'let a = [E.A,E.B,E.X,E.A,E.B,E.X];' &
				//'let t = std::transpose(std::reshape(a,[2,3])); t[0,1] == E.B;', &
				quiet) == 'true', &

			! The exact repro from the src/core.f90 TODO history: printing a
			! transposed enum array must not crash
			eval('enum C{A,B}' &
				//'let a = [C.A, C.B]; let m = std::reshape(a,[2,1]);' &
				//'len(str(std::transpose(m))) > 0;', quiet) == 'true', &

			! Regression: std::reshape() alone also lost struct/enum identity
			! (member access hit a fatal I38, enum == failed to type-check)
			eval('struct S{x:i32,}' &
				//'let a = [S{x=1},S{x=2}]; let m = std::reshape(a,[2,1]); m[0,0].x;', &
				quiet) == '1', &
			eval('enum C{A,B}' &
				//'let a = [C.A,C.B]; let m = std::reshape(a,[2,1]); m[0,0] == C.A;', &
				quiet) == 'true', &

			.false.  &  ! no trailing comma needed
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_transpose

!===============================================================================

subroutine unit_test_shape(npass, nfail)

	implicit none

	integer, intent(inout) :: npass, nfail

	!********

	character(len = *), parameter :: label = 'std::shape() intrinsic function'

	logical, allocatable :: tests(:)
	logical, parameter :: quiet = .true.

	write(*,*) 'Unit testing '//label//' ...'

	tests = &
		[   &
			! Result is a rank-1 array whose length == the source rank (1-D source → length 1)
			eval('size(std::shape([0,1,2]), 0);', quiet) == '1', &

			! 1-D source: shape returns [n]
			eval('let s = std::shape([0,1,2,3,4]); s[0];', quiet) == '5', &

			! 2-D source via reshape: shape returns [rows, cols]
			eval('let s = std::shape(std::reshape([0:6], [2,3])); s[0];', quiet) == '2', &
			eval('let s = std::shape(std::reshape([0:6], [2,3])); s[1];', quiet) == '3', &

			! 3-D source
			eval('let s = std::shape(std::reshape([0:8], [2,2,2])); s[0];', quiet) == '2', &
			eval('let s = std::shape(std::reshape([0:8], [2,2,2])); s[2];', quiet) == '2', &

			! Return type is i64 (consistent with size())
			eval('let s = std::shape([0,1,2]); i64(s[0]);', quiet) == '3', &

			! shape elements sum: 3+4 == 7 for a [3,4] array
			eval('let s = std::shape(std::reshape([0:12],[3,4])); s[0]+s[1];', quiet) == '7', &

			! User can still define their own shape() without std::
			eval('fn shape(): i32 { return 7; } shape();', quiet) == '7', &

			.false.  &  ! no trailing comma needed
		]

	tests = tests(1: size(tests) - 1)
	call unit_test_coda(tests, label, npass, nfail)

end subroutine unit_test_shape

!===============================================================================

end module test_m

!===============================================================================

program test

	use syntran__app_m
	use syntran__consts_m
	use test_m
	implicit none

	integer :: i, argc, io, io_rep, irep, nrep
	integer(kind = 8) :: anchor
	logical :: print_anchor
	character(len = :), allocatable :: argv

	call set_ansi_colors(.true.)

	! --only/--skip select test groups by substring (c.f. run_group() in
	! test_m), and --repeat runs the selected set n times in one process.
	! Together they turn a rare flaky failure into something you can loop on
	! directly instead of looping the whole 3000-test suite
	nrep = 1
	print_anchor = .false.
	argc = command_argument_count()
	i = 0
	do while (i < argc)
		i = i + 1
		argv = get_arg(i)
		select case (argv)
		case ('--anchor')
			print_anchor = .true.
		case ('--only')
			i = i + 1
			test_only = get_arg(i)
		case ('--skip')
			i = i + 1
			test_skip = get_arg(i)
		case ('--repeat')
			i = i + 1
			argv = get_arg(i)
			read(argv, *) nrep
		case ('--native')
			! Run the programs of the tests in memory with LLVM, not on the VM
			if (.not. native_available) then
				write(*,*) 'error: --native needs a syntran that was built with LLVM'
				call exit(1)
			end if
			test_native = .true.
			call syntran_set_native_evals(.true.)
		end select
	end do

	if (print_anchor) then
		anchor = loc(aslr_anchor)
		write(*, '(a,z16)') ' ASLR_ANCHOR=0x', anchor
	end if

	! Keep repeating even after a failing rep, and report the failure at the
	! end.  --repeat exists for stress/crash hunting, where the point is to
	! keep hammering the same code; bailing on the first failed assertion
	! would also make it useless for narrowing a crash by deliberately
	! disabling tests.  With the default nrep = 1 this is identical to a
	! plain run.
	io = 0
	do irep = 1, nrep
		call unit_tests(io_rep)
		if (io_rep /= 0) io = io_rep
	end do
	call exit(io)

end program test

!===============================================================================

