
!===============================================================================

module syntran__app_m

	use syntran
	use syntran__core_m
	use syntran__errors_m
	use syntran__linalg_m, only: blas_vendor
	use syntran__utils_m
	use syntran__line_edit_m, only: enable_vt_processing, is_stdout_tty

	implicit none

	character(len = *), parameter :: &
		COLOR_AUTO = "auto", &
		COLOR_ON   = "on", &
		COLOR_OFF  = "off"

	type args_t

		character(len = :), allocatable :: syntran_file, command, color, transpile_out, native_out

		! The long name of the option that `syntran help <OPTION>` is about, or ""
		character(len = :), allocatable :: help_topic

		integer :: maxerr

		logical :: &
			bounds_check       = .false., &
			chdir              = .false., &
			command_arg        = .false., &
			interactive        = .false., &
			jit                = .false., &
			keep_unused_fns    = .false., &
			lex                = .false., &
			native             = .false., &
			parse              = .false., &
			permissive_return  = .false., &
			quiet              = .false., &
			syntax_only        = .false., &
			syntran_file_arg   = .false., &
			transpile          = .false., &
			update             = .false., &
			version            = .false., &
			help               = .false.

		! Script arguments passed after `--`
		type(string_vector_t) :: script_args

	end type args_t

contains

!===============================================================================

function get_arg(i, status) result(arg)

	! Command argument `i`, of any length: ask for its length, then fetch it into
	! a string of exactly that length

	integer, intent(in) :: i
	integer, optional, intent(out) :: status
	character(len = :), allocatable :: arg

	integer :: n

	call get_command_argument(i, length = n)
	allocate(character(len = n) :: arg)
	call get_command_argument(i, arg, status = status)

end function get_arg

!===============================================================================

subroutine get_next_arg(i, argv)
	integer, intent(inout) :: i
	character(len = :), allocatable, intent(out) :: argv
	!********
	character(len = :), allocatable, save :: argv0
	integer :: io, argc
	logical, save :: first = .true.

	if (first) then
		first = .false.
		argv0 = get_arg(0)
	end if

	i = i + 1
	argc = command_argument_count()
	if (i > argc) then
		write(*,*) err_prefix//"missing required argument after """//argv0//""""
		call exit(EXIT_FAILURE)
	end if

	argv = get_arg(i, io)
	if (io /= EXIT_SUCCESS) then
		write(*,*) err_prefix//"cannot get command argument after """//argv0//""""
		call exit(EXIT_FAILURE)
	end if

	argv0 = argv

end subroutine get_next_arg

!===============================================================================

subroutine set_ansi_colors(is_color_in)

	! Should this be in error.f90 or utils.f90?  This is the only reason
	! test.f90 needs to use app.f90

	logical, intent(in), optional :: is_color_in
	logical :: is_color

	!print *, "starting set_ansi_colors()"
	if (present(is_color_in)) then
		is_color = is_color_in
		!print *, "is_color_in = ", is_color_in
	else
		! If stdout is a TTY, default to color on.  If stdout is redirected to a
		! log (not TTY), default to color off because most text editors will not
		! render ANSI escape sequences
		is_color = is_stdout_tty()
		!print *, "is_color_in not present"
	end if

	if (is_color) then
		! Under winpty, stdout is a hidden Windows console without ANSI escape
		! interpretation enabled, so raw color codes would otherwise render as
		! literal glyphs (e.g. ^[[95m) once winpty scrapes and re-emits them.
		! Enabling VT processing here, before any colored output is printed,
		! fixes that; it's a no-op on non-Windows and on non-console handles
		call enable_vt_processing()

		fg_bold            = FG_BOLD_
		fg_bright_red      = FG_BRIGHT_RED_
		fg_bold_bright_red = FG_BOLD_BRIGHT_RED_
		fg_bold_bright_green = FG_BOLD_BRIGHT_GREEN_
		fg_bright_green    = FG_BRIGHT_GREEN_
		fg_green           = FG_GREEN_
		fg_bright_blue     = FG_BRIGHT_BLUE_
		fg_bright_magenta  = FG_BRIGHT_MAGENTA_
		fg_bright_cyan     = FG_BRIGHT_CYAN_
		fg_bold_bright_cyan = FG_BOLD_BRIGHT_CYAN_
		fg_bright_white    = FG_BRIGHT_WHITE_
		fg_bold_yellow     = FG_BOLD_YELLOW_
		color_reset        = COLOR_RESET_
	else
		fg_bold            = ""
		fg_bright_red      = ""
		fg_bold_bright_red = ""
		fg_bold_bright_green = ""
		fg_bright_green    = ""
		fg_green           = ""
		fg_bright_blue     = ""
		fg_bright_magenta  = ""
		fg_bright_cyan     = ""
		fg_bold_bright_cyan = ""
		fg_bright_white    = ""
		fg_bold_yellow     = ""
		color_reset        = ""
	end if

	! These include fg_bold at the end, so the rest of the error message after
	! the prefix must concatenate color_reset at its end
	err_prefix     = fg_bold_bright_red//'Error'//fg_bold//': '
	err_int_prefix = fg_bold_bright_red//'Internal syntran error'//fg_bold//': '
	err_rt_prefix  = fg_bold_bright_red//'Runtime error'//fg_bold//': '
	warn_prefix    = fg_bold_yellow//'Warning'//fg_bold//': '

end subroutine set_ansi_colors

!===============================================================================

function compiler_str() result(s)

	! The Fortran compiler that built syntran, like "gfortran 15.2.0"

	character(len = :), allocatable :: s

	integer :: i

	s = fort_compiler
	do i = 1, size(fort_vers)
		s = s//merge(" ", ".", i == 1)//str(fort_vers(i))
	end do

end function compiler_str

!===============================================================================

subroutine print_version_row(label, val)

	! One detail of `--version`.  The values line up in a column

	character(len = *), intent(in) :: label, val

	integer, parameter :: width = 14

	write(*,*) "  "//fg_bright_magenta//label//color_reset// &
		repeat(" ", max(width - len(label), 1))//trim(val)

end subroutine print_version_row

!===============================================================================

subroutine print_help_opt(short, long, arg, desc, desc2)

	! One option of `--help`, in the style of `cargo -h`.  The flags are on one
	! line and the description is indented below.  `short` is blank for an option
	! without a short flag, which keeps the long flags aligned

	character(len = *), intent(in) :: short, long, arg, desc
	character(len = *), intent(in), optional :: desc2

	character(len = :), allocatable :: line

	if (len(short) > 0) then
		line = "  "//fg_bold_bright_cyan//short//color_reset//", "
	else
		line = repeat(" ", 6)
	end if
	line = line//fg_bold_bright_cyan//long//color_reset
	if (len(arg) > 0) line = line//" "//fg_bright_cyan//arg//color_reset

	write(*,*) line
	write(*,*) repeat(" ", 10)//desc
	if (present(desc2)) write(*,*) repeat(" ", 10)//desc2

end subroutine print_help_opt

!===============================================================================

function help_topic(argv) result(name)

	! The long name of the option that `argv` names as a help topic, like
	! "--command" for "-c", "--command", or "command", or "" if it names none.
	! The dashes are optional, but a short flag needs its dash, so that a file
	! named `c` isn't taken for one

	character(len = *), intent(in) :: argv
	character(len = :), allocatable :: name

	select case (argv)
	case ("-c", "--command"          , "command"          ) ; name = "--command"
	case ("-i", "--interactive"      , "interactive"      ) ; name = "--interactive"
	case ("-s", "--syntax-only"      , "syntax-only"      ) ; name = "--syntax-only"
	case ("-j", "--jit"              , "jit"              ) ; name = "--jit"
	case ("-o", "--aot"              , "aot"              ) ; name = "--aot"
	case ("-t", "--transpile"        , "transpile"        ) ; name = "--transpile"
	case ("-b", "--bounds-check"     , "bounds-check"     ) ; name = "--bounds-check"
	case (      "--keep-unused-fns"  , "keep-unused-fns"  ) ; name = "--keep-unused-fns"
	case (      "--cd"               , "cd"               ) ; name = "--cd"
	case (      "--permissive-return", "permissive-return") ; name = "--permissive-return"
	case (      "--fmax-errors"      , "fmax-errors"      ) ; name = "--fmax-errors"
	case (      "--"                                      ) ; name = "--"
	case ("-q", "--quiet"            , "quiet"            ) ; name = "--quiet"
	case (      "--color"            , "color"            ) ; name = "--color"
	case ("-h", "--help", "-help"    , "help"             ) ; name = "--help"
	case (      "--version"          , "version"          ) ; name = "--version"
	case (      "--update"           , "update"           ) ; name = "--update"
	case default                                            ; name = ""
	end select

end function help_topic

!===============================================================================

subroutine print_help_lines(lines, indent)

	! Lines of text below an option, with their trailing blanks trimmed.  The
	! array constructors that pass them pad them all to one length

	character(len = *), intent(in) :: lines(:)
	integer, intent(in) :: indent

	integer :: i

	do i = 1, size(lines)
		if (len_trim(lines(i)) == 0) then
			write(*,*)
		else
			write(*,*) repeat(" ", indent)//trim(lines(i))
		end if
	end do

end subroutine print_help_lines

!===============================================================================

subroutine print_help_examples(lines)

	character(len = *), intent(in) :: lines(:)

	integer :: i

	write(*,*)
	write(*,*) fg_bold_bright_green//"Examples:"//color_reset
	do i = 1, size(lines)
		write(*,*) "    "//fg_bright_cyan//trim(lines(i))//color_reset
	end do

end subroutine print_help_examples

!===============================================================================

subroutine print_help_entry(name, detailed)

	! One option of `--help`, by its long name from help_topic().  If
	! `detailed`, its page for `syntran help <OPTION>` follows the summary.
	! Keep the text within 80 columns: 70 chars after the indent of 10

	character(len = *), intent(in) :: name
	logical, intent(in) :: detailed

	integer, parameter :: ind = 10, w = 80

	select case (name)
	case ("--command")
		call print_help_opt("-c", "--command", "<CMD>", "Run program passed in as string")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Runs <CMD> as the whole program, instead of a <FILE>.  Like a file,", &
			"the value of its last statement is printed at the end, unless", &
			"--quiet.  Quote <CMD> so that the shell passes it as one arg.", &
			"", &
			"--syntax-only, --jit, --aot, and --transpile take their program from", &
			"<CMD> too, and -- passes it arguments for std::args().  It can't be", &
			"used with a <FILE> or with --interactive." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran -c 'println(""hello"");'", &
			"syntran -c '2 ** 10;'", &
			"syntran -q -c 'println(std::args());' -- a b c", &
			"syntran --jit -c 'println(sum([0: 101]));'" &
			])

	case ("--interactive")
		call print_help_opt("-i", "--interactive", "", &
			"Interpret a file then start an interactive shell")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Runs <FILE>, then starts the interactive shell (the REPL) instead of", &
			"exiting, with the vars and fns that <FILE> declared still in scope.", &
			"Without a <FILE>, it starts an empty shell, like plain `syntran`.", &
			"In the shell, type `#help` for its commands.", &
			"", &
			"It can't be used with --command, --syntax-only, --jit, --aot, or", &
			"--transpile." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran -i setup.syntran", &
			"syntran -i --cd data/load.syntran" &
			])

	case ("--syntax-only")
		call print_help_opt("-s", "--syntax-only", "", &
			"Parse and type check without running the program")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Parses and type checks the program, and prints its errors and", &
			"warnings, without running it.  The exit status is 0 if there are no", &
			"errors and 1 otherwise, which suits an editor or a pre-commit hook.", &
			"", &
			"It needs a <FILE> or --command, and it can't be used with", &
			"--interactive, --jit, --aot, or --transpile." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran -s main.syntran", &
			"syntran -s -c 'let x = y;'" &
			])

	case ("--jit")
		call print_help_opt("-j", "--jit", "", &
			"Compile the program just in time with LLVM and run it right away")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Compiles the program to machine code in memory with LLVM, and runs", &
			"it right away in syntran's own process.  Its output, std::args(),", &
			"and exit status are the same as an executable from --aot, but no", &
			"file is written and no C compiler is needed.  A program that runs", &
			"for a while is usually much faster than in the interpreter, after a", &
			"moment to compile it.", &
			"", &
			"It needs a syntran built with LLVM, as the official binaries are.", &
			"`syntran --version` shows whether LLVM is linked.  It honors --cd", &
			"and --bounds-check.  Float results can differ from --aot in the", &
			"last digits, since the runtime is the one built into syntran.  See", &
			"doc/native.md." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran --jit fib.syntran -- 30", &
			"syntran -j -b -c 'let a = [1, 2]; a[2];'" &
			])

	case ("--aot")
		call print_help_opt("-o", "--aot", "<FILE>", &
			"Compile the program ahead of time with LLVM to an executable <FILE>", &
			"(or an object <FILE>.o, or LLVM IR <FILE>.ll)")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Compiles the program with LLVM, instead of running it, and writes", &
			"<FILE>.  What it writes depends on the extension:", &
			"", &
			"  <FILE>     an executable, linked by the C compiler in $CC, or by", &
			"             cc (gcc on Windows)", &
			"  <FILE>.o   an object file, which is not linked", &
			"  <FILE>.ll  the textual LLVM IR", &
			"", &
			"The executable doesn't need syntran to run.  It gets std::args()", &
			"from its own command line, and resolves relative paths against the", &
			"dir that it runs in, since --cd doesn't apply to it.  A program", &
			"that uses @, std::solve(), etc. needs BLAS and LAPACK to link.", &
			"", &
			"It needs a syntran built with LLVM, as the official binaries are.", &
			"See doc/native.md." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran --aot fib fib.syntran && ./fib 30", &
			"syntran -o fib.ll fib.syntran", &
			"syntran -b -o hello -c 'println(""hello"");'" &
			])

	case ("--transpile")
		call print_help_opt("-t", "--transpile", "<FILE>", &
			"Write the program as Fortran source to <FILE> ('-' for stdout)", &
			"instead of running it (deprecated)")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Deprecated, and to be removed in a future release.  Use --aot or", &
			"--jit instead.", &
			"", &
			"Writes the program as the source of a standalone Fortran program to", &
			"<FILE>, or to stdout with '-', instead of running it.  Compile it", &
			"with a Fortran 2018 compiler.  The generated program prints the", &
			"value of the last statement unless --quiet, and it leaves out fns", &
			"that nothing calls unless --keep-unused-fns.  Not every construct", &
			"is supported (E115).  See doc/transpile.md." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran -t fib.f90 fib.syntran && gfortran -O3 fib.f90 -o fib", &
			"syntran -t - -c 'println(""hello"");'" &
			])

	case ("--bounds-check")
		call print_help_opt("-b", "--bounds-check", "", &
			"With --aot or --jit, report an out of bounds subscript as an error")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Makes a program compiled by --aot or --jit check its subscripts, and", &
			"stop with a runtime error (R33) at one that is out of bounds.", &
			"Without it, the compiled program doesn't check, for speed.  The", &
			"choice is made at compile time, so an executable from --aot always", &
			"checks or never does.", &
			"", &
			"The interpreter can't be switched at run time.  It checks only if", &
			"syntran was built with SYNTRAN_BOUNDS_CHECK, which `syntran", &
			"--version` shows." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran -j -b main.syntran", &
			"syntran -b -o main main.syntran" &
			])

	case ("--keep-unused-fns")
		call print_help_opt("", "--keep-unused-fns", "", &
			"With --transpile, also write fns that nothing calls")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"By default, --transpile writes only the fns that the program can", &
			"call.  That matters for a module that is imported in more than one", &
			"place, since every import has its own copy of the module's fns.", &
			"This writes all of them." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran -t main.f90 --keep-unused-fns main.syntran" &
			])

	case ("--cd")
		call print_help_opt("", "--cd", "", &
			"Resolve the script's relative file paths against its own directory")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Resolves the relative paths that the program passes to open(),", &
			"read_file(), exists(), etc. against the dir of <FILE>, instead of", &
			"the current dir, so that a script finds its data files wherever it", &
			"is run from.  The paths of `use` and #include are always relative", &
			"to the file that has them, with or without --cd.", &
			"", &
			"It works with --interactive and --jit.  It does nothing with", &
			"--command, and an executable from --aot resolves paths against the", &
			"dir that it runs in." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran --cd aoc/2024/day01/main.syntran" &
			])

	case ("--permissive-return")
		call print_help_opt("", "--permissive-return", "", &
			"Downgrade missing-return errors to warnings")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"A fn with a return type has to return a value on every code path,", &
			"or it's an error (E32).  This downgrades that to a warning (W1),", &
			"e.g. for a fn whose path without a return can never be reached." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran --permissive-return main.syntran" &
			])

	case ("--fmax-errors")
		call print_help_opt("", "--fmax-errors", "<N>", &
			"Limit max error messages to <N> [default: "//str(maxerr_def)//"]")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Prints at most <N> diagnostics, then a count of the ones that were", &
			"left out, since an early error like an unclosed paren often causes", &
			"many more.  0 prints all of them." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran --fmax-errors 0 main.syntran" &
			])

	case ("--")
		call print_help_opt("", "--", "<ARGS>...", &
			"Pass remaining arguments to script via std::args()")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Passes every arg after -- to the program, which gets them as a [str]", &
			"array from std::args().  syntran doesn't parse them, even ones that", &
			"look like its own options.  It works with a <FILE>, --command,", &
			"--interactive, and --jit.  An executable from --aot gets its args", &
			"from its own command line instead." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran main.syntran -- input.txt -v", &
			"syntran -q -c 'println(std::args());' -- a b c" &
			])

	case ("--quiet")
		call print_help_opt("-q", "--quiet", "", &
			"Don't print the banner, only errors and println calls")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Leaves out the banner and the value of the last statement, so the", &
			"output is only what the program prints, and any diagnostics.  With", &
			"--jit, --aot, or --transpile, the compiled program leaves out the", &
			"value of the last statement too." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran -q main.syntran > out.txt" &
			])

	case ("--color")
		call print_help_opt("", "--color", "<WHEN>", &
			"Set ANSI text color [possible values: auto, on, off] [default: auto]")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Colors the diagnostics, the banner, and this help:", &
			"", &
			"  auto  only if stdout is a terminal, so that output which is", &
			"        redirected to a file has no escape codes", &
			"  on    always", &
			"  off   never" &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran --color on main.syntran | less -R" &
			])

	case ("--help")
		call print_help_opt("-h", "--help", "[OPTION]", &
			"Show this help, or more about one option")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Shows every option, or the details of one <OPTION>, which can be", &
			"named with or without its dashes, before -h or after it.  Each of", &
			"these shows the page for --command:" &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran help -c", &
			"syntran help command", &
			"syntran -h --command", &
			"syntran -c -h" &
			])

	case ("--version")
		call print_help_opt("", "--version", "", "Show version and build details")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Prints the version, and how this syntran was built: the git commit,", &
			"the date, the Fortran compiler, whether the interpreter checks", &
			"bounds, the BLAS library, and whether LLVM is linked, which --jit", &
			"and --aot need." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran --version" &
			])

	case ("--update")
		call print_help_opt("", "--update", "", &
			"Update to the latest release, by running `synup update`")
		if (.not. detailed) return
		write(*,*)
		call print_help_lines([character(len = w) :: &
			"Runs `synup update`, which installs the newest release if there is", &
			"a new one, and refreshes `dev` if it's installed.  synup comes in", &
			"the release zip next to syntran, and it has to be in your PATH.  It", &
			"installs into ~/.syntran (or $SYNUP_HOME), so a syntran from", &
			"anywhere else isn't updated.  See doc/synup.md." &
			], ind)
		call print_help_examples([character(len = w) :: &
			"syntran --update" &
			])

	end select

end subroutine print_help_entry

!===============================================================================

subroutine print_help(topic)

	! All of `--help`, or with a `topic` from help_topic(), the page of one
	! option

	character(len = *), intent(in) :: topic

	if (len(topic) > 0) then
		call print_help_entry(topic, .true.)
		write(*,*)
		write(*,*) "Run `"//fg_bold_bright_cyan//"syntran help"//color_reset// &
			"` to see every option"
		write(*,*)
		return
	end if

	write(*,*) fg_bold_bright_green//"Usage:"//color_reset//" "// &
		fg_bold_bright_cyan//"syntran"//color_reset//" "// &
		fg_bright_cyan//"[OPTIONS] [FILE] [-- <ARGS>...]"//color_reset
	write(*,*) "       "// &
		fg_bold_bright_cyan//"syntran"//color_reset//" "// &
		fg_bright_cyan//"[OPTIONS]"//color_reset//" "// &
		fg_bold_bright_cyan//"-c"//color_reset//" "// &
		fg_bright_cyan//"<CMD>"//color_reset
	write(*,*) "       "// &
		fg_bold_bright_cyan//"syntran help"//color_reset//" "// &
		fg_bright_cyan//"[OPTION]"//color_reset
	write(*,*)
	write(*,*) fg_bold_bright_green//"Modes:"//color_reset
	call print_help_entry("--command"    , .false.)
	call print_help_entry("--interactive", .false.)
	call print_help_entry("--syntax-only", .false.)
	call print_help_entry("--jit"        , .false.)
	call print_help_entry("--aot"        , .false.)
	call print_help_entry("--transpile"  , .false.)
	write(*,*)
	write(*,*) fg_bold_bright_green//"Compile options:"//color_reset
	call print_help_entry("--bounds-check"   , .false.)
	call print_help_entry("--keep-unused-fns", .false.)
	write(*,*)
	write(*,*) fg_bold_bright_green//"Run options:"//color_reset
	call print_help_entry("--cd"               , .false.)
	call print_help_entry("--permissive-return", .false.)
	call print_help_entry("--fmax-errors"      , .false.)
	call print_help_entry("--"                 , .false.)
	write(*,*)
	write(*,*) fg_bold_bright_green//"Output:"//color_reset
	call print_help_entry("--quiet", .false.)
	call print_help_entry("--color", .false.)
	write(*,*)
	write(*,*) fg_bold_bright_green//"General:"//color_reset
	call print_help_entry("--help"   , .false.)
	call print_help_entry("--version", .false.)
	call print_help_entry("--update" , .false.)
	write(*,*)
	write(*,*) "Run `"//fg_bold_bright_cyan//"syntran help <OPTION>"//color_reset// &
		"` for more about one, e.g. `"//fg_bold_bright_cyan//"syntran help -c"// &
		color_reset//"`"
	write(*,*)

end subroutine print_help

!===============================================================================

function peek_arg(i) result(argv)

	! The arg after arg `i`, without taking it, or "" if there's none

	integer, intent(in) :: i
	character(len = :), allocatable :: argv

	argv = ""
	if (i >= command_argument_count()) return
	argv = get_arg(i + 1)

end function peek_arg

!===============================================================================

logical function help_val(args, name, val)

	! Whether the value `val` of the option `name` is -h, as in `syntran -c -h`,
	! which asks for the option's help.  A program "-h" or a file named "-h"
	! would be very odd

	type(args_t), intent(inout) :: args
	character(len = *), intent(in) :: name, val

	help_val = any(val == ["-h    ", "--help", "-help "])
	if (help_val) then
		args%help = .true.
		args%help_topic = name
	end if

end function help_val

!===============================================================================

function parse_args() result(args)

	! This argument parser is based on http://docopt.org/
	!
	! c.f. github.com/jeffirwin/cali

	type(args_t) :: args

	!********

	character(len = :), allocatable :: argv, str_, url, version, this_opt, prev_opt, &
		topic

	integer :: i, i0, io, argc, ipos

	logical :: error = .false., interactive

	! Defaults
	args%maxerr = maxerr_def
	args%color  = COLOR_AUTO
	args%help_topic = ""
	args%script_args = new_string_vector()

	argc = command_argument_count()
	!print *, "argc = ", argc

	this_opt = ""
	i = 0
	ipos = 0
	do while (i < argc)
		call get_next_arg(i, argv)

		! The option before this arg, for `syntran -i -h`.  Only a flag, so that
		! a file named `command` isn't taken for one
		prev_opt = this_opt
		this_opt = ""
		if (len(argv) > 0) then
			if (argv(1:1) == "-") this_opt = help_topic(argv)
		end if

		i0 = i
		select case (argv)
		case ("-h", "--help", "-help")
			args%help    = .true.

			! `syntran -h -c` or `syntran -c -h` (for a flag without a value;
			! one with a value is caught by help_val()).  The option after
			! -h wins, so `syntran -q -h -c` is about -c
			topic = help_topic(peek_arg(i))
			if (len(topic) > 0) then
				i = i + 1
				args%help_topic = topic
			else if (len(prev_opt) > 0) then
				args%help_topic = prev_opt
			end if

		case ("--fmax-errors")
			call get_next_arg(i, str_)
			if (help_val(args, "--fmax-errors", str_)) cycle

			read(str_, *, iostat = io) args%maxerr
			if (io /= exit_success) then
				write(*,*) err_prefix//"--fmax-errors "//str_ &
					//" is not a valid integer"
				error = .true.
			end if

		case ("--color")
			call get_next_arg(i, str_)
			if (help_val(args, "--color", str_)) cycle
			args%color = str_

			select case (args%color)
			case (COLOR_AUTO)
				! Note that set_ansii_colors() is also called in main() to
				! initially default to auto, in case of errors during
				! parse_args()
				call set_ansi_colors()

			case (COLOR_ON, COLOR_OFF)
				call set_ansi_colors(args%color == COLOR_ON)

			case default
				write(*,*) err_prefix//"bad --color argument"
				error = .true.
			end select

		case ("-c", "--command")
			call get_next_arg(i, str_)
			if (help_val(args, "--command", str_)) cycle
			args%command_arg = .true.
			args%command = str_

		case ("--permissive-return")
			args%permissive_return = .true.

		case ("-q", "--quiet")
			args%quiet = .true.

		case ("-i", "--interactive")
			args%interactive = .true.

		case ("--cd")
			args%chdir = .true.

		case ("-s", "--syntax-only")
			args%syntax_only = .true.

		case ("-t", "--transpile")
			call get_next_arg(i, str_)
			if (help_val(args, "--transpile", str_)) cycle
			args%transpile = .true.
			args%transpile_out = str_

		case ("-o", "--aot")
			call get_next_arg(i, str_)
			if (help_val(args, "--aot", str_)) cycle
			args%native = .true.
			args%native_out = str_

		case ("-j", "--jit")
			args%jit = .true.

		case ("-b", "--bounds-check")
			args%bounds_check = .true.

		case ("--keep-unused-fns")
			args%keep_unused_fns = .true.

		case ("--lex")
			! Hidden, so it's not in the help.  Dumps the lexer's tokens, to test
			! the syntran port of the lexer in compiler/lex.syntran
			args%lex = .true.

		case ("--parse")
			! Hidden, so it's not in the help.  Dumps the typed syntax tree, to
			! test the syntran port of the parser in compiler/parse.syntran
			args%parse = .true.

		case ("--version")
			args%version = .true.

		case ("--update")
			! Runs `synup update`, instead of a program
			args%update = .true.

		case ("--")
			! Capture all remaining arguments as script arguments
			do while (i < argc)
				call get_next_arg(i, str_)
				call args%script_args%push(str_)
			end do
			exit

		case default

			! `syntran help`, like `-h`.  Only as the first positional arg, so
			! a file named `help` has to be run as `./help`
			if (ipos == 0 .and. argv == "help") then
				args%help = .true.

				! `syntran help -c`.  Unlike `-h <FILE>`, which was always
				! just the help, an arg after `help` can only be a topic
				if (i < argc) then
					str_ = peek_arg(i)
					args%help_topic = help_topic(str_)
					i = i + 1
					if (len(args%help_topic) == 0) then
						write(*,*) err_prefix//"no help for `"//str_// &
							"`, which is not an option"//color_reset
						error = .true.
					end if
				end if
				cycle
			end if

			! A misspelled option, rather than a file, which would only be "not
			! found".  A file whose name starts with "-" can be run as `./-file`
			if (len(argv) > 1) then
				if (argv(1:1) == "-") then
					write(*,*) err_prefix//"unknown argument `"//argv//"`"//color_reset
					error = .true.
					cycle
				end if
			end if

			! Positional arg
			ipos = ipos + 1

			if (ipos == 1) then
				args%syntran_file_arg = .true.
				args%syntran_file = argv

			else
				write(*,*) err_prefix//"unknown argument `"//argv//"`"
				error = .true.

			end if

		end select

		! Only a flag without a value is the option before a `-h`, e.g. not
		! `--color` in `syntran --color off -h`
		if (i /= i0) this_opt = ""

	end do

	! --syntax-only has nothing to check without a file or a `-c` command.
	! Don't complain if the user just wants help or the version
	if (args%syntax_only .and. .not. args%help .and. .not. args%version .and. &
		.not. (args%syntran_file_arg .or. args%command_arg)) then
		write(*,*) err_prefix//"--syntax-only requires a <file.syntran> "// &
			"or -c <cmd> argument"
		error = .true.
	end if

	! Same for --transpile
	if (args%transpile .and. .not. args%help .and. .not. args%version .and. &
		.not. (args%syntran_file_arg .or. args%command_arg)) then
		write(*,*) err_prefix//"--transpile requires a <file.syntran> "// &
			"or -c <cmd> argument"
		error = .true.
	end if

	! `syntran -t a.syntran a.syntran` would replace the program with its translation
	if (args%transpile .and. args%syntran_file_arg .and. .not. args%help .and. &
		.not. args%version) then
		if (allocated(args%transpile_out) .and. allocated(args%syntran_file)) then
			if (args%transpile_out == args%syntran_file) then
				write(*,*) err_prefix//"--transpile output file `"//args%transpile_out// &
					"` is also the input file"
				error = .true.
			end if
		end if
	end if

	! Both of them mean not running the program, so one would silently win
	if (args%transpile .and. args%syntax_only .and. .not. args%help .and. &
		.not. args%version) then
		write(*,*) err_prefix//"--transpile and --syntax-only cannot be used together"
		error = .true.
	end if

	! --interactive would be ignored by these, which don't run the program in the REPL
	if (args%transpile .and. args%interactive .and. .not. args%help .and. &
		.not. args%version) then
		write(*,*) err_prefix//"--transpile cannot be used with --interactive"
		error = .true.
	end if

	if (args%syntax_only .and. args%interactive .and. .not. args%help .and. &
		.not. args%version) then
		write(*,*) err_prefix//"--syntax-only cannot be used with --interactive"
		error = .true.
	end if

	! Same for --aot, which also needs a program and a syntran with LLVM
	if (args%native .and. .not. args%help .and. .not. args%version) then
		if (.not. (args%syntran_file_arg .or. args%command_arg)) then
			write(*,*) err_prefix//"--aot requires a <file.syntran> "// &
				"or -c <cmd> argument"
			error = .true.
		end if
		if (args%transpile .or. args%syntax_only .or. args%interactive) then
			write(*,*) err_prefix//"--aot cannot be used with --transpile, "// &
				"--syntax-only, or --interactive"
			error = .true.
		end if
		if (.not. native_available) then
			write(*,*) err_prefix//"--aot requires a syntran that is built "// &
				"with LLVM, i.e. with SYNTRAN_LLVM"
			error = .true.
		end if
	end if

	! `syntran --aot a.syntran a.syntran` would replace the program with its binary
	if (args%native .and. args%syntran_file_arg .and. .not. args%help .and. &
		.not. args%version) then
		if (allocated(args%native_out) .and. allocated(args%syntran_file)) then
			if (args%native_out == args%syntran_file) then
				write(*,*) err_prefix//"--aot output file `"//args%native_out// &
					"` is also the input file"
				error = .true.
			end if
		end if
	end if

	! Unlike --transpile, "-" is not stdout, and would be a file named "-"
	if (args%native .and. .not. args%help .and. .not. args%version) then
		if (allocated(args%native_out)) then
			if (args%native_out == "-") then
				write(*,*) err_prefix//"--aot needs an output file name, " &
					//"it cannot write to stdout"
				error = .true.
			end if
		end if
	end if

	! --jit compiles with LLVM like --aot, but runs the program instead of
	! writing it
	if (args%jit .and. .not. args%help .and. .not. args%version) then
		if (.not. (args%syntran_file_arg .or. args%command_arg)) then
			write(*,*) err_prefix//"--jit requires a <file.syntran> "// &
				"or -c <cmd> argument"
			error = .true.
		end if
		if (args%native .or. args%transpile .or. args%syntax_only .or. &
			args%interactive) then
			write(*,*) err_prefix//"--jit cannot be used with --aot, "// &
				"--transpile, --syntax-only, or --interactive"
			error = .true.
		end if
		if (.not. native_available) then
			write(*,*) err_prefix//"--jit requires a syntran that is built "// &
				"with LLVM, i.e. with SYNTRAN_LLVM"
			error = .true.
		end if
	end if

	! The interpreter only checks bounds if syntran was built to, so the choice is
	! only for a program that is compiled
	if (args%bounds_check .and. .not. (args%native .or. args%jit) .and. &
		.not. args%help .and. .not. args%version) then
		write(*,*) err_prefix//"--bounds-check requires --aot or --jit.  "// &
			"The interpreter checks bounds only if syntran is built with SYNTRAN_BOUNDS_CHECK"
		error = .true.
	end if

	! The program is either the file or the command, and the one that is not used
	! would be silently dropped
	if (args%command_arg .and. args%syntran_file_arg .and. .not. args%help .and. &
		.not. args%version) then
		write(*,*) err_prefix//"--command cannot be used with a <file.syntran>"
		error = .true.
	end if

	if (args%command_arg .and. args%interactive .and. .not. args%help .and. &
		.not. args%version) then
		write(*,*) err_prefix//"--command cannot be used with --interactive"
		error = .true.
	end if

	! --update is an alternative to running a program, so anything that is about a
	! program would be silently dropped
	if (args%update .and. .not. args%help .and. .not. args%version) then
		if (args%syntran_file_arg .or. args%command_arg .or. args%transpile .or. &
			args%native .or. args%jit .or. args%syntax_only .or. args%interactive .or. &
			args%lex .or. args%parse) then
			write(*,*) err_prefix//"--update cannot be used with a <file.syntran>, "// &
				"--command, --transpile, --aot, --jit, --syntax-only, or --interactive"
			error = .true.
		end if
	end if

	! The hidden --lex needs a file, and it's an alternative to running the program
	if (args%lex .and. .not. args%help .and. .not. args%version) then
		if (.not. args%syntran_file_arg) then
			write(*,*) err_prefix//"--lex requires a <file.syntran> argument"
			error = .true.
		end if
		if (args%command_arg .or. args%transpile .or. args%native .or. &
			args%jit .or. args%syntax_only .or. args%interactive) then
			write(*,*) err_prefix//"--lex cannot be used with --command, "// &
				"--transpile, --aot, --jit, --syntax-only, or --interactive"
			error = .true.
		end if
		if (args%parse) then
			write(*,*) err_prefix//"--lex cannot be used with --parse"
			error = .true.
		end if
	end if

	! The hidden --parse is the same as --lex
	if (args%parse .and. .not. args%help .and. .not. args%version) then
		if (.not. args%syntran_file_arg) then
			write(*,*) err_prefix//"--parse requires a <file.syntran> argument"
			error = .true.
		end if
		if (args%command_arg .or. args%transpile .or. args%native .or. &
			args%jit .or. args%syntax_only .or. args%interactive) then
			write(*,*) err_prefix//"--parse cannot be used with --command, "// &
				"--transpile, --aot, --jit, --syntax-only, or --interactive"
			error = .true.
		end if
	end if

	! It's an option of the transpiler, so it does nothing otherwise
	if (args%keep_unused_fns .and. .not. args%transpile .and. .not. args%help .and. &
		.not. args%version) then
		write(*,*) err_prefix//"--keep-unused-fns requires --transpile"
		error = .true.
	end if

	url = 'https://github.com/JeffIrwin/syntran'

	version = &
		str(syntran_major)//'.'// &
		str(syntran_minor)//'.'// &
		str(syntran_patch)

	if (.not. error .and. .not. args%quiet) then

		interactive = .not. &
			( &
				args%command_arg      .or. &
				args%syntax_only      .or. &
				args%lex              .or. &
				args%parse            .or. &
				args%transpile        .or. &
				args%native           .or. &
				args%jit              .or. &
				args%update           .or. &
				args%version          .or. &
				args%syntran_file_arg .or. &
				args%help                  &
			)

		! The help always has the banner, even for `syntran -j -h`
		if (args%help .or. ( &
			.not. args%command_arg .and. .not. args%syntax_only .and. &
			.not. args%lex .and. .not. args%parse .and. .not. args%update .and. &
			.not. args%transpile .and. .not. args%native .and. .not. args%jit)) then
			write(*,*)
			write(*,*) fg_bright_magenta//lang_name//' '//version//color_reset
			write(*,*) fg_bright_magenta//url//color_reset
			if (args%version) then
				write(*,*)
				call print_version_row("commit"      , git_commit)
				call print_version_row("built"       , build_date)
				call print_version_row("compiler"    , compiler_str())
				call print_version_row("bounds check", merge("on ", "off", bounds_check))
				call print_version_row("blas"        , blas_vendor())
				call print_version_row("llvm"        , merge("linked    ", "not linked", &
					native_available))
			end if
			write(*,*)
		end if

		if (interactive) then
			write(*,*) 'Usage:'
			write(*,*) tab//'`#help` for interactive help'
			write(*,*) tab//'`exit(0);` or Ctrl+D to exit'
			write(*,*)
		end if
	end if

	! Bad args get only their errors, and a pointer to the help, which is too
	! long to find them above.  They win over -h, so that `syntran -h --aoeu`
	! doesn't hide the typo
	if (error) then
		write(*,*) "Run `"//fg_bold_bright_cyan//"syntran --help"//color_reset// &
			"` for help"
		call exit(EXIT_FAILURE)
	end if

	if (args%help) call print_help(args%help_topic)

end function parse_args

!===============================================================================

end module syntran__app_m

!===============================================================================

