#!/usr/bin/env bash
# test-transpile.sh -- differential test of the Fortran transpiler backend.
#
# Runs every .syntran file under samples/ and src/tests/test-src/ through both
# backends and diffs the results:
#
#   1. the interpreter (the VM) runs the file directly, and
#   2. `syntran --transpile` writes a Fortran program, which is compiled with a
#      Fortran compiler and run.
#
# Their stdout and exit status must be identical.  Each file ends up as one of:
#
#   PASS   both backends agree
#   SKIP   not comparable: the transpiler doesn't support a construct in the
#          file yet (diagnostic E115), or the file is meant to fail (parse
#          error, runtime error), or it needs stdin
#   FAIL   the transpiler accepted the file but the generated program doesn't
#          compile, or its output differs.  This is always a bug
#
# Every file listed in utils/transpile-pass.txt must PASS, so a file which used
# to be supported can't quietly regress to SKIP.  When transpiler coverage
# grows, add the newly passing files to that list with --update-pass-list.
#
# Files whose result depends on the machine (e.g. samples that read a system
# dictionary which CI doesn't have) are listed in `excluded` below instead.
# They're never run, so they can't be added to the pass list by a rebaseline
#
# Usage:
#   bash utils/test-transpile.sh [options] [syntran_binary] [fortran_compiler]
#
# Options:
#   --update-pass-list   rewrite utils/transpile-pass.txt from this run's PASSes
#   -v, --verbose        print a diff for each FAIL
#   -k, --keep           keep the temporary directory of generated programs
#   --only <regex>       only test files whose path matches this extended regex
#   --long               test the programs that the long tests (src/tests/long.f90)
#                        run, instead of samples and unit tests.  They run from their
#                        own directories, and have their own pass list, e.g.
#                        utils/native-pass-long.txt.  Set $TIMEOUT (seconds, 60 by
#                        default) for slow ones; a timeout is a SKIP
#   --backend <name>     fortran (the default) tests `--transpile`.  native tests
#                        `--aot`, which needs a syntran built with LLVM, a C
#                        compiler instead of a Fortran one, and has its own pass
#                        list, utils/native-pass.txt.  Skips are E130, not E115
#   --ref <binary>       interpreter to produce the expected output with, if
#                        not the same binary.  Don't use a build with -Ofast,
#                        because fast-math changes floating point results
#   -j <n>               number of files to test at once [default: all cores]
#
# Defaults:
#   syntran_binary   = build/v1/bin/syntran     (see: fpm install --prefix ./build/v1/)
#   fortran_compiler = gfortran, honoring $FC.  Not used by --backend native
#   $FFLAGS          = -fcheck=all -w, or -check all -w for ifx and ifort.  Set
#                      it, even to empty, to use other options for compiling
#
# Tests run from the repo root, like test.f90 does.  One that can't open a file
# there is run from its own directory, with `--cd`, instead
#
# Exit status is nonzero if anything FAILs or a required file doesn't PASS.

set -u

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"

# Per-run timeout for the interpreter and the generated program.  macOS has no
# `timeout`, but Homebrew coreutils installs `gtimeout`, and perl is always there
with_timeout() {
	if command -v timeout > /dev/null 2>&1; then
		timeout "${TIMEOUT:-60}" "$@"
	elif command -v gtimeout > /dev/null 2>&1; then
		gtimeout "${TIMEOUT:-60}" "$@"
	elif command -v perl > /dev/null 2>&1; then
		perl -e 'alarm shift; exec @ARGV' -- "${TIMEOUT:-60}" "$@"
	else
		"$@"
	fi
}

#===============================================================================
# Worker: test one file, and write the verdict to "$base.result".  This runs in
# a subprocess of the driver below, several at once.  The environment has CUR,
# REF, FC, FFLAGS, VERBOSE, BACKEND, and NATIVE_FLAGS

run_one() {
	local f="$1" base="$2"
	local dir exp_status out_status rundir
	dir="$(dirname "$f")"

	# Transpile, or compile natively, which also links.  Both unsupported
	# constructs and an invalid program are reported as diagnostics with a
	# nonzero status
	if [ "$BACKEND" = native ]; then
		code=E130
		# shellcheck disable=SC2086  # NATIVE_FLAGS is empty or one word
		"$CUR" --color off --cd $NATIVE_FLAGS --aot "$base.exe" "$f" > "$base.tp.log" 2>&1 < /dev/null
	else
		code=E115
		"$CUR" --color off --cd -t "$base.f90" "$f" > "$base.tp.log" 2>&1 < /dev/null
	fi
	# shellcheck disable=SC2181  # the status is of the if/else above
	if [ $? -ne 0 ]; then
		# Remember why, to see what the backend should learn next
		grep -o "$code\]: .* is not supported by the .* yet" "$base.tp.log" \
			| sed -e "s/^$code\]: //" -e 's/ is not supported by.*$//' > "$base.reasons"
		if [ -s "$base.reasons" ]; then
			echo "SKIP unsupported" > "$base.result"
		elif "$REF" --color off --cd -s "$f" > "$base.syn.log" 2>&1 < /dev/null; then
			# The syntax check accepts it, so the backend should have too.
			# This is a crash or a spurious diagnostic
			{
				echo "FAIL (backend rejected a valid program): $f"
				[ "$VERBOSE" -eq 1 ] && head -20 "$base.tp.log" | cut -c1-200
			} > "$base.result"
		else
			# Some other diagnostic, i.e. a program that's invalid.  That's
			# expected for some tests
			echo "SKIP invalid $f" > "$base.result"
		fi
		return
	fi

	# The interpreter's result.  Its banner and "Interpreting file" line are
	# the first 5 lines of stdout
	#
	# A test runs from the repo root, like test.f90 does it, because some of them
	# write to paths like build/test-01.txt.  One that can't open a path from
	# there is run again from its own directory with `--cd`, for those that read
	# files next to themselves
	#
	# The long tests always run from their own directory, where their input.txt is
	rundir="$ROOT"
	if [ "$LONG" -eq 1 ]; then
		rundir="$dir"
		with_timeout "$REF" --color off --cd "$f" > "$base.exp.raw" 2> "$base.exp.err" < /dev/null
	else
		with_timeout "$REF" --color off "$f" > "$base.exp.raw" 2> "$base.exp.err" < /dev/null
	fi
	exp_status=$?
	if [ "$LONG" -eq 0 ] && grep -q 'Runtime error\[R8\]' "$base.exp.raw" "$base.exp.err" 2> /dev/null; then
		rundir="$dir"
		with_timeout "$REF" --color off --cd "$f" > "$base.exp.raw" 2> "$base.exp.err" < /dev/null
		exp_status=$?
	fi
	tail -n +6 "$base.exp.raw" > "$base.exp"

	if [ "$exp_status" -eq 124 ] || [ "$exp_status" -eq 142 ]; then
		echo "SKIP timeout $f" > "$base.result"
		return
	fi
	# A file that can't be opened depends on the machine, and the interpreter's
	# message has the path it resolved when it is run with `--cd`.  Only the
	# repro of the error itself is compared
	if [ "$BACKEND" = native ] && grep -q 'Runtime error\[R8\]' "$base.exp.raw" 2> /dev/null \
			&& [[ "$f" != */errors/* ]]; then
		echo "SKIP runtime-error $f" > "$base.result"
		return
	fi
	# An interpreter without bounds checking (see SYNTRAN_BOUNDS_CHECK in CLAUDE.md)
	# aborts with a raw Fortran error on an out of bounds subscript, which is
	# undefined behavior, so there is no result of it to compare with
	if [ "$BACKEND" = native ] && grep -q 'Fortran runtime error' "$base.exp.raw" "$base.exp.err" 2> /dev/null; then
		echo "SKIP out-of-bounds $f" > "$base.result"
		return
	fi
	# A compiled native program reports a runtime error like the interpreter, with
	# the same message, source line, and trace, so those are compared too.  The
	# Fortran backend does not
	if [ "$BACKEND" != native ] && grep -q 'Runtime error' "$base.exp.raw" "$base.exp.err" 2> /dev/null; then
		echo "SKIP runtime-error $f" > "$base.result"
		return
	fi

	if [ "$BACKEND" != native ]; then
		# The compiler writes the .mod files of the program's modules in the
		# working directory, so each file gets its own for them to not clash when
		# running several at once
		mkdir -p "$base.d"
		# shellcheck disable=SC2086  # FFLAGS is several words
		if ! (cd "$base.d" && "$FC" $FFLAGS -o "$base.exe" "$base.f90") > "$base.fc.log" 2>&1; then
			{
				echo "FAIL (does not compile): $f"
				[ "$VERBOSE" -eq 1 ] && head -20 "$base.fc.log"
			} > "$base.result"
			return
		fi
	fi

	# Run where the interpreter did
	(cd "$rundir" && with_timeout "$base.exe" > "$base.out" 2> "$base.err" < /dev/null)
	out_status=$?

	# On Windows, the interpreter's Fortran writes a record ending with CR LF, but
	# a newline inside a string that it writes (a multi-line error report, or
	# `char(10)`) is just LF.  A C program has stdout in text mode and turns every
	# LF into CR LF.  Both are right, so only compare the text
	same=0
	if [ "${OS:-}" = Windows_NT ]; then
		cmp -s <(tr -d '\r' < "$base.out") <(tr -d '\r' < "$base.exp") && same=1
	else
		cmp -s "$base.out" "$base.exp" && same=1
	fi
	if [ "$out_status" -ne "$exp_status" ] || [ "$same" -eq 0 ]; then
		{
			echo "FAIL (output differs, status $out_status vs $exp_status): $f"
			[ "$VERBOSE" -eq 1 ] && diff "$base.exp" "$base.out" | head -20 | cut -c1-200
		} > "$base.result"
		return
	fi

	echo "PASS $f" > "$base.result"
}

if [ "${1:-}" = "--worker" ]; then
	run_one "$2" "$3"
	exit 0
fi

#===============================================================================
# Driver

update_pass_list=0
VERBOSE=0
keep=0
only=""
ref=""
jobs=""
BACKEND=fortran
LONG=0
positional=()
while [ $# -gt 0 ]; do
	case "$1" in
		--update-pass-list) update_pass_list=1 ;;
		-v|--verbose) VERBOSE=1 ;;
		-k|--keep) keep=1 ;;
		--only) shift; only="$1" ;;
		--ref) shift; ref="$1" ;;
		--backend) shift; BACKEND="$1" ;;
		--long) LONG=1 ;;
		-j) shift; jobs="$1" ;;
		*) positional+=("$1") ;;
	esac
	shift
done

CUR="${positional[0]:-build/v1/bin/syntran}"
FC="${positional[1]:-${FC:-gfortran}}"
case "$(basename "$FC")" in
	ifx*|ifort*) default_fflags="-check all -w" ;;
	*)           default_fflags="-fcheck=all -w" ;;
esac
FFLAGS="${FFLAGS-$default_fflags}"
PASS_LIST="utils/transpile-pass.txt"
case "$BACKEND" in
	fortran) ;;
	native)  PASS_LIST="utils/native-pass.txt" ;;
	*)
		echo "error: --backend must be fortran or native, not $BACKEND" >&2
		exit 1
		;;
esac
[ "$LONG" -eq 1 ] && PASS_LIST="${PASS_LIST%.txt}-long.txt"
REF="${ref:-$CUR}"

if [ ! -x "$CUR" ]; then
	echo "error: syntran binary not found or not executable: $CUR" >&2
	exit 1
fi
if [ ! -x "$REF" ]; then
	echo "error: reference binary not found or not executable: $REF" >&2
	exit 1
fi
if [ "$BACKEND" = fortran ] && ! command -v "$FC" > /dev/null 2>&1; then
	echo "error: fortran compiler not found: $FC" >&2
	exit 1
fi

if [ -z "$jobs" ]; then
	jobs="$(getconf _NPROCESSORS_ONLN 2> /dev/null || sysctl -n hw.ncpu 2> /dev/null || echo 4)"
fi

TMP="$(mktemp -d "${TMPDIR:-/tmp}/syntran-transpile.XXXXXX")"
if [ "$keep" -eq 0 ]; then
	trap 'rm -rf "$TMP"' EXIT
else
	echo "keeping generated programs in $TMP"
fi

# Files that are never tested, because their result depends on the machine they
# run on.  These read the system dictionary ~/.local/share/dict/american-english,
# which exists on a dev box but not in CI.  Merely leaving them out of
# transpile-pass.txt isn't enough: they PASS locally, so rebaselining with
# --update-pass-list there would add them back, and CI would then report a
# REGRESSION.  Excluding them here keeps them out of every run
excluded=(
	samples/betweenle.syntran
	samples/wordle.syntran
)

# These pin down edge cases of the interpreter that only the native backend
# matches: shifts by more than the width or a negative count, float -> int of
# NaN and out of range values, and copy-in/copy-out of a method receiver that
# is an array element, and an operand or argument that a later one reassigns
# (`s + f()` where f() assigns `s`), which the interpreter copies as it
# evaluates.  Fortran rejects the shifts and the NaN at compile time, and the
# transpiled program gets a different answer for the receiver and the operands
if [ "$BACKEND" != native ]; then
	excluded+=(
		src/tests/test-src/bitwise/test-05.syntran
		src/tests/test-src/ref/test-10.syntran
		src/tests/test-src/ref/test-11.syntran
	)
fi

# Error repro files are designed to be invalid, and the stack trace tests depend
# on the interpreter's own runtime error output.  The native backend reports
# runtime errors the same way, so it tests the runtime ones (R*) and the stack
# traces too
if [ "$LONG" -eq 1 ]; then
	# The programs that src/tests/long.f90 runs: each call of chk() has a path
	# relative to the most recent `path = '...'`
	files=$(
		awk '
			/^[ \t]*path *= *\x27/ { split($0, q, "\x27"); base = q[2] }
			/call chk\(path\/\/"/ { split($0, q, "\""); print base q[2] }
		' src/tests/long.f90 | sort
	)
else
	files=$(
		{
			find samples -name '*.syntran'
			if [ "$BACKEND" = native ]; then
				# implicit-ret.syntran needs a build with SYNTRAN_BOUNDS_CHECK, and
				# is about an alias of the interpreter's that a compiled program
				# doesn't have
				find src/tests/test-src -name '*.syntran' \
					-not -path 'src/tests/test-src/errors/*' \
					-not -name 'implicit-ret.syntran'
				find src/tests/test-src/errors -name 'R*.syntran'
			else
				find src/tests/test-src -name '*.syntran' \
					-not -path 'src/tests/test-src/errors/*' \
					-not -path 'src/tests/test-src/stacktrace/*'
			fi
		} | grep -vxF "$(printf '%s\n' "${excluded[@]}")" | sort
	)
fi
if [ -n "$only" ]; then
	files=$(echo "$files" | grep -E "$only")
fi

# A compiled program only checks its subscripts with --bounds-check, so it is
# asked to iff the reference interpreter checks, and they report the same R33
NATIVE_FLAGS=""
if "$REF" --version 2> /dev/null | grep -Eq 'bounds check +on'; then
	NATIVE_FLAGS="--bounds-check"
fi

# Test each file in a subprocess, `jobs` at a time.  A file's working files are
# all named "$TMP/t<index>.*"
export CUR REF FC FFLAGS ROOT VERBOSE BACKEND LONG TIMEOUT NATIVE_FLAGS
# (No path in the repo has a space in it)
echo "$files" | awk -v tmp="$TMP" 'NF { print $0; print tmp "/t" NR }' \
	| xargs -n 2 -P "$jobs" bash "${BASH_SOURCE[0]}" --worker

#===============================================================================
# Summarize

npass=0
nskip=0
nfail=0
passed=()
other_skips=()

for res in "$TMP"/t*.result; do
	[ -f "$res" ] || continue
	verdict="$(head -1 "$res")"
	case "$verdict" in
		PASS*)
			npass=$((npass + 1))
			passed+=("${verdict#PASS }")
			;;
		SKIP*)
			nskip=$((nskip + 1))
			# Not a skip because of an unsupported construct
			[ "$verdict" != "SKIP unsupported" ] && other_skips+=("$verdict")
			;;
		*)
			nfail=$((nfail + 1))
			cat "$res"
			;;
	esac
done

# Sorted, so that the pass list is stable
if [ "${#passed[@]}" -gt 0 ]; then
	sorted_passed=()
	while IFS= read -r line; do sorted_passed+=("$line"); done < <(printf '%s\n' "${passed[@]}" | sort)
	passed=("${sorted_passed[@]}")
fi

cat "$TMP"/t*.reasons 2> /dev/null > "$TMP/reasons.txt"
if [ -s "$TMP/reasons.txt" ]; then
	echo
	echo "unsupported constructs, by number of diagnostics:"
	sort "$TMP/reasons.txt" | uniq -c | sort -rn | head -25
fi

if [ "$VERBOSE" -eq 1 ] && [ "${#other_skips[@]}" -gt 0 ]; then
	echo
	echo "skipped for another reason (invalid program, or a runtime error):"
	printf '  %s\n' "${other_skips[@]}"
fi

echo
echo "${BACKEND/fortran/transpile}: $npass passed, $nskip skipped (unsupported or not comparable), $nfail failed"

status=0
[ "$nfail" -gt 0 ] && status=1

if [ "$update_pass_list" -eq 1 ]; then
	printf '%s\n' "${passed[@]}" > "$PASS_LIST"
	echo "wrote $PASS_LIST (${#passed[@]} files)"
elif [ -f "$PASS_LIST" ] && [ -z "$only" ]; then
	# Anything required which didn't pass has regressed
	missing=0
	while IFS= read -r req; do
		[ -z "$req" ] && continue
		for ex in "${excluded[@]}"; do
			if [ "$ex" = "$req" ]; then
				echo "error: $req is excluded in $0 but listed in $PASS_LIST"
				missing=$((missing + 1))
				continue 2
			fi
		done
		found=0
		for p in "${passed[@]+"${passed[@]}"}"; do
			if [ "$p" = "$req" ]; then found=1; break; fi
		done
		if [ "$found" -eq 0 ]; then
			echo "REGRESSION: $req is in $PASS_LIST but no longer passes"
			missing=$((missing + 1))
		fi
	done < "$PASS_LIST"
	[ "$missing" -gt 0 ] && status=1
fi

exit $status
