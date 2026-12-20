
![](https://github.com/JeffIrwin/syntran/workflows/CI/badge.svg)

# Syntran

<!-- [![](doc/imgs/logo-syntran-128p.png)](https://github.com/JeffIrwin/syntran/blob/main/samples/logo.syntran) -->
[![](doc/imgs/logo-syntran-128p.png)](samples/logo.syntran)

## [Syntax translator](https://www.practo.com/medicine-info/syntran-100-mg-capsule-18930)

_An interpreter and compiler written in Fortran_

> Jerry: Fungicide. I mean what could she have?
>
> Elaine: I don't know.
>
> Kramer: Fungus.

Syntran is an array-oriented language -- basically MATLAB but with curly braces, type checking, and zero-indexed arrays.

By default, syntran runs a program on an efficient stack-based bytecode VM with
performance roughly on par with python. Vectorized array operations use native
Fortran constructs, offering numpy-like performance without requiring any
third-party dependencies.  See the [benchmarks](src/benchmarks/README.md).
Syntran can also compile a program with LLVM, either ahead of time (AOT) to a
[native executable](#compiling-natively-with-llvm), or just in time (JIT) in
memory to run it right away, for much more speed.

Syntran can run standalone scripts, serve as a desktop calculator in its REPL,
or be embedded in Fortran applications through its [API](doc/api.md).

## Try it online

You can run syntran in your browser at
**[syntran.jeffirwin.xyz](https://syntran.jeffirwin.xyz/)** -- no install
required.  It's like a basic [Compiler
Explorer](https://godbolt.org/) for syntran:  pick one of several samples from
the dropdown, edit it, or write your own code in the web editor and run it.

To run syntran locally instead, install a binary or build from source as
described below.

## Install binary

To run syntran, you can either install a binary or build it from the Fortran source code.  To build it from source, [see the next section](#build-syntran-from-source).

Download the binary from the latest github release for your operating system:

### Linux
<!-- syntran-begin mode=skip reason="shell installation command, not syntran code" -->
```
curl -LO "https://github.com/JeffIrwin/syntran/releases/latest/download/syntran-linux.zip"
unzip syntran-linux.zip
chmod +x ./syntran
./syntran -h
```
<!-- syntran-end -->

The binary asset `syntran-linux.zip` works on most distros:  alma, arch, debian, fedora, kali, rocky, and ubuntu.

<!--
// The rocky binary is the official binary now.  It used to be ubuntu, but the
// rocky binary works on ubuntu.  One downside of this is that rocky does not have
// libgfortran.a and thus cannot statically link to it like ubuntu can, but we also
// have the libquadmath.so too.  Could possibly get around this by building
// gfortran from source on rocky, but I'm not going to spend the ci/cd on that (it
// takes a couple hours locally, see docker/Dockerfile.gcc)
//
// The ubuntu binary is still built and uploaded, but I probably won't bother
// documenting it or copying it to the release assets

### Linux (rocky and alma)
```
curl -LO "https://github.com/JeffIrwin/syntran/releases/latest/download/syntran-rocky.zip"
unzip syntran-rocky.zip
chmod +x ./syntran
./syntran -h
```

Note that there is an extra step to set the `LD_LIBRARY_PATH` here, because the
rocky build image cannot statically link libgfortran.  This works on ubuntu and
probably other distros too, or you can just use the more universal asset above.
-->

### Windows
<!-- syntran-begin mode=skip reason="shell installation command, not syntran code" -->
```
curl -LO "https://github.com/JeffIrwin/syntran/releases/latest/download/syntran-windows.zip"
tar -xvf syntran-windows.zip
.\syntran -h
```
<!-- syntran-end -->
Or, download and unzip it however you like.

More or less any terminal on Windows should work, but [Windows Terminal](https://aka.ms/terminal) supports colors and arrow key history better than Windows CMD.  A git bash shell is even better.  Also see the [section on arrow keys](#arrow-keys-and-command-history).

<!-- mac works too but i don't want to encourage apple usery -->

### Toolchain manager

The release zips also have `synup`, which installs several versions of syntran side by side, and switches between them.  It downloads with the `curl` that is already on your system, and checks every download against the release's `SHA256SUMS`.

<!-- syntran-begin mode=skip reason="shell installation command, not syntran code" -->
```
./synup init                # installs the latest release in ~/.syntran
synup install 1.6.0         # an older release
synup install dev           # the latest build of the dev branch
synup default 1.6.0         # which one `syntran` runs.  Or `stable`, or `dev`
synup update                # newest release, and `dev` if installed
synup list
```
<!-- syntran-end -->

`syntran --update` is the same as `synup update`.  [More details](doc/synup.md).

### Path and environment settings

Feel free to add the `~/.syntran/bin/` directory to your PATH environment
variable, or type the full path.

Whenever you see something like `./build/Debug/syntran` or `fpm run` in the rest
of this documentation, replace that with `/path/to/syntran` or
`C:\path\to\syntran.exe` appropriately, depending on your operating system and
where you downloaded the binary.  The `synup` updater places everything is in
`$SYNUP_HOME`, which is `~/.syntran` by default

I recommend running `ulimit -s unlimited` in `~/.bashrc` or at least in your
current shell to remove the stack limit.  Otherwise, syntran can crash with
large recursion depths of recursive function calls (see issue
https://github.com/JeffIrwin/syntran/issues/28).  Copying a very long linked
list, e.g. `let cur = list;`, can also overflow the stack, because it recurses
once per node.

On macOS, the hard limit is about 64 MB, so `ulimit -s unlimited` fails with
`value exceeds hard limit`.  Use `ulimit -s 65520` instead.

## Build syntran from source

Using cmake:

<!-- syntran-begin mode=skip reason="builds the interpreter itself; out of scope for output testing" -->
```
./build.sh
```
<!-- syntran-end -->

If you installed syntran as a binary, you can skip this section.

A [Fortran compiler](https://fortran-lang.org/en/compilers/) and either [CMake](https://cmake.org/download/) or [FPM](https://fpm.fortran-lang.org/index.html) are required.  Supported compilers are gfortran 11 through 15, or Intel 2025.2.  Also check `matrix.gfortran` in the [github actions workflow ](.github/workflows/main.yml) to see which compilers are regularly tested in CI/CD.  For performance, gfortran is recommended over Intel.  A BLAS/LAPACK library is also needed by default, see [below](#blas-and-lapack).

Two independent build systems are provided for syntran.  You can either use cmake, which is run by `build.sh` as shown above, or you can use the Fortran Package Manager `fpm`:

<!-- syntran-begin mode=skip reason="builds the interpreter itself; out of scope for output testing" -->
```
fpm build
```
<!-- syntran-end -->

Other `fpm` commands are available, such as `fpm test`, `fpm run`, `fpm
install`, etc.  Most of the example commands in this documentation will assume
that cmake was used, but there is usually an fpm alternative.

`build.sh` can drive either build system with the same options, so you don't
have to remember the `fpm --features` combinations:

<!-- syntran-begin mode=skip reason="builds the interpreter itself; out of scope for output testing" -->
```
./build.sh                       # cmake, debug
./build.sh release --fpm --test  # fpm, release, then run the short tests
./build.sh --no-llvm --no-blas   # opt out of the optional libraries
```
<!-- syntran-end -->

The native backend ([LLVM](doc/native.md)) and BLAS/LAPACK are both
auto-detected, and the options `--llvm`/`--no-llvm` and `--blas`/`--no-blas`
force them on or off.  `--blas-dir DIR` looks for BLAS/LAPACK in a nonstandard
directory.  The fpm binaries are installed to `build/fpm/<Debug|Release>/bin/`.
Run `./build.sh --help` for the full list.

As an alternative to installing dependencies yourself, you can run syntran in a
docker container using the included [Dockerfile](Dockerfile).  See the
[instructions for docker](doc/docker.md).

You shouldn't need to worry about this, but note that some of the source code is
auto-generated.  [Go here for details](doc/src-gen.md).

### BLAS and LAPACK

The `@` operator on `f32`/`f64` arrays, `std::solve()`, and
`std::lu_factor()`/`std::lu_solve()` call BLAS and LAPACK.  Binary releases
already have them linked in statically, so this only matters if you build from
source.  The Linux and Windows releases bundle OpenBLAS and LAPACK, and their
license notices are in [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md), which
is shipped alongside the binary.  Install an optimized implementation (OpenBLAS), not the much slower
reference `libblas`/`liblapack`:

- macOS: nothing to install, the Accelerate framework is used
- Debian/Ubuntu: `sudo apt-get install libopenblas-dev`
- Fedora/Rocky/Alma: `sudo dnf install --enablerepo=crb openblas-devel blas-devel lapack-devel`
- Alpine: `apk add openblas-dev`, then `ln -s libopenblas.so /usr/lib/libblas.so`
- Windows: install OpenBLAS from MSYS2 with
  `pacman -S mingw-w64-ucrt-x86_64-openblas`, copy
  `C:\msys64\ucrt64\lib\libopenblas.a` to `build/openblas/libblas.a` and
  `build/openblas/liblapack.a` in the syntran directory, and pass
  `--flag "-fopenmp -Lbuild/openblas"` to fpm.  See the "Install OpenBLAS windows" step in
  the [github actions workflow](.github/workflows/main.yml) for the full recipe.
  Note that `build.sh` (cmake) doesn't look for BLAS on Windows and always
  builds with the portable fallbacks described below

To build without BLAS and LAPACK, define `SYNTRAN_NO_BLAS`.  Portable Fortran
fallbacks are used instead, which give the same results up to rounding but are
slower for large matrices.  Nothing needs to be installed:

<!-- syntran-begin mode=skip reason="builds the interpreter itself; out of scope for output testing" -->
```
# cmake, via build.sh.  SYNTRAN_NO_BLAS=1 ./build.sh does the same
./build.sh --no-blas

# fpm, which needs version 0.13.0 or later
fpm build --features release,noblas
fpm test test --features debug,noblas
```
<!-- syntran-end -->

With fpm, `--features` takes the place of `--profile`, so name `release` or
`debug` in the list.

If you depend on syntran from your own fpm project, see
[doc/api.md](doc/api.md#blas-and-lapack).

## Run

Start the REPL.  Adjust the path if you built with fpm or installed a binary:

<!-- syntran-begin mode=skip reason="starts an interactive REPL with no input; nothing to assert" -->
```
./build/Debug/syntran
```
<!-- syntran-end -->

Then enter arithmetic expressions like `1 + 2 * 3;` in the REPL.  Semicolons are required at the end of statements!

<!-- cpp is the closest match I can find for markdown syntax highlighting -->
<!-- syntran-begin mode=skip reason="illustrates the syntran$ prompt convention itself, not a `// result` style block" -->
```cpp
syntran$ 1 + 2 * 3;
7
syntran$ (1 + 2) * 3;
9
```
<!-- syntran-end -->

Expressions are evaluated immediately and the result is printed to the console.  In the rest of this documentation, we will hide the `syntran$` prompt and show the result as a `// comment`, so you can copy and paste code blocks straight into the REPL.

Use two asterisks for exponent powers, like Fortran and Scilab:

<!-- syntran-begin mode=repl group=intro-arith -->
```cpp
5 ** 2;
// 25
```
<!-- syntran-end -->

There's no need to [import `math.h`](https://en.cppreference.com/w/c/numeric/math/pow) and call the `pow()` function!

Powers group the same way as in Fortran, Python, and math notation.  They are right-associative, and they bind tighter than a unary minus:

<!-- syntran-begin mode=repl group=intro-arith -->
```cpp
2 ** 3 ** 2;
// 512

(2 ** 3) ** 2;
// 64

-2 ** 2;
// -4

(-2) ** 2;
// 4
```
<!-- syntran-expect
25
512
64
-4
4
-->
<!-- syntran-end -->

## Variables, Booleans, and type checking

Variable declarations use the [`let` keyword](https://doc.rust-lang.org/std/keyword.let.html) as in Rust.  This is also similar to JavaScript, except there is no `var` keyword.  Variables are mutable.

Integer `i32` and `i64`, float `f32` and `f64`, string `str`, and Boolean `bool` types are supported.  Attempting operations on the wrong types yields an error, e.g. trying to add a bool or use logical `and` on an int or float.

<!-- syntran-begin mode=repl group=vars-bool -->
```cpp
let foo = 1;
let bar = 2;
let baz = 4;

baz = 3;

foo + bar * baz;
// 7

let p = true;
let q = false;

p or q;
// true

not q and foo + bar == baz;
// true

foo and p;
// Error[E48]: binary operator `and` is not defined for types i32 and bool
//   --> <stdin>:1:5
//    |
//  1 | foo and p;
//    |     ^^^ wrong types for this binary operator
```
<!-- syntran-expect
1
2
4
3
7
true
false
true
true
Error[E48]: binary operator `and` is not defined for types i32 and bool
  --&gt; <stdin>:1:5
   |
 1 | foo and p;
   |     ^^^ wrong types for this binary operator
-->
<!-- syntran-end -->

Logical keywords `true`, `false`, `not`, `and`, and `or` are like Fortran's (e.g. `.true.`) but without the dots.  Note that they are lower case-sensitive, unlike Python (e.g. `True`).

### Floating point types

The default floating point type is `f64`, i.e. double precision.  To make an `f32` float literal, append an `'f32` suffix, like in the C language.  For example:
- the literal `1.0` is of type `f64`
- the literal `1.0'f32` is of type `f32`
- the literal `6.0221408e+23` (Avogadro's number) is of type `f64`
- the literal `6.0221408e+23'f32` is of type `f32`

When float types are mixed in an arithmetic expression, the result is casted up to the higher precision of the operands.  For example:
<!-- syntran-begin mode=repl group=float-cast -->
```rust
let x = 1.0 + 1.0'f32;
```
<!-- syntran-expect
    2.000000000000000E+00
-->
<!-- syntran-end -->
Here, the variable `x` is of type `f64`.

There is also an option to denote `f32` types with a simple `f` suffix like in
C, e.g. `1.0f`.  However, the full type name after an apostrophe is preferred,
as this extends to other types.

### Integer types

There isn't really a _default_ integer type in the same way that `f64` is the
default float type.

Small integer literals, in an absolute sense of being close to 0, are `i32`.
Larger integer literals outside the `i32` range are automatically inferred as
`i64`.  For example:
- the literal `2000000000` is of type `i32`
- the literal `3000000000` is of type `i64`
- the literal `-2000000000` is of type `i32`
- the literal `-3000000000` is of type `i64`

Small literals can be explicitly cast up to `i64` either by using a type suffix
or by using the [`i64()` function](doc/intrinsics.md#i64):
- `42'i64` is of type `i64`
- `i64(42)` is a function call with a literal argument `42` of type `i32`, and
  the function returns type `i64`

Be careful with integer overflow.  For example, `2000000000 + 2000000000` will
overflow silently and without warning.  If you expect large values, cast at
least one of the operands up to `i64`.

## Comments

Only single-line `// comments` are supported.  There are _no_ multi-line `/*comments*/`.

## Arrow keys and command history

In many shells such as `bash`, the up and down arrow keys can be used to scroll through the command history.  For example, hit the up arrow key and then ENTER to repeat the previous command, or hit the up arrow key twice to go two commands back.

Syntran's REPL supports this out of the box, on Linux, macOS, and Windows alike, using the vendored [isocline](https://github.com/daanx/isocline) line-editing library (see `external/isocline` and `src/line_edit.f90`).  When you run `syntran` interactively:

<!-- syntran-begin mode=skip reason="starts an interactive REPL with no input; nothing to assert" -->
```
./build/Debug/syntran
```
<!-- syntran-end -->

the arrow keys move the cursor and scroll through history, Ctrl+R starts a reverse history search, and command history is saved across separate invocations of `syntran` in `~/.syntran_history` (`%USERPROFILE%\.syntran_history` on Windows).  Hit Ctrl+D on an empty line to exit the REPL.

No extra install or alias is required; this replaces the old `rlwrap`-based workaround.

## Syntax highlighting

I do not plan on writing any syntax highlighting plugins.

The easiest way to get highlighting is to have your editor treat syntran as a similar language.  Rust is a pretty good match with keywords like `let`, `fn`, and type names `i32`, `f64`, etc.  C++ is also an ok match (it has `and` and `or` keywords).

For neovim, add this line to your `~/.config/nvim/ftdetect/syntran.lua` file:

<!-- syntran-begin mode=skip reason="neovim lua config snippet, not syntran code" -->
```lua
vim.cmd.autocmd("BufRead,BufNewFile *.syntran set filetype=rust")
```
<!-- syntran-end -->

## Command-line usage

### Saving scripts in a file

As programs get longer and more complicated, it becomes difficult to enter them into the REPL.  To run a whole file, provide it as a command line argument:

<!-- syntran-begin mode=skip reason="shell invocation example" -->
```
./build/Debug/syntran samples/primes-1.syntran
```
<!-- syntran-end -->

<!--
Note: global block statement is not required as of 0.0.13.  Multiple statements (and functions) are parsed at the global scope.
-->

### Compiling natively with LLVM

When built with LLVM, syntran can also AOT-compile a program straight to a
native executable, with no Fortran compiler involved:

<!-- syntran-begin mode=skip reason="shell invocation example" -->
```
syntran --aot fib fib.syntran
./fib
```
<!-- syntran-end -->

See [doc/native.md](doc/native.md) for what it supports, and how to build
syntran with it.

To JIT-compile a program in memory and run it right away, use `--jit`.

### Transpiling to Fortran (deprecated)

**Deprecated in 1.8:**  `--transpile` will be removed in a future release, likely
1.9 or 1.10.  Use `--aot` or `--jit` instead.

Instead of running a program, `syntran --transpile`
translates it to a standalone modern Fortran program, which you compile
yourself with the Fortran compiler of your choice:

<!-- syntran-begin mode=skip reason="shell invocation example" -->
```
syntran --transpile fib.f90 fib.syntran
gfortran -O3 fib.f90 -o fib
./fib
```
<!-- syntran-end -->

Most of the language is supported, including structs, enums, modules, `switch`,
file I/O, and function pointers.  The call stack
(`std::caller()` and friends) is not.  See [doc/transpile.md](doc/transpile.md)
for what is supported, and for how the generated program differs from
running the program normally.

### Other command-line arguments

Run `syntran -h` to see a comprehensive listing of syntran command-line arguments:

<!-- syntran-begin mode=help group=help-usage -->
```
 syntran 1.7.0
 https://github.com/JeffIrwin/syntran

 Usage: syntran [OPTIONS] [FILE] [-- <ARGS>...]
        syntran [OPTIONS] -c <CMD>
        syntran help [OPTION]

 Modes:
   -c, --command <CMD>
           Run program passed in as string
   -i, --interactive
           Interpret a file then start an interactive shell
   -s, --syntax-only
           Parse and type check without running the program
   -j, --jit
           Compile the program just in time with LLVM and run it right away
   -o, --aot <FILE>
           Compile the program ahead of time with LLVM to an executable <FILE>
           (or an object <FILE>.o, or LLVM IR <FILE>.ll)
   -t, --transpile <FILE>
           Write the program as Fortran source to <FILE> ('-' for stdout)
           instead of running it (deprecated)

 Compile options:
   -b, --bounds-check
           With --aot or --jit, report an out of bounds subscript as an error
       --keep-unused-fns
           With --transpile, also write fns that nothing calls

 Run options:
       --cd
           Resolve the script's relative file paths against its own directory
       --permissive-return
           Downgrade missing-return errors to warnings
       --fmax-errors <N>
           Limit max error messages to <N> [default: 4]
       -- <ARGS>...
           Pass remaining arguments to script via std::args()

 Output:
   -q, --quiet
           Don't print the banner, only errors and println calls
       --color <WHEN>
           Set ANSI text color [possible values: auto, on, off] [default: auto]

 General:
   -h, --help [OPTION]
           Show this help, or more about one option
       --version
           Show version and build details
       --update
           Update to the latest release, by running `synup update`

 Run `syntran help <OPTION>` for more about one, e.g. `syntran help -c`
```
<!-- syntran-expect
 syntran X.Y.Z
 https://github.com/JeffIrwin/syntran
 Usage: syntran [OPTIONS] [FILE] [-- <ARGS>...]
        syntran [OPTIONS] -c <CMD>
        syntran help [OPTION]
 Modes:
   -c, --command <CMD>
           Run program passed in as string
   -i, --interactive
           Interpret a file then start an interactive shell
   -s, --syntax-only
           Parse and type check without running the program
   -j, --jit
           Compile the program just in time with LLVM and run it right away
   -o, --aot <FILE>
           Compile the program ahead of time with LLVM to an executable <FILE>
           (or an object <FILE>.o, or LLVM IR <FILE>.ll)
   -t, --transpile <FILE>
           Write the program as Fortran source to <FILE> ('-' for stdout)
           instead of running it (deprecated)
 Compile options:
   -b, --bounds-check
           With --aot or --jit, report an out of bounds subscript as an error
       --keep-unused-fns
           With --transpile, also write fns that nothing calls
 Run options:
       --cd
           Resolve the script's relative file paths against its own directory
       --permissive-return
           Downgrade missing-return errors to warnings
       --fmax-errors <N>
           Limit max error messages to <N> [default: 4]
       -- <ARGS>...
           Pass remaining arguments to script via std::args()
 Output:
   -q, --quiet
           Don't print the banner, only errors and println calls
       --color <WHEN>
           Set ANSI text color [possible values: auto, on, off] [default: auto]
 General:
   -h, --help [OPTION]
           Show this help, or more about one option
       --version
           Show version and build details
       --update
           Update to the latest release, by running `synup update`
 Run `syntran help <OPTION>` for more about one, e.g. `syntran help -c`
-->
<!-- syntran-end -->

Each option has a page with more details and examples, which any of
`syntran help -c`, `syntran help command`, `syntran -h -c`, or `syntran -c -h`
shows.

Although the semantic version is always shown, `--version` shows more details:
<!-- syntran-begin mode=skip reason="--version output embeds git commit and build date, inherently unstable" -->
```
 syntran 1.7.0
 https://github.com/JeffIrwin/syntran

   commit        a62ce5b
   built         Nov  6 2026
   compiler      gfortran 14.2.0
   bounds check  off
   blas          OpenBLAS 0.3.20 NO_AFFINITY Haswell MAX_THREADS=64
   llvm          linked
```
<!-- syntran-end -->
This can be helpful for binary installations.  It also shows whether BLAS and LLVM are linked, and if BLAS is, which one.  The `blas` row says `not linked` for a build with `SYNTRAN_NO_BLAS`, and `reference or unrecognized` if it's not OpenBLAS or Accelerate, since the reference BLAS can't be told from, say, MKL.  If you built from source, most of the details are pointlessly redundant, and the `commit` will not be shown.

## Calling syntran from Fortran

Syntran is a Fortran library as well as an executable, so a Fortran program can
evaluate syntran source directly.  Hand a string to one of the
`syntran_eval_*()` functions and get a Fortran value back:

<!-- syntran-begin mode=skip reason="Fortran host program, not syntran code" -->
```fortran
program main
    use syntran
    implicit none

    integer :: io
    real(kind = 8) :: x

    x = syntran_eval_f64('sqrt(2.0) * 3.0;', quiet = .true., io = io)
    if (io /= exit_success) error stop 'syntran failed'
    print *, x
end program main
```
<!-- syntran-end -->

Typed functions are provided for `i32`, `i64`, `f32`, `f64`, `bool`, and `str`,
and `syntran_eval()` returns any result as a string.  Pass `quiet = .true.`
from a host program, or else a runtime error in the syntran source will call
`exit()` and end your program too.

See [doc/api.md](doc/api.md) for the full reference and for how to depend on
syntran from your own fpm project (note that a plain `git` dependency doesn't
work yet), and [`example/`](example) for programs which you can run with
`fpm run --example eval_basic`.

## If statements and for loops

If, else if, and else statements work like you might expect for languages similar to C.  Like Rust, parentheses around the condition are optional:

<!-- syntran-begin mode=repl group=if-else -->
```cpp
let condition = false;
let other_condition = true;

let foo = 0;
let bar = 0;
if condition {
    foo = 1;
    bar = 2;
} else if other_condition {
    foo = 3;
    bar = 4;
} else {
    foo = 5;
    bar = 6;
}

foo + bar;
// 7
```
<!-- syntran-expect
false
true
0
0
4
7
-->
<!-- syntran-end -->

When the clause of the if statement is only a single statement, braces `{}` are optional.

An `if` can also be used as a value, like the ternary operator `c ? a : b` in C:

<!-- syntran-begin mode=repl group=if-expr -->
```rust
fn describe(n: i32): str
{
    return if n == 0 { "none" } else if n == 1 { "one" } else { "many" };
}

let x = -3;
let sign = if x < 0 { -1 } else { 1 };
println(sign);
println(describe(1), " ", describe(5));

// Only the branch that's taken is evaluated, so this doesn't go out of bounds
let v = [1, 2, 3];
let i = 7;
println(if i < size(v, 0) { v[i] } else { 0 });
```
<!-- syntran-expect
-3
-1
-1
one many
[1, 2, 3]
7
0
-->
<!-- syntran-end -->

Such an `if` has to have an `else`, and both of its branches have to be of the same type, without any conversion between number types.  Each branch is a single value in braces, without a `;`.  The braces are required, even though they're optional for an `if` statement, because a value like `-1` or `[1, 2]` would otherwise continue the condition.  An `if` at the start of a statement is always an `if` statement.  In the middle of an expression, it binds as tightly as a name does, so `if c { 1 } else { 2 } + 3` adds 3 to either value.  `switch` can't be used as a value.

The bounds of for loops, like ranges in Rust and Python, are inclusive of the starting bound and exclusive of the ending bound:
<!-- syntran-begin mode=repl group=for-basic -->
```cpp
for i in [0: 5]
    println(i);
// 0
// 1
// 2
// 3
// 4
```
<!-- syntran-expect
0
1
2
3
4
-->
<!-- syntran-end -->
I will often refer to the *starting bound* and *ending bound* as the lower
and upper bounds respectively.  This is how the variables are named in
syntran's source code.  However, it is a poor choice of words for negative or downward
steps:
<!-- syntran-begin mode=repl group=for-downward -->
```rust
for i in [5: -1: 0]
    println(i);
// 5
// 4
// 3
// 2
// 1
```
<!-- syntran-expect
5
4
3
2
1
-->
<!-- syntran-end -->

## Example:  calculating prime numbers inefficiently

With only these language features, we can make a short program to find prime numbers:

<!-- syntran-begin mode=repl group=primes-for -->
```cpp
// Get the largest prime number less than n
let n = 100;

// Initialize the largest prime found so far
let prime = 0;

// This check is O(n**2) time, which might be the best we can do without
// arrays

// This example sticks to the features covered so far.  With `while` loops or
// `break` statements (see below), we could loop from n downwards and stop as
// soon as we find the first prime
for i in [0: n]
{
    // Check if i is composite, i.e. not prime
    let is_composite = false;

    // Largest possible divisor of i is i/2.  Actually it's sqrt(i) but
    // I don't have a sqrt fn yet
    for j in [2: i/2 + 1]
    {
        // Is i divisible by j?
        let divisible = i % j == 0;
        is_composite = is_composite or divisible;
    }

    if not is_composite
        prime = i;
}

// Final result
println(prime);
// 97
```
<!-- syntran-expect
100
0
97
-->
<!-- syntran-end -->

## Variable scoping

Each block statement has its own scope for variables.  [Inner blocks can shadow](https://en.wikipedia.org/wiki/Variable_shadowing) outer blocks:

<!-- syntran-begin mode=repl group=scoping -->
```cpp
let expect_2a = 0;
let expect_4a = 0;
let expect_2b = 0;
let expect_1a = 0;

let v = 1;
{
    // The LHS variable shadows and is initialized to the RHS value from the outer block
    let v = v + 1;
    expect_2a = v;

    {
        let v = v * 2;
        expect_4a = v;
    }

    expect_2b = v;
}

expect_1a = v;

expect_2a == 2 and
expect_4a == 4 and
expect_2b == 2 and
expect_1a == 1;
// true
```
<!-- syntran-expect
0
0
0
0
1
2
1
true
-->
<!-- syntran-end -->

## While loops

With the addition of while loops to the language, we can make some optimizations to the simple prime number sieve from above.  We can break the outer loop as soon as the first prime number is found, and we can break the inner loop as soon as we find out a number is _not_ prime:

<!-- syntran-begin mode=repl group=primes-while -->
```cpp
// Get the largest prime number less than n
let n = 1000000;

// Initialize
let prime = 0;
let i = n;

while prime == 0
{
    i = i - 1;  // loop from n downwards

    let is_composite = false;

    let j = 1;
    while j < i/2 + 1 and not is_composite
    {
        j = j + 1;

        let divisible = i % j == 0;
        is_composite = is_composite or divisible;
    }

    if not is_composite
        prime = i;
}

println(prime);
// 999983
```
<!-- syntran-expect
1000000
0
1000000
999983
-->
<!-- syntran-end -->

With this method we can search for primes near 1 million in less than a second.  How long does the for loop version take to find primes up to a million?

## Example:  calculating π and a sine function inefficiently

With the addition of a 32-bit floating point type to the language, we can start to do some more interesting numerical work.

We can calculate the mathematical constant π [exteremely inefficiently](https://github.com/JeffIrwin/syntran/blob/main/samples/pi-1.syntran) using the slowly converging [Madhava-Leibniz series](https://en.wikipedia.org/wiki/Leibniz_formula_for_%CF%80), or we can use a slightly less inefficient [BBP-type formula](https://mathworld.wolfram.com/PiFormulas.html).  Just don't try to use π as a variable identifier name, because syntran source code is ASCII.

Then we can calculate a sine function using its [Taylor series expansion](https://en.wikipedia.org/wiki/Taylor_series):

<!-- syntran-begin mode=repl group=pi-sine -->
```cpp
// Calculate π
let pi = 0.0;

for k in [0: 10]
{
    pi += 1 / (16.0 ** k) *
        (
            4.0 / (8*k + 1) -
            2.0 / (8*k + 4) -
            1.0 / (8*k + 5) -
            1.0 / (8*k + 6)
        );
}

println(pi);
// 3.141592653589791E+00

// x is 30 degrees (in radians)
let x = pi / 6;

// Calculate sin(x) using Taylor series

// Initialize Taylor series terms
let xpow = x;
let factorial = 1;
let sign = 1;

// Sum odd terms only
let sinx = 0.0;
for k in [1: 10]
{
    sinx += sign * xpow / factorial;
    xpow *= x ** 2;
    factorial *= (2*k) * (2*k + 1);
    sign = -sign;
}

println(sinx);
// 4.999999999999908E-01
```
<!-- syntran-expect
    0.000000000000000E+00
    3.141592653589791E+00
    5.235987755982986E-01
    5.235987755982986E-01
1
1
    0.000000000000000E+00
    4.999999999999908E-01
-->
<!-- syntran-end -->

At the end of all those transcendental functions and numbers, we get the suprisingly rational result `sin(pi / 6) == 0.5`, or `4.999999E-01` with 32 bit floats.

### Notes on casting in arithmetic expressions

There are several operations you have to be careful with in the sine example above.

In the pi series, there is a float term `16.0 ** k`.  The loop iterator `k` is an integer, so if we used a literal integer `16` instead of the float `16.0`, that would quickly overflow even for the relatively small upper loop bound `k < 10`.  Hence, we raise a float base to an int power, which yields a float result that is safe from overflow for these values.

Similarly, the pi term `4.0 / (8*k + 1)` has a float numerator and int denominator.  Again we must use a float to avoid integer division.

Syntran is not a [nanny language](https://retrocomputing.stackexchange.com/a/15379/26435), but it allows you to do numeric work without constantly manually casting things [`as f64` like in Rust](https://doc.rust-lang.org/rust-by-example/types/cast.html).

## Switch statements

A `switch` statement compares one subject expression against a series of `case` arms and runs the body of the first arm that matches, in source order.  There is no fallthrough between arms (no `break` is needed to prevent one), and a `case` may list several comma-separated values that all lead to the same body:

<!-- syntran-begin mode=repl group=switch-basic -->
```rust
fn greet(name: str): str
{
    switch name
    {
        case "foo"
        {
            return "got foo";
        }
        case "bar", "baz"
        {
            return "bar-ish";
        }
        default
        {
            return "other";
        }
    }
}

println(greet("foo"));
println(greet("baz"));
println(greet("qux"));
```
<!-- syntran-expect
got foo
bar-ish
other
-->
<!-- syntran-end -->

The `default` arm is optional and its position among the other arms doesn't matter.  If no arm matches and there's no `default`, the `switch` is simply a no-op and execution continues with whatever comes after it.

`case` values can be any expression, not just literals -- variables, function calls, and (as below) enum variants are all fine, and are compared to the subject with `==`:

<!-- syntran-begin mode=repl group=switch-enum -->
```rust
enum Suit
{
    Hearts,
    Diamonds,
    Clubs,
    Spades,
}

fn color(s: Suit): str
{
    switch s
    {
        case Suit.Hearts, Suit.Diamonds
        {
            return "red";
        }
        case Suit.Clubs, Suit.Spades
        {
            return "black";
        }
        default
        {
            return "unknown";
        }
    }
}

println(color(Suit.Hearts));
println(color(Suit.Spades));
```
<!-- syntran-expect
red
black
-->
<!-- syntran-end -->

The subject expression is evaluated exactly once, no matter how many `case` arms it's tested against, so it's safe to switch on a function call that has side effects.  A `switch` is a statement (not an expression, unlike Rust's `match`), and `break`/`continue` inside an arm's body refer to the nearest enclosing loop, exactly as they would inside an `if`-clause.

`switch` can compare `bool`, `i32`, `i64`, `f32`, `f64`, `str`, and `enum` subjects, and arrays of any of those.  Structs (and arrays of them) can't be `switch` subjects, since equality on them isn't defined.

An array subject is matched *whole*: a `case` value matches only if it's an array with the same rank, the same shape, and the same elements as the subject.  A `case` array of a different length just doesn't match, it's not an error.  This is stricter than the elementwise `==` operator on arrays, and a scalar `case` value is not allowed against an array subject:

<!-- syntran-begin mode=repl group=switch-array -->
```rust
fn name_of(rgb: [i32; :]): str
{
    switch rgb
    {
        case [255, 0, 0]
        {
            return "red";
        }
        case [0, 255, 0], [0, 128, 0]
        {
            return "green-ish";
        }
        default
        {
            return "other";
        }
    }
}

println(name_of([255, 0, 0]));
println(name_of([0, 128, 0]));
println(name_of([255, 0]));
```
<!-- syntran-expect
red
green-ish
other
-->
<!-- syntran-end -->

Case values are tested in source order and testing stops at the first match, so a later arm's value expression is never evaluated once an earlier one matches -- safe to rely on if a value expression is a function call with side effects.  Several values on one `case` are separated by commas (a trailing comma is allowed, e.g. `case 1, 2, { ... }`, as long as the arm's body is a block or a keyword statement like `return` -- an expression-statement body such as `case 1 println("hi");` must follow the last value directly, because after a comma it would read as another case value); `case 1 | 2` is the bitwise-or expression `3`, not an or-pattern matching either value.

A `case` value can also be a `lo:hi` range, and any value or range in the list can be followed by a `when` guard that must also be true for the arm to match:

<!-- syntran-begin mode=repl group=switch-range -->
```rust
fn grade(score: i32): str
{
    switch score
    {
        case 90:101
        {
            return "A";
        }
        case 80:90
        {
            return "B";
        }
        case 0:80 when score >= 60
        {
            return "C";
        }
        default
        {
            return "F";
        }
    }
}

println(grade(95));
println(grade(85));
println(grade(65));
println(grade(50));
```
<!-- syntran-expect
A
B
C
F
-->
<!-- syntran-end -->

A range is half-open, like every other `:` range in syntran (e.g. `[0: 5]`): `case lo:hi` matches `lo <= subj < hi`, both bounds are required, and `hi` is only evaluated once `subj < lo` is known to be false.  Ranges work on numeric and `str` subjects (compared lexicographically), but not `bool`, `enum`, or array ones, since there's no ordering between their values for `<` to use.

A `when` guard is checked only once one of the arm's values or ranges has already matched the subject, and only once per arm; if the guard is false, matching continues with the *next* `case` arm (not `default`), so a later arm can still catch what a guarded earlier one rejected.  A guard covers the whole comma-separated value list it follows, and must be spelled `when` -- `case v if cond { ... }` already means something else: `v` as the case value and the if-statement as the arm's body.

The value list can be left out entirely when there is a guard.  A guard-only arm, `case when cond { ... }`, matches any subject for which `cond` is true, which makes it a conditional catch-all -- something `default` can't be, since `default` is unconditional.  Arms are still tried in source order, so a guard-only arm shadows every later arm whenever its guard holds, and a false guard falls through to the *next* arm, not to `default`:

<!-- syntran-begin mode=repl group=switch-guard -->
```rust
fn describe(n: i32, verbose: bool): str
{
    switch n
    {
        case 0
        {
            return "zero";
        }
        case when n < 0
        {
            return "negative";
        }
        case when verbose
        {
            return "positive (verbose)";
        }
        default
        {
            return "positive";
        }
    }
}

println(describe(0, true));
println(describe(-3, false));
println(describe(3, true));
println(describe(3, false));
```
<!-- syntran-expect
zero
negative
positive (verbose)
positive
-->
<!-- syntran-end -->

A `case` with neither values nor a guard is still an error.

`switch`, `case`, `default`, and `when` are reserved words, so they can no longer be used as identifiers (variable, function, or field names).

## Arrays

Recall the syntax for a for-loop:
<!-- syntran-begin mode=repl group=arr-for -->
```rust
for i in [0: 5]
    println(i);
```
<!-- syntran-expect
0
1
2
3
4
-->
<!-- syntran-end -->

The expression `[0: 5]` is one of several array forms, which can also be assigned to variables:
<!-- syntran-begin mode=repl group=arr-v0 -->
```rust
let v0 = [0: 5];
// [0, 1, 2, 3, 4]
```
<!-- syntran-expect
[0, 1, 2, 3, 4]
-->
<!-- syntran-end -->

Array sizes do not need to be literals or constants.  Arrays are allocated dynamically at runtime.

Besides ranges of consecutive integers, there are other array forms.

To initialize an array to a range with a step:
<!-- syntran-begin mode=repl group=arr-v1 -->
```rust
let v1 = [10: -2: 0];
// [10, 8, 6, 4, 2]
```
<!-- syntran-end -->

To refer to an element of an array, place the index in square brackets:
<!-- syntran-begin mode=repl group=arr-v1 -->
```rust
v1[0];
// 10

v1[2];
// 6
```
<!-- syntran-expect
[10, 8, 6, 4, 2]
10
6
-->
<!-- syntran-end -->

To initialize an array to all zeros, or any other uniform scalar, use [Rust syntax](https://doc.rust-lang.org/std/primitive.array.html).  The size goes after the semicolon `;` inside the brackets:
<!-- syntran-begin mode=repl group=arr-v2 -->
```rust
let scalar = 0;
let v2 = [scalar; 5];
// [0, 0, 0, 0, 0]
```
<!-- syntran-expect
0
[0, 0, 0, 0, 0]
-->
<!-- syntran-end -->

To initialize an array with an explicit list of comma-separated values:
<!-- syntran-begin mode=repl group=arr-v3 -->
```rust
let v3 = [-5, 3+1, 1, 10, 7/2];
// [-5, 4, 1, 10, 3]
```
<!-- syntran-expect
[-5, 4, 1, 10, 3]
-->
<!-- syntran-end -->

To concatenate rank-1 arrays, separate them by commas within an outer set of
brackets:
<!-- syntran-begin mode=repl group=arr-v4 -->
```rust
let v4 = [[0: 3], [10], [20: 22]];
// [0, 1, 2, 10, 20, 21]
```
<!-- syntran-expect
[0, 1, 2, 10, 20, 21]
-->
<!-- syntran-end -->
Multi-rank arrays cannot be concatenated in a single statement.  Build them up
over several statements with slices or for loops.  If you want to concatenate
both scalars and vectors, you have to form the scalars into vectors of size 1,
like `[10]` above.

### Rank-2 and higher arrays

Syntran has a more compact syntax for multi-rank arrays than Rust, which requires nested rank-1 arrays of rank-1 arrays.  As above, the sizes go after the semicolon `;`.  To initialize a rank-2 array with size 3 by 4 to all zeros:
<!-- syntran-begin mode=repl group=arr-matrix -->
```rust
let matrix = [0; 3, 4];
// [
// 0, 0, 0,
// 0, 0, 0,
// 0, 0, 0,
// 0, 0, 0
// ]
```
<!-- syntran-expect
[
0, 0, 0,
0, 0, 0,
0, 0, 0,
0, 0, 0
]
-->
<!-- syntran-end -->

Note that arrays are stored in [column-major order](https://en.wikipedia.org/wiki/Row-_and_column-major_order) as in Fortran, so they appear transposed when printing in the default format.

To initialize a rank-3 array with size rows by columns by sheets:
<!-- syntran-begin mode=repl group=arr-rank3 -->
```rust
let rows = 5;
let cols = 3;
let shts = 4;
let array = [0; rows, cols, shts];
// [
// 0, 0, 0, 0, 0,
// 0, 0, 0, 0, 0,
// 0, 0, 0, 0, 0,
//
// 0, 0, 0, 0, 0,
// 0, 0, 0, 0, 0,
// 0, 0, 0, 0, 0,
//
// 0, 0, 0, 0, 0,
// 0, 0, 0, 0, 0,
// 0, 0, 0, 0, 0,
//
// 0, 0, 0, 0, 0,
// 0, 0, 0, 0, 0,
// 0, 0, 0, 0, 0
// ]
```
<!-- syntran-end -->

Indices for multi-rank arrays are separated by commas:
<!-- syntran-begin mode=repl group=arr-rank3 -->
```rust
array[3,2,1];
// 0
```
<!-- syntran-expect
5
3
4
[
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0,
0, 0, 0, 0, 0
]
0
-->
<!-- syntran-end -->

To initialize a multi-rank array with an explicit list of values, separate the values with commas and then provide the size after a semicolon:
<!-- syntran-begin mode=repl group=arr-rank2explicit -->
```rust
let a = [1, 2, 3, 4, 5, 6;  2, 3];
// [
// 1, 2,
// 3, 4,
// 5, 6
// ]

a[1,2];
// 6
```
<!-- syntran-expect
[
1, 2,
3, 4,
5, 6
]
6
-->
<!-- syntran-end -->

Many languages refer to these arrays as *multidimensional* arrays.  This can be
ambiguous, as a vector like `let v = [9, 16, 25]` is three-dimensional in at
least some sense, but only rank-1.  We will call these *multi-rank* arrays.

### Array slicing and indexing

Indexing an array with a range subscript, as opposed to a scalar subscript,
produces yet another array:
<!-- syntran-begin mode=repl group=array-slice -->
```rust
let v0 = [0: 5];
// [0, 1, 2, 3, 4]
v0[1: 4];
// [1, 2, 3]

let v1 = [0: 2: 10];
// [0, 2, 4, 6, 8];
v1[1: 4];
// [2, 4, 6]
```
<!-- syntran-end -->

As with other expressions, the range bounds are inclusive of the lower bound and
exclusive of the upper bound.

Subscripting with just a colon `:` and no bounds returns the whole array along
that dimension:
<!-- syntran-begin mode=repl group=array-slice -->
```rust
v1[:];
// [0, 2, 4, 6, 8];
```
<!-- syntran-end -->

For rank-1 arrays, boundless whole-array slicing is not useful and less
performant than omitting the subscript `[]` expression altogether:
<!-- syntran-begin mode=repl group=array-slice -->
```rust
v1;
// [0, 2, 4, 6, 8];
```
<!-- syntran-end -->

You can also slice with a step in the form `lower_bound: step: upper_bound`:
<!-- syntran-begin mode=repl group=array-slice -->
```rust
v1[0: 2: 5];
// [0, 4, 8];
```
<!-- syntran-end -->
Using negative steps, you can reverse a vector:
<!-- syntran-begin mode=repl group=array-slice -->
```rust
v1[size(v1,0)-1: -1: -1];
// [8, 6, 4, 2, 0]
```
<!-- syntran-end -->

Either bound of a range may be omitted.  With a single colon, an omitted lower
bound defaults to `0` and an omitted upper bound defaults to the size of the
array:
<!-- syntran-begin mode=repl group=array-slice -->
```rust
v1[2:];
// [4, 6, 8]
v1[:3];
// [0, 2, 4]
```
<!-- syntran-end -->

With a step, the default for an omitted bound depends on the **sign of the
step**:

| Omitted bound | Step > 0 | Step < 0   |
|---------------|----------|------------|
| `lower`       | `0`      | `size - 1` |
| `upper`       | `size`   | `-1`       |

<!-- syntran-begin mode=repl group=array-slice -->
```rust
v1[:-1:];
// [8, 6, 4, 2, 0]
v1[3:-1:];
// [6, 4, 2, 0]
```
<!-- syntran-end -->

Note that the step comes **second**, between the two colons, unlike Python's
`lower:upper:step`.  The step cannot be omitted when there are two colons, so
`v1[1::4]` is a parse error.  Negative indices counting from the end of an
array, like Python's `v1[-1]`, are deliberately not supported.

Arbitrary elements of an array with non-uniform steps can be extracted by using
another rank-1 array (i.e. vector) as a subscript:
<!-- syntran-begin mode=repl group=array-slice -->
```rust
v1[[0, 1, 3]];
// [0, 2, 6]
```
<!-- syntran-end -->
The double brackets might look strange.  Here, the outer brackets denote a
subscript or index of `v1`, while the inner brackets denote an array literal. If
you wrote `v1[0, 1, 3]`, that would work on a rank-3 array, but it would throw a
parser error for a rank-1 array `v1`. This might be more clear if we have a
helper index array variable with the same effect as the last example:
<!-- syntran-begin mode=repl group=array-slice -->
```rust
let indices = [0, 1, 3];
v1[indices];
/// [0, 2, 6]
```
<!-- syntran-expect
[0, 1, 2, 3, 4]
[1, 2, 3]
[0, 2, 4, 6, 8]
[2, 4, 6]
[0, 2, 4, 6, 8]
[0, 2, 4, 6, 8]
[0, 4, 8]
[8, 6, 4, 2, 0]
[4, 6, 8]
[0, 2, 4]
[8, 6, 4, 2, 0]
[6, 4, 2, 0]
[0, 2, 6]
[0, 1, 3]
[0, 2, 6]
-->
<!-- syntran-end -->
As in Fortran, only rank-1 arrays can be used as an index array.  Of course,
they can index into an array of any rank, as shown in the [multi-rank
subsection](#multi-rank-array-slicing) below.

#### LHS and RHS slicing

Arrays can be sliced whether they are on the left-hand side (LHS) or the
right-hand side (RHS) of an assignment operator.  The examples above show RHS
slicing.

Assigning to an LHS slice changes only the sliced part of the array:
<!-- syntran-begin mode=repl group=array-lhs-rhs-1 -->
```rust
let v2 = [0: 5];
// [0, 1, 2, 3, 4]
v2[1: 4] = 7;
// [7, 7, 7]
v2;
// [0, 7, 7, 7, 4]
```
<!-- syntran-expect
[0, 1, 2, 3, 4]
[7, 7, 7]
[0, 7, 7, 7, 4]
-->
<!-- syntran-end -->
The value returned by the entire assignment expression above is just the
assigned slice `[7, 7, 7]`, not the whole `v2` array and not the scalar `7`.
This distinction is important when such an assignment expression is the
return value of a function (note that a subscripted assignment must be
parenthesized to appear directly after `return`, e.g. `return (v[1: 4] = 7);`),
or if an assignment is nested on the RHS of another assignment:
<!-- syntran-begin mode=repl group=array-lhs-rhs-2 -->
```rust
let v3 = [0: 5];
let v4 = v3[1: 4] = 7;
// [7, 7, 7]
v4;
// [7, 7, 7]
v3;
// [0, 7, 7, 7, 4]
```
<!-- syntran-expect
[0, 1, 2, 3, 4]
[7, 7, 7]
[7, 7, 7]
[0, 7, 7, 7, 4]
-->
<!-- syntran-end -->
Note that `v4` is the slice `[7, 7, 7]`, not the whole `v3` array (`v3` is
still updated in place, as shown above).  Nested subscripted assignments such
as this are [illegal in python](https://stackoverflow.com/a/60909096/4347028).

This behaviour is consistent with non-nested assignment: a subscripted
assignment expression evaluates to the same thing that the same subscript
would return on the RHS, whether that's a slice or, as shown below, a scalar:
<!-- syntran-begin mode=repl group=array-lhs-rhs-3 -->
```rust
let v5 = [0: 5];
let v6 = v5[1: 4];
// [1, 2, 3]
v6;
// [1, 2, 3]
v5[2] = 9;
// 9
```
<!-- syntran-expect
[0, 1, 2, 3, 4]
[1, 2, 3]
[1, 2, 3]
9
-->
<!-- syntran-end -->

#### Multi-rank array slicing

Rank-2 and higher arrays can also be sliced.  In general, this returns an array
of a different rank.  For example, slicing an array with 1 slice subscript `:`
and the rest scalar subscripts will return a rank-1 array.  Slicing an array
with 2 slice subscripts and the rest scalars will return a rank-2 array.

<!-- syntran-begin mode=repl group=array-multirank-slice -->
```rust
let matrix = [
     0,  1,  2,  // values
     3,  4,  5,
     6,  7,  8,
     9, 10, 11 ;
    3, 4         // size
];

let x_slice = matrix[:,0];
println("x_slice = ", x_slice);
// x_slice = [0, 1, 2]

let y_slice = matrix[1,:];
println("y_slice = ", y_slice);
// y_slice = [1, 4, 7, 10]

let mat_slice = matrix[0: 2, 1: 4];
println("mat_slice = ", mat_slice);
// mat_slice = [
// 3, 4,
// 6, 7,
// 9, 10
// ]
```
<!-- syntran-end -->

For every dimension of the array, you can mix and match scalar subscripts,
whole-array slices, range-based slices, stepped slices, or index-array slices:
<!-- syntran-begin mode=repl group=array-multirank-slice -->
```rust
matrix[:, [0, 1, 3]];  // all cols, rows 0, 1, and 3
// [
// 0, 1, 2,
// 3, 4, 5,
// 9, 10, 11
// ]

matrix[1, [0, 2, 3]];  // col 1, rows 0, 2, and 3
// [1, 7, 10]
```
<!-- syntran-expect
[
0, 1, 2,
3, 4, 5,
6, 7, 8,
9, 10, 11
]
[0, 1, 2]
x_slice = [0, 1, 2]
[1, 4, 7, 10]
y_slice = [1, 4, 7, 10]
[
3, 4,
6, 7,
9, 10
]
mat_slice = [
3, 4,
6, 7,
9, 10
]
[
0, 1, 2,
3, 4, 5,
9, 10, 11
]
[1, 7, 10]
-->
<!-- syntran-end -->

## Functions

This section is about user-defined functions.  [See this page](doc/intrinsics.md) for a list of intrinsic syntran functions.

Use the `fn` keyword to declare a function, as in Rust.  Unlike Rust, use a colon `:` before the return type instead of `->`:

<!-- syntran-begin mode=file group=fn-add -->
```rust
fn add(a1: i32, a2: i32): i32
{
    return a1 + a2;
}
```
<!-- syntran-end -->

The function defined above could be used like this:

<!-- syntran-begin mode=file group=fn-add -->
```rust
let a = 3;
let b = 4;
let c = add(a + 1, b + 2);
// 10
```
<!-- syntran-end -->

Functions can be called before they are defined, so recursive functions are
possible, whether a function calls itself directly or two functions call each
other (mutual recursion):

<!-- syntran-begin mode=file group=fn-recursive -->
```rust
fn factorial(n: i32): i32
{
    if n <= 1
        return 1;
    return n * factorial(n - 1);
}

println(factorial(6));

fn is_even(n: i32): bool
{
    if n == 0
        return true;
    return is_odd(n - 1);  // is_odd is defined below, after is_even
}

fn is_odd(n: i32): bool
{
    if n == 0
        return false;
    return is_even(n - 1);
}

println(is_even(10));
println(is_odd(10));
```
<!-- syntran-expect
720
true
false
-->
<!-- syntran-end -->

Here's a function that performs matrix-vector multiplication:
<!-- syntran-begin mode=file group=fn-mulmatvec -->
```rust
fn mul_mat_vec(mat: [f64; :,:], vec: [f64; :]): [f64; :]
{
    // Matrix-vector multiplication.  Return mat * vec
    let ans =  [0.0; size(mat,0)];
    for     j in [0: size(mat,1)]
        for i in [0: size(mat,0)]
            ans[i] += mat[i,j] * vec[j];
    return ans;
}
```
<!-- syntran-end -->
Checking the inner dimensions is left as an exercise for the reader.

Note that array rank is specified in function signatures with comma-separated colons.  For example, `vec` is a rank-1 array `[f64; :]` and `mat` is a rank-2 array `[f64; :,:]`.  Arrays of any size can be passed to functions, but ranks and types must match.  The use of a colon as a wildcard like this is [borrowed from Fortran](https://www.intel.com/content/www/us/en/develop/documentation/fortran-compiler-oneapi-dev-guide-and-reference/top/language-reference/specification-statements/type-declarations/declarations-for-arrays/assumed-shape-specifications.html).

Here's a function that performs [matrix multiplication](https://en.wikipedia.org/wiki/Matrix_multiplication) on two matrices `a` and `b`:

<!-- syntran-begin mode=file group=fn-matmul -->
```rust
fn mul_mat(a: [f64; :,:], b: [f64; :,:]): [f64; :,:]
{
    if size(a,1) != size(b,0)
    {
        println("Error in mul_mat: inner dimensions do not agree!");
        exit(-1);
    }
    let c = [0.0; size(a,0), size(b,1)];
    for         k in [0: size(b,1)]
        for     j in [0: size(a,1)]
            for i in [0: size(a,0)]
                c[i,k] += a[i,j] * b[j,k];
    return c;
}
```
<!-- syntran-end -->

Then we can define [rotation matrices](https://en.wikipedia.org/wiki/Rotation_matrix) for 90 degree rotations about the _x_ and _y_ axes:

<!-- syntran-begin mode=file group=fn-matmul -->
```rust
let rotx =
    [
        1.0,  0.0,  0.0,
        0.0,  0.0,  1.0,
        0.0, -1.0,  0.0 ;
        3, 3
    ];

let roty =
    [
        0.0,  0.0, -1.0,
        0.0,  1.0,  0.0,
        1.0,  0.0,  0.0 ;
        3, 3
    ];
```
<!-- syntran-end -->

Rotations can be composed by multiplying matrices, so we can apply a 180 degree _x_ rotation followed by a 180 degree _y_ rotation like this:

<!-- syntran-begin mode=file group=fn-matmul -->
```rust
println(mul_mat(mul_mat(mul_mat(rotx, rotx), roty), roty));
// [
// -1.000000000000000E+00, 0.000000000000000E+00, 0.000000000000000E+00,
// 0.000000000000000E+00, -1.000000000000000E+00, 0.000000000000000E+00,
// 0.000000000000000E+00, 0.000000000000000E+00, 1.000000000000000E+00
// ]
```
<!-- syntran-expect
[
-1.000000000000000E+00, 0.000000000000000E+00, 0.000000000000000E+00,
0.000000000000000E+00, -1.000000000000000E+00, 0.000000000000000E+00,
0.000000000000000E+00, 0.000000000000000E+00, 1.000000000000000E+00
]
-->
<!-- syntran-end -->

As expected, this is the same as a 180 degree _z_ rotation, i.e. the _x_ and _y_ components are negated while the _z_ component is unchanged.

### Passing by value or by reference

Syntran is pass-by-value by default, regardless of type.  Primitive scalars,
arrays, and structs are all copied and passed by value.  Modifying a parameter
within a function has no effect on the corresponding argument in the caller.
Copying values incurs an overhead for large arrays and structs.

To modify an argument as an extra function output, or to avoid the overhead of
copying a large amount of data for an array or large struct, pass by reference
instead.

Denote the reference with an ampersand `&`, both in the function declaration and
in the function call.  For example:
<!-- syntran-begin mode=file group=fn-ref -->
```rust
fn add_one(var_ref: &i32)
{
    var_ref += 1;
    return;
}

let x = 42;
println("x = ", x);
// x = 42

add_one(&x);
println("x = ", x);
// x = 43
```
<!-- syntran-expect
x = 42
x = 43
-->
<!-- syntran-end -->

If you make a reference `&` in the declaration but not the caller, or
vice-versa, the parser will throw an error.

Only variable identifiers can be used as a reference.  Literals cannot be
referenced, and array elements and struct members cannot currently be
referenced.

A variable can't be passed by a mutable `&` reference and by another reference
in the same call, so `f(&x, &x)` is an error (E116).  This includes the receiver
of a method call.  Copy the variable first if you need both: `let y = x; f(&x, y);`

### Function pointers (callbacks)

A function's name, used without a trailing `(...)`, evaluates to a **function
pointer** value.  Its type is written `fn(paramtypes): rettype`, mirroring the
`fn` declaration syntax itself.  Function pointers can be passed as arguments,
stored in variables, and called just like any other value:

<!-- syntran-begin mode=file group=fn-ptr -->
```rust
fn dbl(n: i32): i32
{
    return 2 * n;
}

fn apply(f: fn(i32): i32, x: i32): i32
{
    return f(x);
}

println(apply(dbl, 21));
// 42

let g = dbl;
println(g(10));
// 20
```
<!-- syntran-expect
42
20
-->
<!-- syntran-end -->

Omit the `: rettype` suffix for a `void`-returning function pointer, same as
for an ordinary `fn` declaration with no return type:

<!-- syntran-begin mode=file group=fn-ptr-void -->
```rust
fn hello()
{
    println("hi");
}

fn call_it(f: fn())
{
    f();
}

call_it(hello);
// hi
```
<!-- syntran-expect
hi
-->
<!-- syntran-end -->

A function pointer's signature is checked like any other argument type: the
number and types of parameters, and the return type, must match exactly
(no implicit numeric casting, same as elsewhere in syntran).

A callback may take a struct argument and/or return a struct, just like any
other function:

<!-- syntran-begin mode=file group=fn-ptr-struct -->
```rust
struct Point
{
    x: i32,
    y: i32
}

fn area(p: Point): i32
{
    return p.x * p.y;
}

fn make_point(n: i32): Point
{
    return Point{x = n, y = n};
}

fn apply_area(f: fn(Point): i32, p: Point): i32
{
    return f(p);
}

fn apply_make(f: fn(i32): Point, n: i32): Point
{
    return f(n);
}

println(apply_area(area, Point{x = 3, y = 4}));
// 12

let p = apply_make(make_point, 5);
println(p.x);
// 5
```
<!-- syntran-expect
12
5
-->
<!-- syntran-end -->

A function pointer's type can also appear as a return type, so a function can
return a function pointer.  Bind the result to a variable before calling it --
the callee in an indirect call must be a plain variable name (see the
limitations below), so `get_dbl()(21)` is a syntax error:

<!-- syntran-begin mode=file group=fn-ptr-return -->
```rust
fn dbl(n: i32): i32
{
    return 2 * n;
}

fn get_dbl(): fn(i32): i32
{
    return dbl;
}

let f = get_dbl();
println(f(21));
// 42
```
<!-- syntran-expect
42
-->
<!-- syntran-end -->

A struct member can also be a fn pointer -- useful for e.g. passing a
function whose root is being found (and its derivative) into a solver.
Calling a fn-typed member directly (`args.f(x)`) works just like calling a
plain fn-pointer variable.  Inside a struct's own methods, a bare `f(x)` calls
the member on the implicit self:

<!-- syntran-begin mode=file group=fn-ptr-struct-member -->
```rust
struct SolverArgs
{
    f: fn(f64): f64,
    fprime: fn(f64): f64
}

fn square_minus_two(x: f64): f64
{
    return x * x - 2.0;
}

fn dsquare_minus_two(x: f64): f64
{
    return 2.0 * x;
}

fn newton_step(args: SolverArgs, x: f64): f64
{
    return x - args.f(x) / args.fprime(x);
}

let args = SolverArgs{f = square_minus_two, fprime = dsquare_minus_two};
println(newton_step(args, 1.0));
// 1.500000000000000E+00

// The same step as a method: `f` and `fprime` are called on the implicit self
struct Solver
{
    f: fn(f64): f64,
    fprime: fn(f64): f64,

    fn step(x: f64): f64
    {
        return x - f(x) / fprime(x);
    }
}

let solver = Solver{f = square_minus_two, fprime = dsquare_minus_two};
println(solver.step(1.0));
// 1.500000000000000E+00
```
<!-- syntran-expect
    1.500000000000000E+00
    1.500000000000000E+00
-->
<!-- syntran-end -->

Limitations of the current implementation:
- Only user-defined functions can be pointed to.  Intrinsic functions
  (`abs`, `size`, `println`, ...) and struct methods cannot.
- A function with any `&`-reference parameter cannot be pointed to, since a
  function-pointer signature has no way to express reference-ness.
- Function-pointer parameters are always passed by value.
- The callee in an indirect call (`f(...)`) must be a plain variable name, a
  dot-chain ending in a fn-typed struct member (`s.f(...)`, `o.i.f(...)`), or
  (inside a method) a bare fn-typed member of the same struct,
  not a more general expression like `arr[i](...)` or `get_dbl()(...)`.  Bind
  such a fn-pointer value to a plain variable first, then call through that.
- There are no closures or anonymous (lambda) functions; only a named,
  already-declared `fn` can be pointed to.
- Fn pointers cannot be stored in an array (`E89`).

### Method-call syntax

Any function can be called with dot syntax on its first argument:  `x.f(a, b)`
is the same as `f(x, a, b)`.  This works for your own functions, for intrinsics,
and for `std` functions, which don't need a `std::` prefix or a `use` in this
form.  It saves nesting parentheses, since a chain of calls reads left to
right:
<!-- syntran-begin mode=file group=method-sugar -->
```rust
fn double(x: i32): i32
{
    return x * 2;
}

fn add(x: i32, y: i32): i32
{
    return x + y;
}

let v = [3, 1, 2];

println(v.size());
println(v.sum());

// Same as str(add(double(5), 1))
println((5).double().add(1).str());

// The receiver can also be a literal or a parenthesized expression
println([1, 2, 3, 4].reshape([2, 2]).shape());
println("hello".len());
println((v + v).sum());
```
<!-- syntran-expect
3
6
11
[2, 2]
5
12
-->
<!-- syntran-end -->

A function whose first parameter is a mutable `&` reference borrows the
receiver, so the receiver has to be a variable, and it doesn't need an `&` at
the call site:
<!-- syntran-begin mode=file group=method-sugar-ref -->
```rust
fn bump(x: &i32)
{
    x += 1;
}

let n = 1;
n.bump();
n.bump();
println(n);
// 3
```
<!-- syntran-expect
3
-->
<!-- syntran-end -->

Some details:
- A struct's [methods](#methods) and members come first, so a free function of
  the same name as a method is only reachable as `f(x)`.
- A bare name is looked up as a function, so a variable or a fn pointer named
  `f` is not called by `x.f()`.  A function from a module that was imported
  without `::*` is not found either:  call it as `mod::f(x)`.
- The receiver counts as the first argument in diagnostics, e.g. `E33` for the
  wrong number of arguments.
- A numeric literal can't be a receiver without parentheses, since `5.double()`
  lexes as a malformed float.  Write `(5).double()`.
- An enum variant (`E.b.f()`) or a struct literal (`P{a = 1}.f()`) can't be a
  receiver yet.  Assign it to a variable first.
- The result of a call can't be assigned to, e.g. `v.size() = 3` is an error.

## Strings, printing, and file output

<!-- TODO: file input -->

The ASCII string type `str` uses `"`quotes`"` to assign literals:

<!-- syntran-begin mode=repl group=str-0 -->
```rust
let string0 = "hello world";
// hello world
```
<!-- syntran-expect
hello world
-->
<!-- syntran-end -->

To include an escaped quote literal, double it:

<!-- syntran-begin mode=repl group=str-1 -->
```rust
let string1 = "syntran is a ""programming language""";
// syntran is a "programming language"
```
<!-- syntran-expect
syntran is a "programming language"
-->
<!-- syntran-end -->

Alternatively, use a **raw string literal** (Rust-style) when a string contains
many quotes.  A raw string begins with `r` followed by zero or more `#` characters
and a `"`, and ends with a `"` followed by the same number of `#` characters.
Content is taken verbatim — no escape processing:

<!-- syntran-begin mode=repl group=str-1r -->
```rust
let string1r = r#"syntran is a "programming language""#;
// syntran is a "programming language"
```
<!-- syntran-expect
syntran is a "programming language"
-->
<!-- syntran-end -->

Choose a hash count that does not appear in the string content:

<!-- syntran-begin mode=repl group=str-json -->
```rust
let json = r##"{"key": "#value"}"##;
// {"key": "#value"}
```
<!-- syntran-expect
{"key": "#value"}
-->
<!-- syntran-end -->

The zero-hash form `r"..."` is also valid and ends at the first `"`:

<!-- syntran-begin mode=repl group=str-raw0 -->
```rust
let raw0 = r"no hashes needed here";
// no hashes needed here
```
<!-- syntran-expect
no hashes needed here
-->
<!-- syntran-end -->

Raw strings may span multiple lines; the newline characters become part of the
value:

<!-- syntran-begin mode=repl group=str-multi -->
```rust
let multi = r#"line one
line two"#;
```
<!-- syntran-expect
line one
line two
-->
<!-- syntran-end -->

Strings are concatenated with the `+` operator:

<!-- syntran-begin mode=repl group=str-concat -->
```rust
let string2 = "hello " + ("planet " + "earth");
// hello planet earth
```
<!-- syntran-expect
hello planet earth
-->
<!-- syntran-end -->

`+` also concatenates elementwise on `str` arrays, in any combination of array and scalar operands:

<!-- syntran-begin mode=repl group=str-array-concat -->
```rust
let names = ["Alice", "Bob"] + "!";
// [Alice!, Bob!]
```
<!-- syntran-expect
[Alice!, Bob!]
-->
<!-- syntran-end -->

There is no separate character type, only strings of length 1.  Characters of a string are indexed in the same way as arrays:

<!-- syntran-begin mode=repl group=str-index -->
```rust
let string3 = "hello";
string3[0];
// h
string3[1];
// e
string3[2];
// l
```
<!-- syntran-expect
hello
h
e
l
-->
<!-- syntran-end -->

To slice a substring, use a range, as with an array slice:
<!-- syntran-begin mode=repl group=str-slice -->
```rust
let string4 = "01234567";
string4[2:5];
// 234
string4[3:6];
// 345
```
<!-- syntran-expect
01234567
234
345
-->
<!-- syntran-end -->

As with arrays, either bound of a string slice may be omitted:
<!-- syntran-begin mode=repl group=str-slice-omit -->
```rust
let string5 = "hello";
string5[3:];
// lo
string5[:3];
// hel
```
<!-- syntran-expect
hello
lo
hel
-->
<!-- syntran-end -->

Like an array, a string can also be subscripted by an index array, which picks
out arbitrary characters in any order:
<!-- syntran-begin mode=repl group=str-index-array -->
```rust
let string6 = "01234567";
string6[[0, 3, 5]];
// 035
string6[[7, 0]];
// 70
```
<!-- syntran-expect
01234567
035
70
-->
<!-- syntran-end -->

An index array can be assigned to as well.  The right-hand side needs exactly
one character per index:
<!-- syntran-begin mode=repl group=str-index-array-assign -->
```rust
let string7 = "abcd";
string7[[0, 2]] = "xy";
string7;
// xbyd
```
<!-- syntran-expect
abcd
xy
xbyd
-->
<!-- syntran-end -->

A `str` array takes one optional extra subscript, which indexes the characters
of each element.  It goes *last*, after the array subscripts:
<!-- syntran-begin mode=repl group=str-array-char-sub -->
```rust
let v = ["hello", "world", "wassup"];
v[0, 1];
// e
v[1, 1:4];
// orl
v[:, 0];
// [h, w, w]
```
<!-- syntran-expect
[hello, world, wassup]
e
orl
[h, w, w]
-->
<!-- syntran-end -->

If you are used to Fortran's "innermost index first" convention, the
character subscript might look like it is on the wrong side.  But it
follows Fortran's own substring syntax, `v(i)(j:k)`, which also picks the
element first and then the characters.  Strings in an array can have
different lengths, so the characters are not a rectangular dimension of the
array anyway.

Strings support the comparison operators `==`, `!=`, `<`, `<=`, `>`, and `>=`.
Ordering is lexicographic (dictionary order) and length-aware:  two strings of
different lengths are never padded before comparing, so a string that is a
strict prefix of another always sorts before it.  All six comparisons also work
elementwise on string arrays:

<!-- syntran-begin mode=repl group=str-compare -->
```rust
"a" < "a ";
// true
"ab" < "abc";
// true
["a", "b"] < ["b", "b"];
// [true, false]
```
<!-- syntran-expect
true
true
[true, false]
-->
<!-- syntran-end -->

The intrinsic function [`str()`](doc/intrinsics.md#str) converts other types to `str` and concatenates them:

<!-- syntran-begin mode=repl group=str-str-fn -->
```rust
let string5 = "testing " + str(1, " ", 2, " ", 1.0, " ", false);
// testing 1 2     1.000000E+00 false
```
<!-- syntran-expect
testing 1 2     1.000000000000000E+00    false
-->
<!-- syntran-end -->

Integers and bools are stringified without padding, so separate them with `" "` if that's what you want.

Use [`println()`](doc/intrinsics.md#println) to print to stdout:

<!-- syntran-begin mode=repl group=str-println -->
```rust
println("hello world");
// hello world
```
<!-- syntran-expect
hello world
-->
<!-- syntran-end -->

Use [`open()`](doc/intrinsics.md#open), [`writeln()`](doc/intrinsics.md#writeln), and [`close()`](doc/intrinsics.md#close) to write to a file:

<!-- syntran-begin mode=file group=file-io -->
```rust
let file = open("test.txt", "w");
writeln(file, "hello world");
writeln(file, "here's a second line of text with a number ", 42);
close(file);

let fi = open("test.txt", "r");
println(readln(fi));
println(readln(fi));
close(fi);
```
<!-- syntran-expect
hello world
here's a second line of text with a number 42
-->
<!-- syntran-end -->

Use [`std::format()`](doc/intrinsics.md#format) to make a string from a literal format string.  Each `{}` is replaced with a value, and a `{:spec}` also sets the width, alignment, precision, or base of the value, like in Rust:

<!-- syntran-begin mode=file group=str-format -->
```rust
println(std::format("[{:5}] [{:<5}] [{:^5}] [{:05}]", 42, 42, 42, 42));
println(std::format("{:.3} {:e} {:08.2}", std::PI, 1234.5, -3.14159));
println(std::format("{:x} {:#b} {:o}", 255, 5, 64));
println(std::format("{:3}", [1, 2, 3, 4, 5, 6; 3, 2]));
```
<!-- syntran-expect
[   42] [42   ] [ 42  ] [00042]
3.142 1.234500e3 -0003.14
ff 0b101 100
  1   2   3
  4   5   6
-->
<!-- syntran-end -->

<!-- syntran-begin mode=file group=str-printf -->
```rust
std::printf("{} has {:3} items\n", "bag", 12);
```
<!-- syntran-expect
bag has  12 items
-->
<!-- syntran-end -->

[`std::printf()`](doc/intrinsics.md#printf) is `std::print(std::format(...))`, and [`std::writef()`](doc/intrinsics.md#writef) is `std::write(f, std::format(...))` for files.  They don't add a newline, but the format string can have one: `\n`, `\t`, `\r`, and `\\` are escapes for a newline, tab, carriage return, and backslash.  Only format strings decode escapes.  An ordinary string like `"a\nb"` keeps its backslash.

The format string is checked when the program is parsed.  An array is written as its elements without brackets or commas, which is useful for writing a whole array to a file with one call.

For debugging, [`std::debug()`](doc/intrinsics.md#debug) prints each value with the expression that it came from and its type, one per line:

<!-- syntran-begin mode=file group=std-debug -->
```rust
let x = 42;
let name = "Alice";
let v = [1, 2, 3];
std::debug(x, name, v[1: 3], x * 2);
```
<!-- syntran-expect
x: i32 = 42
name: str = "Alice"
v[1: 3]: [i32; :] = [2, 3]
x * 2: i32 = 84
-->
<!-- syntran-end -->

[`std::type_of()`](doc/intrinsics.md#type_of) and [`std::name_of()`](doc/intrinsics.md#name_of) give the type and the name of a variable as strings, e.g. `"[i32; :]"` and `"v"`.

Add a `b` to the mode of `open()` to read and write the raw bytes of values, instead of lines of text.  [`std::write()`](doc/intrinsics.md#write) is like `writeln()` without a newline, and [`std::read_i32()`](doc/intrinsics.md#read_i32) and its siblings read a value, or an array of `n` values, back:

<!-- syntran-begin mode=file group=file-binary -->
```rust
let fb = open("test.bin", "wb");
std::write(fb, 42, 1.5, [1, 2, 3]);
close(fb);

let fr = open("test.bin", "rb");
let n = std::read_i32(fr);
let x = std::read_f64(fr);
let v = std::read_i32(fr, 3);
close(fr);
println(std::format("{} {:.1} {}", n, x, v));
```
<!-- syntran-expect
42 1.5 1 2 3
-->
<!-- syntran-end -->

Only ASCII strings are supported because syntran indexes strings byte by byte.  Unicode strings cannot be indexed properly:

<!-- syntran-begin mode=skip reason="unicode indexing is explicitly documented as YMMV / mojibake" -->
```rust
let string6 = "🔥🥵💀";

string6;
// 🔥🥵💀 // YMMV

string6[0];
// mojibake
string6[1];
// mojibake
string6[2];
// mojibake
```
<!-- syntran-end -->

## Modules

A module is any `.syntran` file containing functions, structs, or module-level
variables.  Modules are the recommended way to share code across syntran files.

### Defining a module

Here's a simple math module saved as `mymath.syntran`:

<!-- syntran-begin mode=file group=mod-basic-src dir=mod-basic file=mymath.syntran -->
```rust
// mymath.syntran

fn add(a: i32, b: i32): i32
{
    return a + b;
}

fn mul(a: i32, b: i32): i32
{
    return a * b;
}
```
<!-- syntran-end -->

### Importing a module

There are three import styles.

**Qualified import** — functions are called with the module name as a prefix:

<!-- syntran-begin mode=file group=mod-basic-q dir=mod-basic -->
```rust
use mymath;

println(mymath::add(2, 3));  // 5
println(mymath::mul(4, 5));  // 20
```
<!-- syntran-expect
5
20
-->
<!-- syntran-end -->

**Unqualified (glob) import** — all exported names are brought into scope
directly:

<!-- syntran-begin mode=file group=mod-basic-glob dir=mod-basic -->
```rust
use mymath::*;

println(add(2, 3));  // 5
println(mul(4, 5));  // 20
```
<!-- syntran-expect
5
20
-->
<!-- syntran-end -->

**Aliased import** — import the module under a shorter name:

<!-- syntran-begin mode=file group=mod-basic-alias dir=mod-basic -->
```rust
use mymath as mm;

println(mm::add(2, 3));  // 5
println(mm::mul(4, 5));  // 20
```
<!-- syntran-expect
5
20
-->
<!-- syntran-end -->

### Path resolution

Module paths are resolved relative to the **current source file's directory**.

<!-- syntran-begin mode=skip reason="demonstrates several module path-resolution forms against files outside this excerpt" -->
```rust
use ./mymath;            // explicit current directory
use ../mymath;           // parent directory
use math/vectors;        // subdirectory — qualified as math::vectors::fn_name
use math/vectors as vec; // subdirectory with alias — qualified as vec::fn_name
use math/vectors::*;     // subdirectory with glob
```
<!-- syntran-end -->

### Module variables

A module may declare top-level variables with `let`.  These are shared across
all imports of that module and can be read or reassigned by the importer.

<!-- syntran-begin mode=file group=mod-counter-src dir=mod-counter file=counter.syntran -->
```rust
// counter.syntran

let count = 0;

fn increment(): i32
{
    count = count + 1;
    return count;
}

fn get_count(): i32
{
    return count;
}
```
<!-- syntran-end -->

<!-- syntran-begin mode=file group=mod-counter-main dir=mod-counter -->
```rust
// main program
use counter::*;

println(count);         // 0
println(increment());   // 1
println(count);         // 1
count = 10;
println(get_count());   // 10
```
<!-- syntran-expect
0
1
1
10
-->
<!-- syntran-end -->

### Exported structs

Structs defined in a module are exported along with functions:

<!-- syntran-begin mode=file group=mod-struct-src dir=mod-struct file=struct_mod.syntran -->
```rust
// struct_mod.syntran

struct Point
{
    x: i32,
    y: i32,
}

fn make_point(x: i32, y: i32): Point
{
    return Point{x = x, y = y};
}
```
<!-- syntran-end -->

<!-- syntran-begin mode=file group=mod-struct-main dir=mod-struct -->
```rust
use struct_mod::*;

let p = make_point(3, 4);
println(p.x);  // 3
println(p.y);  // 4
```
<!-- syntran-expect
3
4
-->
<!-- syntran-end -->

### Exported enums

Enums defined in a module are exported the same way, and can be accessed
either unqualified (via a glob import) or qualified with the module name:

<!-- syntran-begin mode=file group=mod-enum-src dir=mod-enum file=suit_mod.syntran -->
```rust
// suit_mod.syntran

enum Suit
{
    Hearts,
    Diamonds,
    Clubs,
    Spades,
}
```
<!-- syntran-end -->

<!-- syntran-begin mode=file group=mod-enum-glob dir=mod-enum -->
```rust
// unqualified (glob import)
use suit_mod::*;
println(Suit.Clubs);  // Suit.Clubs
```
<!-- syntran-expect
Suit.Clubs
-->
<!-- syntran-end -->

<!-- syntran-begin mode=file group=mod-enum-qualified dir=mod-enum -->
```rust
// qualified
use suit_mod;
println(suit_mod::Suit.Spades);  // suit_mod::Suit.Spades
```
<!-- syntran-expect
suit_mod::Suit.Spades
-->
<!-- syntran-end -->

### Valid module names

Module names follow the same rules as identifiers: they may contain letters,
digits, and underscores, but must not start with a digit.  Hyphens, spaces, and
language keywords are not allowed as module names or aliases.  The name `std` is
additionally reserved for the syntran standard library.  The only forms of
`use` that are allowed for it are `use std::*;` and `use std::name;`, which let you call the
functions of the standard library without the `std::` prefix, e.g. `reshape()`
instead of `std::reshape()`.  The glob form does so for every function, while
`use std::reshape;` does so only for that one function.  Beware that this
accepts the risk of a name clash with functions that are added to a future
version of syntran, which is smaller for the single-name form, so the prefix is
the stable choice.

<!-- syntran-begin mode=skip reason="illustrates module-naming-rule errors; the first `ok` import depends on a my_math module file not shown in this excerpt" -->
```rust
use my_math;      // ok
use my-math;      // Error: hyphens not allowed in module names
use fn;           // Error: `fn` is a keyword
use std;          // Error: `std` is reserved
```
<!-- syntran-end -->

---

For the older `#include` preprocessing directive (still supported but
superseded by modules), see [doc/include-files.md](doc/include-files.md).

## Structs

Structs, also known as user-defined types or derived types, can be used in
syntran.  The declaration or definition of a struct in syntran uses similar
syntax as rust:
<!-- syntran-begin mode=file group=structs -->
```rust
struct Point
{
    x: [i32; :],
    name: str,
}
```
<!-- syntran-end -->

Here, a `Point` contains an array of integer coordinates `x` and a name.  In
other languages, you may see introductory struct examples represent a point with
separate scalar `x` and `y` members.  However, this is an insane way to
represent vector data.  As syntran is an array-oriented language, we use an
array in this example.  This will generalize nicely from 2D to 3D or any
dimension.

Note that each member of the struct is delimited by a comma `,` in the struct
declaration. The trailing comma after the last member `name: str,` is optional.

Also note that there is no semicolon at the end of the struct declaration `}`.
This makes struct declaration consistent with the way that functions are
declared.

Next, we can instantiate or initialize a couple variables `pt0` and `pt1` of the
`Point` type:
<!-- syntran-begin mode=file group=structs -->
```rust
let pt0 = Point{x = [20, 10], name = "my-pt0"};
let pt1 = Point{x = [40, 50], name = "my-pt1"};
```
<!-- syntran-end -->

Unlike rust, members are assigned using an assignment operator `=`, not a colon
`:`.  Instantiating a struct, just like instantiating any other primitive type
variable such as `let x = 42;`, is a statement.  Hence, the instantiation
statement ends with a semicolon `;`.

When a struct is initialized, _all_ of its members must be initialized.  If you
want to have a struct with some default values that you don't want to explicitly
define every time, you can use a helper function to construct it.

Structs can be nested.  We can build upon the 1st order `Point` struct by
declaring a `Rect` struct, some of whose members are also structs:
<!-- syntran-begin mode=file group=structs -->
```rust
// declare
struct Rect
{
    bottom_left: Point,
    upper_right: Point,
    name: str
}

// instantiate
let rect0 = Rect{bottom_left = pt0, upper_right = pt1, name = "my-rect"};
```
<!-- syntran-end -->

Functions can take struct arguments and return struct values.  For example, here
is a function that computes the area of a rectangle:
<!-- syntran-begin mode=file group=structs -->
```rust
fn area(rect: Rect): i32
{
    let width =
        rect.upper_right.x[0] -
        rect.bottom_left.x[0];
    let height =
        rect.upper_right.x[1] -
        rect.bottom_left.x[1];

    // Taking the absolute value is left as an exercise for the reader
    return width * height;
}

println("area = ", area(rect0));
// area = 800
```
<!-- syntran-end -->

Here is a function that constructs and returns a `Rect`:
<!-- syntran-begin mode=file group=structs -->
```rust
fn get_unit_rect(): Rect
{
    return Rect
    {
        bottom_left = Point{x = [0, 0], name = "bl"},
        upper_right = Point{x = [1, 1], name = "ur"},
        name = "unit-rect",
    };
}
println("unit area = ", area(get_unit_rect()));
// unit area = 1
```
<!-- syntran-expect
area = 800
unit area = 1
-->
<!-- syntran-end -->

### Methods

Instead of writing a free function that takes a struct argument, you can
attach behavior directly to a struct by declaring a method.  Methods use the
same `fn` syntax as free functions, but they are declared *inside* the struct
body, after the data members.  There is no explicit `self` or receiver
parameter -- a method's body refers to the struct's own members directly by
name.  Methods are called using dot syntax on an instance, just like accessing
a member:
<!-- syntran-begin mode=file group=struct-methods -->
```rust
struct Counter
{
    n: i32,

    fn inc()
    {
        n += 1;
    }

    const fn get(): i32
    {
        return n;
    }
}

let c = Counter{n = 0};
c.inc();
c.inc();
println(c.get());
// 2
```
<!-- syntran-expect
2
-->
<!-- syntran-end -->
Note that instantiation still uses the members-only initializer syntax
`Counter{n = 0}` -- methods are not listed there, only data members.

A method that does not modify any of the struct's members, like `get` above,
is declared `const fn`.  A method that mutates a member, like `inc`, is
declared as a plain `fn`.  Just like free functions, a method with no return
value omits the `: type` return annotation, while a method that returns a
value declares one with `fn name(args): type`.

Methods can take arguments just like free functions, including by-reference
arguments marked with `&`:
<!-- syntran-begin mode=file group=struct-methods-args -->
```rust
struct Acc
{
    val: i32,

    fn add(x: i32)
    {
        val += x;
    }

    fn add_ref(x: &i32)
    {
        val += x;
        x   += 1;
    }

    const fn scaled(x: i32): i32
    {
        return val * x;
    }
}

let a = Acc{val = 0};
a.add(7);

let x = 3;
a.add_ref(&x);
// x is incremented inside the method, just like a normal by-ref argument
println(a.val, " ", x);
// 10 4

// Return values can be used in a larger expression
println(a.scaled(2));
// 20
```
<!-- syntran-expect
10 4
20
-->
<!-- syntran-end -->

There are a couple of restrictions on methods.  A mutating (non-`const`)
method cannot be called on a temporary struct returned directly from a
function call, e.g. `make_acc(5).add(1);`, since the mutation would have
nowhere to persist and be silently discarded.  Also, a method cannot share
its name with one of the struct's data members.

Structs can be nested arbitrarily.  You can make structs of arrays and arrays of
structs.  Array members of a struct can be sliced like any other array, on
either side of an assignment.  One noteable missing feature currently is that
arrays of structs cannot be sliced, only scalar subscripts are supported.

Here is a contrived example of a high-order struct, including arrays at various
levels:
<!-- syntran-begin mode=skip reason="current interpreter rejects a bare `_` identifier as a struct member name (E2); tracked as an interpreter bug, not a doc issue" -->
```rust
struct A{_:  i32 }
struct B{a: [A;:]}
struct C{b:  B   }
struct D{c: [C;:]}
struct E{d:  D   }

let a =  A{_ = 1337};
let b =  B{a = [a] };
let c =  C{b =  b  };
let d =  D{c = [c] };
let e = [E{d =  d  }];

e[0].d.c[0].b.a[0]._ -= 1295;
println(e[0].d.c[0].b.a[0]._);
// 42
```
<!-- syntran-end -->

### Recursive structs

A struct can contain itself, as long as it does so through an array member or an
optional member (see [Optional members](#optional-members) below).  Either one
can be empty, so it ends the recursion where a plain scalar member could not.
(A member such as `next: Node` would make the struct infinitely large, which is
an error.)  This is how to write a tree with an array:
<!-- syntran-begin mode=file group=recursive-structs -->
```rust
struct Tree
{
    val: i32,
    kids: [Tree; :],
}

fn total(t: Tree): i32
{
    let sum = t.val;
    for i in [0: size(t.kids, 0)]
    {
        sum += total(t.kids[i]);
    }
    return sum;
}
```
<!-- syntran-end -->

A leaf has no children.  There is no value to fill an array of `Tree` with
yet, so an empty array is written with the type name instead of a fill value, as
in `[Tree; 0]`.  The size after the semicolon can only be the literal `0` in
this form.  Other types work too, for example `[str; 0]` or `[f64; 0, 0]`:
<!-- syntran-begin mode=file group=recursive-structs -->
```rust
let leaf = Tree{val = 3, kids = [Tree; 0]};
let branch = Tree{val = 2, kids = [leaf, leaf]};
let root = Tree{val = 1, kids = [branch, leaf]};

println("total = ", total(root));
println(root.kids[0].kids[1].val);
```
<!-- syntran-expect
total = 12
3
-->
<!-- syntran-end -->

Structs can also be mutually recursive, such as a directory that contains files
and other directories, again as long as the recursion goes through arrays or
optionals.

#### Optional members

An array is a clumsy way to hold "zero or one" thing, as in a linked list.  For
that, put a `?` before the name of a struct to make it _optional_.  An optional
can hold either a struct or `null`, and you test for `null` with `==` or `!=`:
<!-- syntran-begin mode=file group=optional-structs -->
```rust
struct Node
{
    val: i32,
    next: ?Node,
}

fn list_sum(n: ?Node): i32
{
    if n == null
    {
        return 0;
    }
    return n.val + list_sum(n.next);
}

let tail = Node{val = 3, next = null};
let list = Node{val = 1, next = Node{val = 2, next = tail}};

println(list);
println("sum = ", list_sum(list));
println(tail.next == null);
```
<!-- syntran-expect
Node{val = 1, next = Node{val = 2, next = Node{val = 3, next = null}}}
sum = 6
true
-->
<!-- syntran-end -->

Only a struct can be optional: `?i32`, `?[Node; :]`, and arrays of optionals are
errors.  The literal `null` can't be assigned to a plain `Node`, but an optional can
be used anywhere a `Node` is expected, so a plain `Node` variable can still end up
holding `null`, e.g. after `cur = cur.next`.

Syntran does not check ahead of time that an optional isn't `null` before you use
its members, like Rust or Kotlin do.  Reading `tail.next.val` above is a runtime
error, similar to using an unallocated component in Fortran.  Check with `== null`
first.

Methods can change an optional member too.  A linked list can be wrapped in a
`List` struct whose `push()` adds a node to the front in constant time, so the
list reads in reverse order of the pushes:
<!-- syntran-begin mode=file group=optional-methods -->
```rust
struct Node
{
    val: i32,
    next: ?Node,
}

struct List
{
    head: ?Node,
    len: i32,

    fn push(v: i32)
    {
        head = Node{val = v, next = head};
        len += 1;
    }
}

let list = List{head = null, len = 0};
list.push(1);
list.push(2);
list.push(3);
println(list);
println("len = ", list.len);
```
<!-- syntran-expect
List{head = Node{val = 3, next = Node{val = 2, next = Node{val = 1, next = null}}}, len = 3}
len = 3
-->
<!-- syntran-end -->

Like all other values, structs are copied, so `let cur = list;` copies the whole
list.  Syntran avoids the copy when it can tell that the old value is
about to be overwritten anyway, so walking a list with `cur = cur.next`, testing
for `cur != null`, or building one with `list = Node{val = i, next = list}` does
not copy the rest of the list at every step.  The same goes for a member:
`head = Node{val = v, next = head}` above moves the old list into the new node, so
`push()` takes the same time no matter how long the list is.  Copies are still
made by `let cur = list;`, when a list is passed to a fn by value, and when a fn
returns one.  For a big tree, an array of nodes that refer to each other by index
scales better.

A list with a node per element is freed without recursion, so a million nodes are
fine.  But copying one, printing it, assigning over it, or dropping a fn's local
list still recurses once per node, which overflows an 8 MB stack at a few tens of
thousands of nodes.

## Enums

Enums declare a named type with a fixed set of integer-valued variants:
<!-- syntran-begin mode=file group=enums -->
```rust
enum Suit
{
    Hearts,
    Diamonds,
    Clubs,
    Spades,
}
```
<!-- syntran-end -->

Just like struct members, variants are delimited by a comma `,` and the
trailing comma after the last variant is optional.  There is no semicolon
after the closing `}`.

Variants are accessed with dot syntax on the enum's type name, not on an
instance:
<!-- syntran-begin mode=file group=enums -->
```rust
let s = Suit.Clubs;
```
<!-- syntran-end -->

By default, variants are assigned consecutive integer values starting at `0`
in declaration order (`Hearts` is `0`, `Diamonds` is `1`, etc.).  A variant can
pin an explicit value with `= <intlit>`; later variants without an explicit
value continue counting up from there:
<!-- syntran-begin mode=file group=enums -->
```rust
enum Card
{
    Two,        // 0
    Three,      // 1
    Jack = 10,  // 10
    Queen,      // 11
    King,       // 12
}
```
<!-- syntran-end -->

The explicit value may be negative, e.g. `Below = -1`, and auto-increment
continues from it normally:
<!-- syntran-begin mode=file group=enums -->
```rust
enum Temp
{
    Below = -1,  // -1
    Freezing,    //  0
    Above,       //  1
}
```
<!-- syntran-end -->

Each enum is a distinct type: two enums are never interchangeable, even if
they happen to declare the same variant names.  Comparing or passing a
mismatched enum type is a compile-time error, just like any other type
mismatch:
<!-- syntran-begin mode=file group=enums -->
```rust
enum Dir{North, South}
enum Signal{North, South}

let d = Dir.North;
// d == Signal.North;  // error: mismatched types
```
<!-- syntran-end -->

Enum values only support equality comparison, `==` and `!=`.  To use a
variant as an integer -- e.g. for ordering, arithmetic, or array indexing --
convert it explicitly with `i32()` or `i64()`:
<!-- syntran-begin mode=file group=enums -->
```rust
let a = [10, 20, 30, 40];
println(a[i32(Suit.Clubs)]);
// 30
```
<!-- syntran-end -->

The reverse cast, from an integer ordinal back to an enum variant, uses the
enum's type name as a call: `EnumName(ordinal)`.  It's an error if no variant
has that value -- at parse time (`E96`) for a constant literal argument, or
at runtime (`R32`) otherwise:
<!-- syntran-begin mode=file group=enums -->
```rust
println(Suit(2));
// Suit.Clubs

// Suit(99);  // error: no variant with value 99 in enum `Suit`
```
<!-- syntran-end -->

Printing an enum value shows its qualified name, `EnumType.Variant`:
<!-- syntran-begin mode=file group=enums -->
```rust
println(Suit.Diamonds);
// Suit.Diamonds
```
<!-- syntran-end -->

To get just the variant's name, without the enum's, use `std::variant_of()`:
<!-- syntran-begin mode=file group=enums -->
```rust
println(std::variant_of(Suit.Diamonds));
// Diamonds
```
<!-- syntran-end -->

Enums can be used anywhere a type is expected: as function parameters and
return types, and as struct members:
<!-- syntran-begin mode=file group=enums -->
```rust
struct Player
{
    name: str,
    suit: Suit,
}

fn describe(s: Suit): str
{
    return str(s);
}

let p = Player{name = "Alice", suit = Suit.Spades};
println(describe(p.suit));
// Suit.Spades
```
<!-- syntran-end -->

Arrays of enums work like arrays of any other type, including indexing,
assignment, `[value; n]` uniform arrays, and iterating a literal array with
`for`:
<!-- syntran-begin mode=file group=enums -->
```rust
let hand = [Suit.Hearts, Suit.Clubs, Suit.Spades];
hand[0] = Suit.Diamonds;
println(hand);
// [Suit.Diamonds, Suit.Clubs, Suit.Spades]
```
<!-- syntran-end -->

A bare enum type name acts as an array of all its variants, in declaration
order (aliases included), but only in the handful of places that consume it
directly -- there's no separate syntax to learn for the enum's variant count
or iteration, they fall out of the same array machinery as above:
<!-- syntran-begin mode=file group=enums -->
```rust
println(size(Suit));
// 4

for s in Suit
{
    println(s);
}
// Suit.Hearts
// Suit.Diamonds
// Suit.Clubs
// Suit.Spades
```
<!-- syntran-end -->

Note that `len()` is not overloaded for enums (or arrays in general) -- it's
reserved for `str`.  Use `size()` for a container's length, same as for any
other array.

Outside of `for`'s iterable and an argument to `size()`/`str()`/`std::print()`/
`println()`/`std::write()`/`writeln()`, a bare enum name is *not* a value: it can't be bound with
`let`/`const`, assigned, returned, passed to a user function, or stored in an
array or struct literal (`E99`).  Write out the variants explicitly wherever
an actual array value is needed:
<!-- syntran-begin mode=file group=enums -->
```rust
let all = [Suit.Hearts, Suit.Diamonds, Suit.Clubs, Suit.Spades];
                  // an ordinary [Suit; 4] array value: assignable, passable,
                  // indexable, iterable -- `let all = Suit;` is E99
```
<!-- syntran-expect
30
Suit.Clubs
Suit.Diamonds
Diamonds
Suit.Spades
[Suit.Diamonds, Suit.Clubs, Suit.Spades]
4
Suit.Hearts
Suit.Diamonds
Suit.Clubs
Suit.Spades
-->
<!-- syntran-end -->

A bare enum name can't be subscripted, either -- `Suit[0]` is a compile-time
error (`E97`), since it would disagree with the by-value reverse cast
`Suit(0)` whenever any variant has an explicit value.  Use `Suit(ordinal)` to
go from an integer ordinal to a variant.

A variable can never share a name with an enum or struct type -- both a bare
enum reference and a struct instantiator depend on resolving a bare name
against the type namespaces, so declaring either in either order is a
compile-time error (`E98`):
<!-- syntran-begin mode=file group=enum-name-clash -->
```rust
enum Suit{Hearts, Clubs}
let Suit = 5;
// Error[E98]: variable `Suit` conflicts with the enum of the same name
```
<!-- syntran-expect
Error[E98]: variable `Suit` conflicts with the enum of the same name
  --&gt; main_enum-name-clash.syntran:2:5
   |
 2 | let Suit = 5;
   |     ^^^^ name already used by an enum
-->
<!-- syntran-end -->

## Samples

Many syntran samples are provided in this repository and elsewhere:

1.  [Inline tests](src/tests/test.f90):  these are short one-to-few line syntran snippets, embedded in Fortran as a string and `eval`'d.  They are covered by the tests
2.  [Script tests](src/tests/test-src):  these are longer syntran scripts, organized into categories by directory.  They are covered by the tests
3.  [Fortran examples](example):  short Fortran programs which call syntran as a library, see [above](#calling-syntran-from-fortran).  Run them with `fpm run --example <name>`
5.  [Advent of Code](https://github.com/JeffIrwin/aoc-syntran):  these are syntran scripts which solve problems from the [Advent of Code](https://adventofcode.com/about).  They live in a separate repository, which is a submodule at `external/aoc-syntran`.  CI runs them with `--jit` in the release binaries, but they are not part of the short test suite
4.  [Samples](samples):  these are longer syntran scripts which can also take a while to run, e.g. the wave equation solvers.  They are *not* covered by the tests because of the time they take to run

