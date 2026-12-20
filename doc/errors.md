# Syntran error code index

Every syntran diagnostic carries a unique, permanent code, rendered in brackets
after its severity label -- e.g. `Error[E42]: ...`, in the style of rustc's
`error[E0631]`.  Codes are grouped by category:

- **E#** -- parse-time errors (lexer/parser/semantic checks). The program
  failed before it ran.
- **R#** -- runtime errors. The program started running but hit a fault
  (bad file handle, dimension mismatch, etc.) and aborted.
- **I#** -- internal "should never happen" errors. If you see one of these,
  it's a syntran bug -- please report it.
- **W#** -- warnings. The program still runs, but something is likely wrong.

Codes are never renumbered or reused once released, even if the underlying
constructor is later removed -- this list only grows.  The registry lives in
`src/errors.f90` (`get_all_error_codes()`); a unit test
(`unit_test_error_codes` in `src/tests/test.f90`) enforces that every code is
unique and follows the `[ERIW][0-9]+` format.

## Parse-time errors

### E1 -- bad-i32

Integer literal with an explicit `'i32` suffix does not fit in 32 bits.

[Example](../src/tests/test-src/errors/E1-bad-i32.syntran)

### E2 -- bad-i64

Integer literal with an explicit `'i64` suffix does not fit in 64 bits.

[Example](../src/tests/test-src/errors/E2-bad-i64.syntran)

### E3 -- bad-hex32

Hexadecimal integer literal does not fit in 32 bits.

[Example](../src/tests/test-src/errors/E3-bad-hex32.syntran)

### E4 -- bad-hex64

Hexadecimal integer literal does not fit in 64 bits.

[Example](../src/tests/test-src/errors/E4-bad-hex64.syntran)

### E5 -- bad-oct32

Octal integer literal does not fit in 32 bits.

[Example](../src/tests/test-src/errors/E5-bad-oct32.syntran)

### E6 -- bad-oct64

Octal integer literal does not fit in 64 bits.

[Example](../src/tests/test-src/errors/E6-bad-oct64.syntran)

### E7 -- bad-bin32

Binary integer literal does not fit in 32 bits.

[Example](../src/tests/test-src/errors/E7-bad-bin32.syntran)

### E8 -- bad-bin64

Binary integer literal does not fit in 64 bits.

[Example](../src/tests/test-src/errors/E8-bad-bin64.syntran)

### E9 -- bad-expr

A bare expression statement was used outside the REPL.  Use `println()` to log its value.

[Example](../src/tests/test-src/errors/E9-bad-expr.syntran)

### E10 -- unterminated-str

A string literal is missing its closing quote.

[Example](../src/tests/test-src/errors/E10-unterminated-str.syntran)

### E11 -- unterminated-raw-str

A raw string literal is missing its closing delimiter.

[Example](../src/tests/test-src/errors/E11-unterminated-raw-str.syntran)

### E12 -- array-struct-slice

Slices are not implemented for arrays of structs.

[Example](../src/tests/test-src/errors/E12-array-struct-slice.syntran)

### E13 -- struct-array-slice

Slices are not implemented for structs of arrays; only scalar subscripts are allowed there.

[Example](../src/tests/test-src/errors/E13-struct-array-slice.syntran)

### E14 -- non-int-subscript

An array subscript expression is not an integer.

[Example](../src/tests/test-src/errors/E14-non-int-subscript.syntran)

### E15 -- bad-f32

Real literal with an explicit `'f32` suffix could not be parsed.

[Example](../src/tests/test-src/errors/E15-bad-f32.syntran)

### E16 -- bad-f64

Real literal with an explicit `'f64` suffix could not be parsed.

[Example](../src/tests/test-src/errors/E16-bad-f64.syntran)

### E17 -- bad-type

An unrecognized type name was used in a type annotation.

[Example](../src/tests/test-src/errors/E17-bad-type.syntran)

### E18 -- bad-type-suffix

An unrecognized literal type suffix (e.g. `'i32`) was used after a number or string literal.

[Example](../src/tests/test-src/errors/E18-bad-type-suffix.syntran)

### E19 -- unexpected-char

The lexer encountered a character it doesn't recognize.

[Example](../src/tests/test-src/errors/E19-unexpected-char.syntran)

### E20 -- unexpected-token

The parser encountered a token it didn't expect at this position.

[Example](../src/tests/test-src/errors/E20-unexpected-token.syntran)

### E21 -- void-assign

A variable was initialized from an expression of void type.

[Example](../src/tests/test-src/errors/E21-void-assign.syntran)

### E22 -- redeclare-var

A variable was declared twice in the same scope.

[Example](../src/tests/test-src/errors/E22-redeclare-var.syntran)

### E23 -- redeclare-mem

A struct member was declared twice in the same struct.

[Example](../src/tests/test-src/errors/E23-redeclare-mem.syntran)

### E24 -- redeclare-fn

A function was declared twice.

[Example](../src/tests/test-src/errors/E24-redeclare-fn.syntran)

### E25 -- redeclare-intr-fn

A user function's name collides with a built-in (intrinsic) function.

[Example](../src/tests/test-src/errors/E25-redeclare-intr-fn.syntran)

### E26 -- redeclare-struct

A struct was declared twice.

[Example](../src/tests/test-src/errors/E26-redeclare-struct.syntran)

### E27 -- redeclare-primitive

A struct was declared with a name reserved for a primitive type (e.g. `i32`).

[Example](../src/tests/test-src/errors/E27-redeclare-primitive.syntran)

### E28 -- undeclare-var

A variable was referenced before being declared in scope.  May include a "did you mean" suggestion.

[Example](../src/tests/test-src/errors/E28-undeclare-var.syntran)

### E29 -- undeclare-fn

A function was called before being defined.  May include a "did you mean" suggestion.  It's also
reported for a [method-call](../README.md#method-call-syntax) `x.f()` on a
receiver that isn't a struct, if there is no function `f`.

[Example](../src/tests/test-src/errors/E29-undeclare-fn.syntran)

### E30 -- std-only-fn

A standard-library function was called without its required `std::` prefix.
Write `std::name()`, add `use std::name;` earlier in the file to call that one
function without the prefix, or add `use std::*;` to do so for every such
function.

[Example](../src/tests/test-src/errors/E30-std-only-fn.syntran)

### E31 -- no-return

A non-void function has no `return` statements at all.

[Example](../src/tests/test-src/errors/E31-no-return.syntran)

### E32 -- missing-return

Not all code paths in a non-void function end in a `return` statement.

[Example](../src/tests/test-src/errors/E32-missing-return.syntran)

### E33 -- bad-arg-count

A function call was given the wrong number of arguments.

[Example](../src/tests/test-src/errors/E33-bad-arg-count.syntran)

### E34 -- too-few-args

A variadic function call was given fewer than its minimum number of arguments.

[Example](../src/tests/test-src/errors/E34-too-few-args.syntran)

### E35 -- too-many-args

A variadic function call was given more than its maximum number of arguments.

[Example](../src/tests/test-src/errors/E35-too-many-args.syntran)

### E36 -- bad-sub-count

An array was subscripted with the wrong number of indices for its rank.

[Example](../src/tests/test-src/errors/E36-bad-sub-count.syntran)

### E37 -- bad-sub-rank

An array used as a subscript index is not rank-1.

[Example](../src/tests/test-src/errors/E37-bad-sub-rank.syntran)

### E38 -- empty-step

A slice step was omitted between two colons (e.g. `a[1::4]`); write it explicitly.

[Example](../src/tests/test-src/errors/E38-empty-step.syntran)

### E39 -- scalar-subscript

A scalar variable was subscripted as if it were an array.

[Example](../src/tests/test-src/errors/E39-scalar-subscript.syntran)

### E40 -- bad-cat-rank

A concatenated array operand is not rank-1.

[Example](../src/tests/test-src/errors/E40-bad-cat-rank.syntran)

### E41 -- bad-ret-type

A function's `return` value does not match its declared scalar return type.

[Example](../src/tests/test-src/errors/E41-bad-ret-type.syntran)

### E42 -- bad-arg-type

A function argument's type does not match the corresponding parameter's declared type.

[Example](../src/tests/test-src/errors/E42-bad-arg-type.syntran)

### E43 -- bad-arg-val

A mutable `&` reference parameter was given a plain value argument instead of a reference. This does not apply to `&const` parameters: a const reference is read-only, so it accepts plain value syntax (a literal, a temporary, or a bare variable name, which auto-borrows without a copy).

[Example](../src/tests/test-src/errors/E43-bad-arg-val.syntran)

### E44 -- bad-arg-ref

A by-value parameter was given a `&` reference argument instead of a value.

[Example](../src/tests/test-src/errors/E44-bad-arg-ref.syntran)

### E45 -- non-name-ref

A `&` reference was taken of an expression that isn't a plain variable name.

[Example](../src/tests/test-src/errors/E45-non-name-ref.syntran)

### E46 -- sub-ref

A `&` reference was taken of a subscripted expression, which isn't allowed.

[Example](../src/tests/test-src/errors/E46-sub-ref.syntran)

### E47 -- bad-arg-rank (retired)

Never shipped a working constructor and is no longer reachable.  The code is
kept reserved per the permanence policy above; do not reuse it.

### E48 -- binary-types

A binary operator (e.g. `+`) is not defined for the given pair of operand types.

[Example](../src/tests/test-src/errors/E48-binary-types.syntran)

### E49 -- binary-ranks

A binary operator's array operands have mismatched ranks.

[Example](../src/tests/test-src/errors/E49-binary-ranks.syntran)

### E50 -- unary-types

A unary operator (e.g. unary `-`) is not defined for the given operand type.

[Example](../src/tests/test-src/errors/E50-unary-types.syntran)

### E51 -- non-array-loop

The range expression of a `for` loop is not an array.

[Example](../src/tests/test-src/errors/E51-non-array-loop.syntran)

### E52 -- non-bool-condition

The condition of an `if`/`while`/etc. statement is not a `bool`.

[Example](../src/tests/test-src/errors/E52-non-bool-condition.syntran)

### E53 -- non-float-len-range

A length-based array range bound (`[a; n]`) is not a float.

[Example](../src/tests/test-src/errors/E53-non-float-len-range.syntran)

### E54 -- non-int-len

An array length expression is not an integer.

[Example](../src/tests/test-src/errors/E54-non-int-len.syntran)

### E55 -- bound-type-mismatch

The bounds (and step, if given) of an array range have mismatched types, e.g. `[1: 2.0: 5]` or `[1: 2.0]`.

[Example](../src/tests/test-src/errors/E55-bound-type-mismatch.syntran)

### E56 -- non-num-range

An array range bound is not a numeric type.

[Example](../src/tests/test-src/errors/E56-non-num-range.syntran)

### E57 -- non-sca-val

A value used to fill a uniform (`[v; n]`) or explicitly-sized (`[e0, e1, ... ; n]`) array is not a scalar.

[Example](../src/tests/test-src/errors/E57-non-sca-val.syntran)

### E58 -- non-int-range

An implicit unit-step range's bounds (`[lo: hi]`) are of a uniform but non-integer type.

[Example](../src/tests/test-src/errors/E58-non-int-range.syntran)

### E59 -- het-array

An array literal is heterogeneous: an element's type doesn't match the first element's type.  The message names both types.

[Example](../src/tests/test-src/errors/E59-het-array.syntran)

### E60 -- unset-member

A struct instance was constructed without initializing all of its members.

[Example](../src/tests/test-src/errors/E60-unset-member.syntran)

### E61 -- reset-member

A struct instance initializer set the same member twice.

[Example](../src/tests/test-src/errors/E61-reset-member.syntran)

### E62 -- non-struct-dot

Dot member access (`.`) was used on a variable that isn't a struct.

[Example](../src/tests/test-src/errors/E62-non-struct-dot.syntran)

### E63 -- bad-member-name

A dot expression referenced a member name that doesn't exist on the struct (variable and type both named in the message).

[Example](../src/tests/test-src/errors/E63-bad-member-name.syntran)

### E64 -- bad-member-name-short

A struct instantiation (`Type{...}`) referenced a member name that doesn't exist on the struct.

[Example](../src/tests/test-src/errors/E64-bad-member-name-short.syntran)

### E65 -- bad-member-type

A struct member was initialized with a value of the wrong type.

[Example](../src/tests/test-src/errors/E65-bad-member-type.syntran)

### E66 -- inc-404

An `#include` file could not be found.

[Example](../src/tests/test-src/errors/E66-inc-404.syntran)

### E67 -- inc-read

An `#include` file was found but could not be read.

[Example](../src/tests/test-src/errors/E67-inc-read.syntran)

### E68 -- mod-404

A `use`d module file could not be found.

[Example](../src/tests/test-src/errors/E68-mod-404.syntran)

### E69 -- mod-read

A `use`d module file was found but could not be read.

[Example](../src/tests/test-src/errors/E69-mod-read.syntran)

### E70 -- circular-import

Two or more modules import each other, forming a circular dependency.

[Example](../src/tests/test-src/errors/E70-circular-import.syntran) (the cycle itself is in the fixture pair [circular_a.syntran](../src/tests/test-src/errors/circular_a.syntran) / [circular_b.syntran](../src/tests/test-src/errors/circular_b.syntran))

### E71 -- duplicate-import

The same module was imported more than once.

[Example](../src/tests/test-src/errors/E71-duplicate-import.syntran)

### E72 -- mod-hyphen

A module name contains a hyphen; use underscores instead.

[Example](../src/tests/test-src/errors/E72-mod-hyphen.syntran)

### E73 -- mod-keyword

A module name is a reserved language keyword.

[Example](../src/tests/test-src/errors/E73-mod-keyword.syntran)

### E74 -- mod-reserved-std

The module name `std` is reserved for the standard library.  The only forms of
`use` that are allowed for it are `use std::*;` and `use std::name;`.

[Example](../src/tests/test-src/errors/E74-mod-reserved-std.syntran)

### E75 -- mod-space

A module name contains a space.

[Example](../src/tests/test-src/errors/E75-mod-space.syntran)

### E76 -- alias-keyword

A `use ... as <alias>` alias is a reserved language keyword.

[Example](../src/tests/test-src/errors/E76-alias-keyword.syntran)

### E77 -- alias-reserved-std

The module alias `std` is reserved and cannot be reused.

[Example](../src/tests/test-src/errors/E77-alias-reserved-std.syntran)

### E78 -- alias-hyphen

A module alias contains a hyphen.

[Example](../src/tests/test-src/errors/E78-alias-hyphen.syntran)

### E79 -- alias-space

A module alias contains a space.

[Example](../src/tests/test-src/errors/E79-alias-space.syntran)

### E80 -- alias-with-doublecolon

A `use module::*` glob import was combined with an alias, which isn't allowed.

[Example](../src/tests/test-src/errors/E80-alias-with-doublecolon.syntran)

### E81 -- 404

The top-level source file given to the interpreter could not be found.

### E82 -- immutable-var

Assignment to a `std::` constant (e.g. `std::PI`), which is not allowed.

[Example](../src/tests/test-src/errors/E82-immutable-var.syntran)

### E83 -- const-assign

Assignment to a variable declared `const`.

[Example](../src/tests/test-src/errors/E83-const-assign.syntran)

### E84 -- mutable-method-on-temp

A mutable (non-`const`) method was called on a temporary struct value (e.g. a function's return value), so any mutation would be silently discarded.

[Example](../src/tests/test-src/errors/E84-mutable-method-on-temp.syntran)

### E85 -- member-method-clash

A struct method has the same name as one of the struct's members. Names must be unique across a struct's fields and methods so that `s.foo` is unambiguous.

[Example](../src/tests/test-src/errors/E85-member-method-clash.syntran)

### E86 -- module-return

`return` is not allowed at the top level of an imported module. A top-level `return` in a main-program script is still allowed and sets the program's result value.

[Example](../src/tests/test-src/errors/E86-module-return.syntran)

### E87 -- fn-ptr-unsupported

An intrinsic function, a struct method, or a user-defined function with any `&`-reference parameter was named without a call, e.g. `println;` or `len s`. Most often the parentheses of a call were forgotten, so the message suggests the call form. The function can't be used as a function pointer either: a function pointer (`fn(...)`-typed value) cannot be taken to any of these. A fn-pointer signature has no way to express reference-ness, so allowing this would silently drop reference semantics on an indirect call.

[Example](../src/tests/test-src/errors/E87-fn-ptr-unsupported.syntran)

### E88 -- not-callable

A variable that is not a fn-pointer value (`fn(...)` type) was called like a function, e.g. `x(1)` where `x` is an `i32`.

[Example](../src/tests/test-src/errors/E88-not-callable.syntran)

### E89 -- fn-ptr-array

Arrays of fn pointers (e.g. `[dbl, dbl]` where `dbl` is a fn pointer) are not supported: the array-element storage path has no case for `fn(...)`-typed values.

[Example](../src/tests/test-src/errors/E89-fn-ptr-array.syntran)

### E90 -- fn-ptr-struct-member (retired)

Formerly rejected fn-pointer-typed struct members due to a musl/gfortran segfault in the struct member-dict's deep-copy/destroy path. That path was fixed (see `var_dict_destroy()` in `src/types_copy.f90`), so fn pointers can now be stored in struct members, e.g. `struct S { f: fn(i32): i32 }`. The code is kept reserved per the permanence policy above; do not reuse it.

### E91 -- void-arg

A function call that returns void (no return value) was passed as an argument to another function call, e.g. `println(f())` where `f` has no return value.

[Example](../src/tests/test-src/errors/E91-void-arg.syntran)

### E92 -- redeclare-enum

An enum was declared twice.

[Example](../src/tests/test-src/errors/E92-redeclare-enum.syntran)

### E93 -- redeclare-variant

A variant was declared twice in the same enum.

[Example](../src/tests/test-src/errors/E93-redeclare-variant.syntran)

### E94 -- unknown-variant

A dot expression (`EnumName.Variant`) referenced a variant name that doesn't exist on the enum.  May include a "did you mean" suggestion.

[Example](../src/tests/test-src/errors/E94-unknown-variant.syntran)

### E95 -- duplicate-enum-value

Two variants in the same enum share a backing value, and at least one of them got it from auto-increment rather than an explicit `= <intlit>`.  Explicit-explicit aliases (e.g. two variants both written as `= 10`) are allowed; any collision involving an auto-incremented value is always accidental and is a hard error.

[Example](../src/tests/test-src/errors/E95-duplicate-enum-value.syntran)

### E96 -- enum-cast-range

A reverse cast `EnumName(ordinal)` was given a constant int literal `ordinal` that doesn't match any of the enum's variant values.  A non-constant ordinal that turns out to be out of range at runtime is R32 instead.

[Example](../src/tests/test-src/errors/E96-enum-cast-range.syntran)

### E97 -- enum-index

A bare enum type name (which acts as an array of all its variants in a `for` loop or as an argument to `size()`/`str()`/`println()`) was subscripted, e.g. `Suit[0]`.  This is rejected because positional indexing would disagree with the by-value reverse cast `Suit(0)` whenever any variant has an explicit value -- use `EnumName(ordinal)` instead.

[Example](../src/tests/test-src/errors/E97-enum-index.syntran)

### E98 -- var-type-clash

A variable's name clashes with an already-declared enum or struct type name.  A bare enum name is a special form (see E99) and a bare struct name followed by `{` is ambiguous with a block, so a variable can never share a name with a type -- either declaration order triggers this error, and it is checked at every variable-binding site (`let`, `const`, `for` iterators, and fn/method parameters).

[Example](../src/tests/test-src/errors/E98-var-type-clash.syntran)

### E99 -- enum-name-value

A bare enum type name (e.g. `Suit`) was used as a value -- bound with `let`/`const`, assigned, returned, passed to a user fn or non-allowlisted intrinsic, or stored in an array/struct literal.  A bare enum name is a special form, not a value: it is only valid as a `for` loop's iterable or as an argument to `size()`, `str()`, `println()`, or `writeln()`.  Write out the variants explicitly (e.g. `[Suit.Hearts, Suit.Diamonds, ...]`) wherever an actual array value is needed.

[Example](../src/tests/test-src/errors/E99-enum-name-value.syntran)

### E100 -- bad-file-member

A dot member access on a `file` handle named something other than `is_open`, `eof`, or `name`.

[Example](../src/tests/test-src/errors/E100-bad-file-member.syntran)

### E101 -- readonly-file-member

A `file` handle's members are read-only; they can't be used as an assignment target.

[Example](../src/tests/test-src/errors/E101-readonly-file-member.syntran)

### E102 -- expl-array-size

An explicitly-shaped array literal `[e0, e1, ... ; d0, d1, ...]` whose size list is all literal constants has an element count that doesn't match the declared size.  A non-literal (runtime-computed) size still falls through to R21 instead.

[Example](../src/tests/test-src/errors/E102-expl-array-size.syntran)

### E103 -- non-int-size

A declared array-literal dimension size (`[v; d0, d1, ...]` or `[e0, e1, ... ; d0, d1, ...]`) is not an integer.

[Example](../src/tests/test-src/errors/E103-non-int-size.syntran)

### E104 -- float-int-suffix

An `'i32` or `'i64` type suffix was used on a numeric literal that's already shaped like a float (it has a decimal point or exponent), e.g. `4.0'i32`.

[Example](../src/tests/test-src/errors/E104-float-int-suffix.syntran)

### E105 -- ref-type

A `&` reference appeared in a type annotation where references are not allowed. References are only supported on fn parameters, not on fn return types, struct member types, or fn-pointer param/return types.

[Example](../src/tests/test-src/errors/E105-ref-type.syntran)

### E106 -- missing-fn-kw

A function (or struct method) declaration omitted the leading `fn` keyword, e.g. `add(a: i32, b: i32): i32 { ... }` instead of `fn add(a: i32, b: i32): i32 { ... }`.

[Example](../src/tests/test-src/errors/E106-missing-fn-kw.syntran)

### E107 -- bad-switch-type

The subject of a `switch`-statement has a type that can't be matched by equality, e.g. a struct or an array of structs.  Arrays of `bool`, `i32`, `i64`, `f32`, `f64`, `str`, and `enum` values are valid subjects, matched by whole-array equality.

[Example](../src/tests/test-src/errors/E107-bad-switch-type.syntran)

### E108 -- bad-case-type

A `case` value's type can't be compared to its `switch`-statement's subject type.

[Example](../src/tests/test-src/errors/E108-bad-case-type.syntran)

### E109 -- dup-default

A `switch`-statement has more than one `default` arm.

[Example](../src/tests/test-src/errors/E109-dup-default.syntran)

### E110 -- bad-case-range-type

A `case lo:hi` range bound's type can't be ordered (with `<`) against its `switch`-statement's subject type.  This includes any range on an array subject, since `<` on arrays is elementwise.

[Example](../src/tests/test-src/errors/E110-bad-case-range-type.syntran)

### E111 -- compound-substr

A compound operator (`s[1:3] += "xy"`, or the same on a string array's character subscript) was used on a character subscript or substring assignment. Only plain `=` is allowed there, since a fixed-width character slice can't grow or shrink the way a compound op like `+=` would require.

[Example](../src/tests/test-src/errors/E111-compound-substr.syntran)

### E112 -- fn-missing-parens

A user-defined function was named without a call, either as a statement by itself (`greet;`) or directly followed by an operand (`dbl 3`). This is almost always a call that is missing its parentheses, so the message suggests the call form. Using a function name as a value elsewhere (`let f = dbl;`) is a legal function pointer and is not an error.

[Example](../src/tests/test-src/errors/E112-fn-missing-parens.syntran)

### E113 -- missing-let-equals

A `let`/`const` declaration has a name but isn't followed by `=`, e.g.
`let foobar 4;` (missing the `=` entirely), `let x;` (missing an initializer
altogether), or `let x: i32 = 4;` (a type annotation, which syntran doesn't
have since types are inferred). The declaration still binds the name, so a
later use of it doesn't also raise an undeclared-variable error.

[Example](../src/tests/test-src/errors/E113-missing-let-equals.syntran)

### E114 -- missing-let-name

A `let`/`const` keyword isn't followed by a variable name, e.g. `let 5 = 3;`
or `let = 3;`.

[Example](../src/tests/test-src/errors/E114-missing-let-name.syntran)

### E115 -- transpile-unsupported

A construct which the Fortran transpiler (`syntran --transpile`) can't
translate, e.g. a function pointer or the interpreter's own call stack with
`std::caller()`.  The program is still valid.  Run it with the interpreter instead,
i.e. without `--transpile`.  This is only ever reported when transpiling.  There
is at most one diagnostic for each statement.

See [transpile.md](transpile.md) for what is supported.

[Example](../src/tests/test-src/errors/E115-transpile-unsupported.syntran)

### E116 -- ref-alias

The same variable is passed to a fn by a mutable `&` reference and by another
reference too, e.g. `f(&h, &h)`, or `f(&h, h)` when the second parameter is
`&const`.  This also applies to a method's receiver, which is a mutable
reference to `self` unless the method is `const`, so `s.add(s)` is an error when
`add` takes a `&const S`.  The two references would be live at once, and a call
can't give out a mutable reference and anything else to the same variable.

Several `&const` references to one variable are fine, e.g. `dot(v, v)`.  So is
passing a mutable reference and the same variable by value, because the value is
a copy.  To fix the error, copy the variable first: `let t = h; f(&h, t);`

[Example](../src/tests/test-src/errors/E116-ref-alias.syntran)

### E117 -- format-not-literal

The format string of [`std::format()`](intrinsics.md#format),
[`std::printf()`](intrinsics.md#printf), or [`std::writef()`](intrinsics.md#writef)
is not a string literal, e.g. it is a variable or the result of an expression.  The format string is
checked against the values after it when the program is parsed, so it has to be
written out in the call.  To build a format string, build the result with
[`str()`](intrinsics.md#str) or a few calls of `std::format()` instead.

[Example](../src/tests/test-src/errors/E117-format-not-literal.syntran)

### E118 -- bad-format

The format string of [`std::format()`](intrinsics.md#format) is not valid.  Either a
`{` is not closed or isn't followed by `}` or `:`, e.g. `{0}` and `{name}`, which
are not supported; or a `}` has no `{` before it, in which case a literal brace is
written as `}}`; or the spec after the `:` of a placeholder is not
`[[fill]align][+][#][0][width][.precision][type]` with a type of `x`, `X`, `o`,
`b`, `e`, or `E`.  A width has at most 6 digits and a precision has at most 3.  A
backslash which is not part of `\n`, `\t`, `\r`, or `\\` is also this error.

[Example](../src/tests/test-src/errors/E118-bad-format.syntran)

### E119 -- format-type

The spec of a placeholder of [`std::format()`](intrinsics.md#format) doesn't fit the type
of its value.  Integers can have the types `x`, `X`, `o`, and `b`, but no
precision.  Real numbers can have `e` and `E`.  Strings, bools, enums, and structs
have no type, sign, `#`, or `0`, and only a string has a precision.  A file, a
function pointer, and an array of structs or enums can't be formatted at all.

[Example](../src/tests/test-src/errors/E119-format-type.syntran)

### E120 -- format-count

The format string of [`std::format()`](intrinsics.md#format) has a different number of
placeholders (`{}` and `{:spec}`) than there are values after it.  There must be
exactly one value for each placeholder.

[Example](../src/tests/test-src/errors/E120-format-count.syntran)

### E121 -- reshape-shape-lit

The `shape` argument of [`std::reshape()`](intrinsics.md#reshape) is not an array
literal.  The length of the shape is the rank of the result, which has to be
known when the program is parsed, so it must be written like `[nx, ny]`.  A
variable, a function parameter, or a function result can't be used.

[Example](../src/tests/test-src/errors/E121-reshape-shape-lit.syntran)

### E122 -- std-unknown-name

`use std::name;` named something that is not a function of the standard library.
May include a "did you mean" suggestion.

[Example](../src/tests/test-src/errors/E122-std-unknown-name.syntran)

### E123 -- mod-import-name

`use module::name;` imports a single name from a user module, which isn't
supported.  Only `std` can be imported that way.  Use `use module::*;` to import
every name, or `use module;` and call `module::name`.

[Example](../src/tests/test-src/errors/E123-mod-import-name.syntran)

### E124 -- file-array

Arrays of `file` handles (e.g. `[f, g]` or `[std::OUT; 2]`) are not supported: array
storage has no case for `file`-typed values.

[Example](../src/tests/test-src/errors/E124-file-array.syntran)

### E125 -- typed-array-size

An array literal with a type name instead of a fill value, like `[Node; 0]` or
`[str; 0, 0]`, can only be empty.  A type name has no value to fill elements with, so every
size must be the literal `0`.  This is how to make the empty base case of a recursive
struct like `struct Tree { kids: [Tree; :] }`.

[Example](../src/tests/test-src/errors/E125-typed-array-size.syntran)

### E126 -- infinite-struct

A struct holds itself in a scalar member, either directly (`next: Node`) or through other
scalar struct members (`A { b: B }`, `B { a: A }`), so it would have infinite size.  Make
one of the members optional like `?Node`, or an array like `[Node; :]`, which can be
empty, to recurse.

[Example](../src/tests/test-src/errors/E126-infinite-struct.syntran)

### E127 -- bad-optional

Only a struct can be optional, like `?Node`.  Primitive types, arrays, and fn pointers
can't, so `?i32`, `?[Node; :]`, and `?fn(i32): i32` are errors.

[Example](../src/tests/test-src/errors/E127-bad-optional.syntran)

### E128 -- null-array

`null` can't be an element of an array literal like `[null, null]`, because arrays of
optionals aren't supported.

[Example](../src/tests/test-src/errors/E128-null-array.syntran)

### E129 -- untyped-null

A variable is declared directly from `null`, like `let x = null;`.  A variable's type is
inferred from its initializer and `null` has no struct type, so `x` could never be
assigned a struct afterwards.  Only a `?Struct` member, fn parameter, or fn return value
can be null.

[Example](../src/tests/test-src/errors/E129-untyped-null.syntran)

### E130 -- native-unsupported

A construct which the native backend (`syntran --aot`) can't compile yet.
The program is still valid.  Run it with the interpreter instead, i.e. without
`--aot` or `--jit`.  This is only ever reported when
compiling natively.  There is at most one diagnostic for each statement.

See [native.md](native.md) for what is supported.  At the moment no valid program is
known that it can't compile, so there is no example.

### E131 -- move-not-variable

The argument of `std::move()` is not a plain variable or struct member, like `x` or
`v.data`.  It moves the value out of its variable and leaves an empty array or str behind,
so it can't take a subscript, a slice, a literal, or a fn call.  (A scalar or struct
argument is E42, and a const variable is E83.)

[Example](../src/tests/test-src/errors/E131-move-not-variable.syntran)

### E132 -- break-outside-loop

A `break` or `continue` in a fn or method body that isn't inside a `for` or `while` loop in that same fn.  At the top level of a program, a `break` can leave a block, but a fn body isn't a block to leave early, and it would return no value to its caller.  Use `return` to leave a fn.

[Example](../src/tests/test-src/errors/E132-break-outside-loop.syntran)

### E133 -- if-expr-no-else

An `if` which is used as a value, like `let a = if c { 1 };`, has to have an `else`.  Without one, it would have no value when its condition is false.

[Example](../src/tests/test-src/errors/E133-if-expr-no-else.syntran)

### E134 -- if-expr-types

The branches of an `if` which is used as a value have different types, or are void.  Numbers aren't converted, so `if c { 1 } else { 2.0 }` is an error.  Arrays have to have the same element type and rank, but their sizes can differ.

[Example](../src/tests/test-src/errors/E134-if-expr-types.syntran)

### E135 -- name-of-not-name

The argument of `std::name_of()` isn't a name.  It takes a variable, a member like `p.pos.x`, a fn, a struct, an enum, or an enum variant, but not a subscript like `a[0]`, a call, or another expression.

[Example](../src/tests/test-src/errors/E135-name-of-not-name.syntran)

### E136 -- type-of-let

The argument of `std::type_of()` has a `let` in it, like `std::type_of((let x = 1))`.  The argument is never evaluated, so the variable would be declared but never initialized.

[Example](../src/tests/test-src/errors/E136-type-of-let.syntran)

## Internal errors

### I1 -- eval-unary-type

A unary operator could not be evaluated for its operand's runtime type (math/bool kernels).

### I2 -- eval-binary-types

A binary operator could not be evaluated for its operands' runtime types (math/bool kernels).

### I3 -- eval-len-array

`len` array evaluation hit a runtime type with no implementation.

### I4 -- eval-unary-op

An unexpected/unrecognized unary operator token reached `do_unop` (VM path).

### I5 -- eval-node (retired)

Used to fire when an unexpected AST node kind reached the AST walker's
dispatcher (`eval.f90`). That dispatcher was deleted along with the rest of
the AST walker, and the VM has no equivalent single dispatch point to guard.
The code is kept reserved per the permanence policy above; do not reuse it.

### I6 -- eval-binary-op

An unexpected/unrecognized binary operator token reached `do_binop` (VM path).

### I7 -- unit-step-array-type

A `for` loop's unit-step (`a:b`) range has a runtime type other than `i32`/`i64` (VM path).

### I8 -- for-step-zero (retired)

Used to fire when a `for` loop's integer step (`a:step:b`) evaluated to 0 in
the AST walker. Reachable from ordinary syntran code (a runtime-valued step),
so it was replaced with runtime error R23 below. The code is kept reserved
per the permanence policy above; do not reuse it.

### I9 -- for-step-zero-f (retired)

Used to fire when a `for` loop's float step (`a:step:b`) evaluated to 0.0 in
the AST walker. Replaced with runtime error R24 below for the same reason as
I8; kept reserved, do not reuse.

### I10 -- step-array-type

A `for` loop's step-range has an unsupported runtime type (VM path).

### I11 -- bound-len-array-type

A `for` loop's length-based range has an unsupported runtime type (VM path).

### I12 -- for-array-kind

A `for` loop's range array has an unrecognized/unimplemented array kind (VM path).

### I13 -- str-char-subscript

An unexpected subscript kind was used while indexing the characters of a string.

### I14 -- array-step-0 (retired)

Used to fire when an array range literal's (non-loop) integer step evaluated
to 0. Reachable from ordinary syntran code, so it was replaced with runtime
error R25 below. Kept reserved per the permanence policy above; do not reuse.

### I15 -- array-step-0-f (retired)

Used to fire when an array range literal's (non-loop) float step evaluated to
0.0. Replaced with runtime error R26 below for the same reason as I14; kept
reserved, do not reuse.

### I16 -- unexpected-array-kind

An array value has an unrecognized internal `array%kind`.

### I17 -- alloc-array-type

`allocate_array()` was asked to allocate a buffer for an unsupported element type.

### I18 -- array-type-not-impl

`new_array()` was asked to create a buffer for an unsupported element type.

### I19 -- unexpected-assign-op

A compound-assignment operator (e.g. `+=`) token was not recognized.

### I20 -- subscript-step-0 (retired)

Used to fire when an array slice subscript's step (`a[::s]`) evaluated to 0.
Reachable from ordinary syntran code, so it was replaced with runtime error
R27 below. Kept reserved per the permanence policy above; do not reuse.

### I21 -- bad-array-subscript-type

An array used as a subscript index has an unsupported element type.

### I22 -- eval-subscript-kind

An unrecognized subscript kind reached 1-D subscript evaluation.

### I23 -- bad-array-val-type

`get_array_val()` was asked to read an element of an unsupported array type.

### I24 -- unknown-name-expr-type

A name expression resolved to `unknown_type` at evaluation time.

### I25 -- bad-type-expect-array

A subscripted name expression's underlying value is not an array.

### I26 -- unexpected-user-fn

A user-defined function call node is missing its parameter list.

### I27 -- fn-end-reached

Execution fell off the end of a function body without hitting a `return` statement.

### I28 -- unexpected-intr-fn

An intrinsic function call did not match any known intrinsic name.

### I29 -- push-array-type

`push_array()` was asked to append to a buffer of an unsupported element type.

### I30 -- trim-array-type

`trim_array()` was asked to shrink a buffer of an unsupported element type.

### I31 -- convert-f32

A value could not be converted to `f32` (e.g. wrong source type; use `parse_f32()` for strings).

### I32 -- convert-f64

A value could not be converted to `f64` (e.g. wrong source type; use `parse_f64()` for strings).

### I33 -- convert-i32

A value could not be converted to `i32` (e.g. wrong source type; use `parse_i32()` for strings).

### I34 -- convert-i32-arr

An array value could not be converted to an `i32` array (unsupported source element type).

### I35 -- convert-i64

A value could not be converted to `i64` (e.g. wrong source type; use `parse_i64()` for strings).

### I36 -- convert-i64-arr

An array value could not be converted to an `i64` array (unsupported source element type).

### I37 -- scope-stack-empty

A scope was popped when the variable-dictionary scope stack was already empty (unbalanced `}`).

### I38 -- unreachable-struct-lookup

A struct lookup by name failed for a value already confirmed to be that struct type.

### I39 -- convert-f32-arr

`to_f32_array()` was asked to convert an array with an unsupported element type to f32.

### I40 -- convert-f64-arr

`to_f64_array()` was asked to convert an array with an unsupported element type to f64.

### I41 -- transpose-array-type

`std::transpose()` hit an array element type with no permutation implemented.

### I42 -- file-member

A file handle member read or write reached the struct-array code path.  Unreachable: file handle members are read-only (see E100/E101) and never allocate `%struct(:)`.

### I43 -- missing-recv-slots

`OP_RET`'s by-ref writeback found a subscripted/dot-expr receiver with a non-zero slot count but no receiver-chain slots on the call frame.  Unreachable in valid syntran code: `frame_t%recv_slots` is populated by `OP_CALL` from `call_recv_total_nslots(cn)` slots and preserved across call-frame-stack growth by `grow_frames()`; this guards against those staying in sync.

## Runtime errors

Every runtime error also prints a stack trace: a Rust-style `--> file:line:col`
snippet of the innermost statement that threw, followed by `at <fn> (file:line)`
for each enclosing call frame down to `at <main>`. For example:

```
Runtime error[R33]: subscript 5 is out of bounds for size 5
  --> src/foo.syntran:12:5
   |
12 |     let b = a[i];
   |
  at inner (src/foo.syntran:12)
  at outer (src/foo.syntran:20)
  at <main> (src/foo.syntran:31)
```

To get the same call-chain info on demand, without throwing an error, call
[`std::print_trace()`](intrinsics.md#print_trace) (prints to stdout) or
[`std::stack_trace()`](intrinsics.md#stack_trace) (returns it as a `str`), or get
just one frame's label with [`std::caller()`](intrinsics.md#caller).

### R1 -- matmul-dim

The `@` matrix-multiplication operator's operands have incompatible inner dimensions.

[Example](../src/tests/test-src/errors/R1-matmul-dim.syntran)

### R2 -- parse-i32

`parse_i32()` could not parse its string argument as an `i32`.

[Example](../src/tests/test-src/errors/R2-parse-i32.syntran)

### R3 -- parse-i64

`parse_i64()` could not parse its string argument as an `i64`.

[Example](../src/tests/test-src/errors/R3-parse-i64.syntran)

### R4 -- parse-f32

`parse_f32()` could not parse its string argument as an `f32`.

[Example](../src/tests/test-src/errors/R4-parse-f32.syntran)

### R5 -- parse-f64

`parse_f64()` could not parse its string argument as an `f64`.

[Example](../src/tests/test-src/errors/R5-parse-f64.syntran)

### R6 -- bad-file-mode

`open()` was given a file-mode character other than `r`, `w`, `a`, or `b`.

[Example](../src/tests/test-src/errors/R6-bad-file-mode.syntran)

### R7 -- file-rw-mode

`open()` was given a mode string combining read (`r`) with write (`w`) or append
(`a`), which isn't supported.

[Example](../src/tests/test-src/errors/R7-file-rw-mode.syntran)

### R8 -- open-file

`open()` failed to open the requested file (see the accompanying `iostat`).

[Example](../src/tests/test-src/errors/R8-open-file.syntran)

### R9 -- readln-not-open

`readln()` was called on a file handle that isn't open.

[Example](../src/tests/test-src/errors/R9-readln-not-open.syntran)

### R10 -- readln-not-read-mode

`readln()` was called on a file that wasn't opened in read (`"r"`) mode.

[Example](../src/tests/test-src/errors/R10-readln-not-read-mode.syntran)

### R11 -- readln-fail

`readln()` failed reading from an open file (see the accompanying `iostat`).

[Example](../src/tests/test-src/errors/R11-readln-fail.syntran)

### R12 -- writeln-not-open

`writeln()` was called on a file handle that isn't open.

[Example](../src/tests/test-src/errors/R12-writeln-not-open.syntran)

### R13 -- writeln-not-write-mode

`writeln()` was called on a file that wasn't opened in write (`"w"`) mode.

[Example](../src/tests/test-src/errors/R13-writeln-not-write-mode.syntran)

### R14 -- eof-not-open

`eof()` was called on a file handle that isn't open.

[Example](../src/tests/test-src/errors/R14-eof-not-open.syntran)

### R15 -- eof-not-read-mode

`eof()` was called on a file that wasn't opened in read (`"r"`) mode.

[Example](../src/tests/test-src/errors/R15-eof-not-read-mode.syntran)

### R16 -- close-not-open

`close()` was called on a file handle that isn't open.

[Example](../src/tests/test-src/errors/R16-close-not-open.syntran)

### R17 -- size-rank-mismatch

`size(array, dim)` was given a `dim` outside the array's valid rank range.

[Example](../src/tests/test-src/errors/R17-size-rank-mismatch.syntran)

### R18 -- transpose-rank

`std::transpose()` was given an array that isn't rank-2.

### R19 -- reshape-mismatch

`std::reshape()`'s requested shape doesn't have the same element count as the source array.

[Example](../src/tests/test-src/errors/R19-reshape-mismatch.syntran)

### R20 -- bad-subscript-kind

An unrecognized subscript kind was encountered while evaluating a name expression.

### R21 -- array-size-mismatch

An explicitly-shaped array literal's element count doesn't match its declared size. This also applies when a `for` loop iterates such a literal directly, without binding it to a variable first, and when an array or string RHS assigned into a subscripted LHS slice (`a[1:4] = rhs`, `s[1:3] = rhs`, a struct field slice, etc.) doesn't have exactly the slice's length.

### R22 -- struct-array-slice

A slice subscript was used on an array of structs at runtime, which isn't implemented.

### R23 -- for-step-zero

A `for` loop's integer step (`a:step:b`) evaluated to 0.

[Example](../src/tests/test-src/errors/R23-for-step-zero.syntran)

### R24 -- for-step-zero-f

A `for` loop's float step (`a:step:b`) evaluated to 0.0.

[Example](../src/tests/test-src/errors/R24-for-step-zero-f.syntran)

### R25 -- array-step-zero

An array range literal's (non-loop) integer step (`a:step:b`) evaluated to 0.

[Example](../src/tests/test-src/errors/R25-array-step-zero.syntran)

### R26 -- array-step-zero-f

An array range literal's (non-loop) float step (`a:step:b`) evaluated to 0.0.

[Example](../src/tests/test-src/errors/R26-array-step-zero-f.syntran)

### R27 -- subscript-step-zero

An array slice subscript's step (`a[::s]`) evaluated to 0.

[Example](../src/tests/test-src/errors/R27-subscript-step-zero.syntran)

### R28 -- close-standard

`close()` was called on a standard file handle (`std::IN`, `std::OUT`, or `std::ERR`), which isn't allowed.

[Example](../src/tests/test-src/errors/R28-close-standard.syntran)

### R29 -- getenv-unset

`std::getenv()` was given a name that isn't set in the environment.

[Example](../src/tests/test-src/errors/R29-getenv-unset.syntran)

### R30 -- writeln-fail

`writeln()` failed writing to an open file (see the accompanying `iostat`).

### R31 -- close-fail

`close()` failed to close an open file (see the accompanying `iostat`).

### R32 -- enum-cast-range

A reverse cast `EnumName(ordinal)` was given an ordinal (not a constant literal, so not caught at parse time as E96) that doesn't match any of the enum's variant values.

### R33 -- subscript-oob

An array subscript, slice bound, or string character index is out of bounds. Only raised in builds compiled with `-DSYNTRAN_BOUNDS_CHECK` (on by default in CMake's `Debug` build type; off by default with fpm, including `fpm build --profile debug` -- see `CLAUDE.md`'s "Runtime bounds checking" section); without it, an out-of-bounds subscript is undefined behavior instead of a diagnostic.

[Example](../src/tests/test-src/errors/R33-subscript-oob.syntran)

### R34 -- reduce-dim-range

The `dim` argument of a reduction, e.g. `sum(array, dim)`, `count(mask, dim)`, `minval(array, dim)`, etc., is outside of the array's valid rank range `0 <= dim < rank`.  This is the reduction counterpart of [R17](#r17----size-rank-mismatch), which is only raised by `size()`.

[Example](../src/tests/test-src/errors/R34-reduce-dim-range.syntran)

### R35 -- mask-shape-mismatch

The `mask` argument of `sum(array, mask)` or `sum(array, dim, mask)` doesn't have the same rank and extents as `array`.

[Example](../src/tests/test-src/errors/R35-mask-shape-mismatch.syntran)

### R36 -- minmax-empty

`minval()` or `maxval()` has nothing to reduce, so there is no sensible result.  This happens with an empty array, a `dim` reduction whose extent along `dim` is 0, or a mask (`minval(array, mask)` or `minval(array, dim, mask)`) that selects no elements in one of the reduced lanes.  Other reductions are fine on nothing: `sum` gives `0` and `product` gives `1`.

[Example](../src/tests/test-src/errors/R36-minmax-empty.syntran)

### R37 -- binop-shape-mismatch

An element-wise binary operator, such as `+`, `*`, `==`, `and`, or `&`, or its compound assignment form, such as `a += b`, was given two arrays with different extents.  The ranks of the operands are already checked at compile time ([E49](#e49----binary-ranks)), but their sizes aren't known until runtime.  The matrix product `@` has its own check, [R1](#r1----matmul-dim).  A scalar operand is fine with an array of any shape.

[Example](../src/tests/test-src/errors/R37-binop-shape-mismatch.syntran)

### R38 -- dot-size-mismatch

The two vectors passed to [`dot()`](intrinsics.md#dot) have different lengths.  Their ranks and element types are checked at compile time, but their lengths aren't known until runtime.  This is the vector analogue of [R37](#r37----binop-shape-mismatch), and of [R1](#r1----matmul-dim) for the `@` operator.

[Example](../src/tests/test-src/errors/R38-dot-size-mismatch.syntran)

### R39 -- repeat-negative

The `ncopies` argument of [`repeat()`](intrinsics.md#repeat) is negative.  Zero is allowed, and gives the empty string.

[Example](../src/tests/test-src/errors/R39-repeat-negative.syntran)

### R40 -- solve-shape

The matrix `A` passed to [`std::solve()`](intrinsics.md#solve) or [`std::lu_solve()`](intrinsics.md#lu_solve) is not square, or the right-hand side `b` has a number of rows that is different from the order of `A`.  The element types and ranks are checked at compile time, but the extents aren't known until runtime.

[`std::lu_factor()`](intrinsics.md#lu_factor) accepts a matrix of any shape, so it doesn't raise this error.

[Example](../src/tests/test-src/errors/R40-solve-shape.syntran)

### R41 -- solve-singular

The matrix `A` passed to [`std::solve()`](intrinsics.md#solve), [`std::lu_factor()`](intrinsics.md#lu_factor), or [`std::lu_solve()`](intrinsics.md#lu_solve) is exactly singular, i.e. LU factorization hit a zero pivot, so the system has no unique solution.  A matrix that is merely close to singular doesn't raise this error.

`std::lu_factor()` doesn't raise this error if it is given its optional `info` argument.  It sets `info` instead.

[Example](../src/tests/test-src/errors/R41-solve-singular.syntran)

### R42 -- lu-bad-pivots

The pivots `ipiv` passed to [`std::lu_solve()`](intrinsics.md#lu_solve) are not valid for its `n x n` factors `A`.  Either `ipiv` doesn't have `n` elements, or an entry is outside of `[0, n)`.  Pass the pivots returned by [`std::lu_factor()`](intrinsics.md#lu_factor) as they are.

[Example](../src/tests/test-src/errors/R42-lu-bad-pivots.syntran)

### R43 -- text-op-on-binary-file

[`readln()`](intrinsics.md#readln), [`writeln()`](intrinsics.md#writeln), or
[`eof()`](intrinsics.md#eof) was called for a file which was opened in binary mode
(a `b` in the mode of [`open()`](intrinsics.md#open)).  A binary file has raw bytes
and no lines.  Write one with [`std::write()`](intrinsics.md#write) and read one with
[`std::read_i32()`](intrinsics.md#read_i32) and its siblings.

[Example](../src/tests/test-src/errors/R43-text-op-on-binary-file.syntran)

### R44 -- read-fail

[`std::read_i32()`](intrinsics.md#read_i32) or one of its siblings failed to read
from an open file.  Either the end of the file was reached before all of the values
were read, or the text of a text file was not a number, or `n` is negative.  The
message has the `iostat` of the failed read when it isn't the end of the file.

[Example](../src/tests/test-src/errors/R44-read-fail.syntran)

### R45 -- binary-write-type

[`std::write()`](intrinsics.md#write) was given a value that has no raw bytes, for a file
that was opened in binary mode.  Numbers, bools, strings, and arrays of numbers and
bools can be written to a binary file, but not structs, enums, files, functions, or
arrays of strings.

[Example](../src/tests/test-src/errors/R45-binary-write-type.syntran)

### R46 -- parse-bool

`parse_bool()` could not parse its string argument as a `bool`.  Only `"true"` and
`"false"` are accepted, optionally with surrounding spaces.

[Example](../src/tests/test-src/errors/R46-parse-bool.syntran)

### R47 -- null-member

A member was read or assigned through an optional struct (`?Node`) that is `null`, like
`tail.next.val` when `tail.next` is `null`.  Compare with `x == null` first.

[Example](../src/tests/test-src/errors/R47-null-member.syntran)

### R48 -- bad-array-size

An array was built with a negative extent, like `[0; n]` with `n = -1`, or with too many elements to allocate: the count overflows an `i64`, or there isn't enough memory for the array.  An extent of zero is fine, and gives an empty array.  A range like `[7: 3]` whose upper bound is below its lower bound is also fine, and is empty.  A float range like `[0.0: 1e-300: 5.0]`, as an array or as the iterable of a `for` loop, is R48 too when it has too many elements to count, or when its bounds or step aren't finite (infinity or NaN).  The sizes can come from the program, so they aren't known until runtime.

[Example](../src/tests/test-src/errors/R48-bad-array-size.syntran)

### R49 -- cast-str-len

[`i32()`](intrinsics.md#i32) or [`i64()`](intrinsics.md#i64) was given a string that doesn't have exactly 1 character, or an array with such an element.  Only a single character has an integer value, its ASCII code.  To read a number from a string, use `parse_i32()` or `parse_i64()` instead.

[Example](../src/tests/test-src/errors/R49-cast-str-len.syntran)

### R50 -- repeat-too-long

[`repeat()`](intrinsics.md#repeat) was given a count that makes its result too big to allocate: its length overflows an `i64`, or there isn't enough memory for it.  A negative count is [R39](#r39----repeat-negative) instead.

[Example](../src/tests/test-src/errors/R50-repeat-too-long.syntran)

## Warnings

### W1 -- missing-return

Not all code paths in a function return (warned instead of erroring in some compilation passes).

