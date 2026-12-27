# Core

Subset of Fortran 2023, without anything newer than Fortran 2008, in which the kernel of [FortOS](https://github.com/lazy-fortran/fortos) and the new
[ffc](https://github.com/lazy-fortran/ffc) and [FortFront](https://github.com/lazy-fortran/fortfront) are written. F1 translates it. Core contains [Small](small.md).
Everything here has its standard meaning. What is not listed is rejected.

| Area | In Core |
|---|---|
| program units | modules, then one `program`, both with `contains`. `use NAME, only: a, b => c`, `use, intrinsic :: iso_fortran_env, only: int64`, `implicit none` in every module and program, `private` and `public` as statement or attribute |
| types | `integer`, `integer(int64)`, `logical`, `character(len=n)`, derived types without parameters |
| components | all of these, arrays of constant size, allocatable arrays, other derived types, initial values |
| arrays | one dimension, first index 1. Constant size, `allocatable`, dummy arguments `a(:)`, section `a(i:j)` as argument. A whole array is only an argument of a procedure, of `size` or of `allocated` |
| texts | dummy `character(len=*), intent(in)`, substring, assignment, comparison. No substring of a substring |
| constants | `parameter`, also for arrays, also `character(len=*)`. An initial value or `parameter` is one constant for all elements or `[...]` with one constant for each |
| constant expressions | `+ - * /` and parentheses for the default integer. For every other type a literal or named constant, for `int64` with a sign |
| operators | `+ - * /`, comparison of numbers and texts, `.and.`, `.or.`, `.not.`, `.eqv.`, `.neqv.` |
| control | `if`, `select case`, `do` with a constant step, `do while`, `do` without end, named loops, `exit`, `cycle`, `return`, `stop N` |
| `select case` | integers and texts, lists of values. Ranges for integers and single characters. A single character is compared with values of length 1 or 0 |
| procedures | subroutines, functions with `result` of type `integer`, `int64` or `logical`, `recursive`. Every dummy argument has an `intent` |
| external procedures | `external ::` for `get_byte`, `put_byte` and `put_error_byte`. Every other one through an interface block or `external` in a module whose name ends in `_ffi` |
| memory | `allocate`, `deallocate`, `allocated`, `move_alloc`, `size` |
| intrinsic functions | `iand`, `ior`, `ieor`, `ishft`, `mod`, `min`, `max`, `abs`, `int`, `ichar`, `achar`, `index`, `len`, `len_trim` |
| input and output | external procedures `get_byte`, `put_byte`, `put_error_byte` |

The form of the text is that of [Small](small.md): lower case, one statement per line, `end subroutine NAME`. The words of
statements, such as `if` or `stop`, are not names of variables.

## Memory safety

F1 accepts no program in which Fortran code reads or changes memory that does not belong to the named variable. What it cannot decide
while translating, the program checks while it runs.

| Error | Excluded by |
|---|---|
| index outside an array, substring outside a text | check while the program runs: one comparison without sign and a jump. A failure prints module and line and stops with status 2 |
| use of an array that is not allocated | the same check, because such an array has size 0 |
| two allocations, `deallocate` without one, size whose bytes exceed 64 bits | check in `allocate` and `deallocate` |
| use of freed memory | rejected: a call that passes a part of an allocatable array to a procedure that may free this array, directly or through others. A component `c` counts as the same array in every `x%c`. A function frees nothing that others see |
| stack too small | rejected: more than 1,000,000 bytes of local variables in a procedure. Below the stack of a process of FortOS lie 2 MB without memory |
| pointers, addresses, C | not in Core |

F1 writes no check for a constant index in an array of constant size, and none for the variable of a loop with step 1 or -1 in these cases:

```fortran
do i = 1, 100                  ! constant bounds inside the constant size of the array
do i = 1, size(a)              ! a(i), if a is a dummy argument a(:)
do i = 1, len(text)            ! text(i:i), if text is a dummy argument
```

The variable has to be local to the procedure. For this reason, a statement that changes the variable of an active loop is rejected.

Not excluded are wrong numbers: from arithmetic beyond the range, from a variable without a value or from a wrong formula. Such a number
cannot damage memory, because it is checked when it becomes an index or a size.

Trusted without proof are F1 itself, its runtime and the procedures in assembly. The modules `*_ffi` list the last ones.

## Rules that keep F1 simple

1. A local allocatable array is freed at the end of its procedure. A local variable of a type with allocatable
   components does not exist outside a main program or module, nor does an array of such a type.
2. A type with allocatable components is not assigned as a whole and never `intent(out)`, and neither is an
   allocatable argument. Nothing is then freed without a visible statement.
3. Functions have no side effects. The order of evaluation then does not matter, and `.and.`
   needs no shortcut. A condition that protects an index is a separate `if`.
4. No arithmetic beyond the range of its type. F1 does not check it, gfortran does with `-fsanitize=signed-integer-overflow`.
5. A module is used only after its text. The files are joined in the order of a list.
6. An `integer(int64)` value becomes a default integer only by `int`.

## Replacements for missing features

| Missing | Used instead |
|---|---|
| class, `select type` | one record type with a `kind` and `select case (kind)` |
| pointer, tree of allocatables | index into an array of records |
| string of variable length | a buffer type with `character(len=1), allocatable :: c(:)` and a length. Names are stored once and referred to by number |
| `//`, `trim`, internal `write` | procedures that append text or a number to a buffer |
| real numbers | ffc converts constants to their bit pattern and computes constant expressions with integer arithmetic. This gives the same bytes on every machine |
| generic names, `optional` | one procedure name for each task |

## Changes

An addition needs a use that shortens ffc by more lines than it costs in F1.
A test program with records, buffers, recursion, `select case` and `move_alloc` in this style gives the
same output with gfortran 16, Flang 23 and LFortran. Every file is also compiled with `gfortran -Wall -Werror` with `-std=f2008` and `-std=f2023`, Flang and LFortran.
