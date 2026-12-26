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
| external procedures | `external :: name` with integer arguments, or an interface block |
| memory | `allocate`, `deallocate`, `allocated`, `move_alloc`, `size` |
| intrinsic functions | `iand`, `ior`, `ieor`, `ishft`, `mod`, `min`, `max`, `abs`, `int`, `ichar`, `achar`, `index`, `len`, `len_trim` |
| input and output | external procedures `get_byte`, `put_byte`, `put_error_byte` |

The form of the text is that of [Small](small.md): lower case, one statement per line, `end subroutine NAME`. The words of
statements, such as `if` or `stop`, are not names of variables.

## Rules that keep F1 simple

1. A local allocatable array is freed at the end of its procedure. A local variable of a type with allocatable
   components does not exist outside a main program or module, nor does an array of such a type.
2. A type with allocatable components is not assigned as a whole and never `intent(out)`, and neither is an
   allocatable argument. Nothing is then freed without a visible statement.
3. Functions have no side effects. The order of evaluation then does not matter, and `.and.`
   needs no shortcut. A condition that protects an index is a separate `if`.
4. No arithmetic beyond the range of its type and no index outside its array. F1 does not check it, gfortran does with
   `-fsanitize=signed-integer-overflow -fcheck=bounds`.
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
