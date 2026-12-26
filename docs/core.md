# Core

Subset of Fortran 2008 in which the kernel of [FortOS](https://github.com/lazy-fortran/fortos) and the new
[ffc](https://github.com/lazy-fortran/ffc) and [FortFront](https://github.com/lazy-fortran/fortfront) are written. F1 translates it. Core contains [Small](small.md).
Everything here has its standard meaning. What is not listed is rejected.

| Area | In Core |
|---|---|
| statements | assignment, `call`, arithmetic, comparison, `.and.`, `.or.`, `.not.`, `.eqv.` |
| program units | `program` with `contains`, `module`, `use NAME, only:`, `iso_fortran_env` for `int64`, `private`, `public`, `implicit none`, external procedures by `external` or an interface block |
| types | `integer`, `integer(int64)`, `logical`, `character(len=n)`, derived types |
| components | all of these, arrays of constant size, allocatable arrays, other derived types |
| arrays | one dimension, first index 1. Constant size, `allocatable`, dummy arguments `a(:)`, section `a(i:j)` as argument |
| strings | dummy `character(len=*), intent(in)`, substring, assignment, comparison, `len`, `len_trim` |
| constants | `parameter`, also for arrays. Values in brackets for arrays, `type_name(...)` for records, initial values of components |
| control | `if`, `select case`, `do`, `do while`, `exit`, `cycle` with names, `return`, `stop` |
| procedures | subroutines, functions with `result` of type `integer`, `int64` or `logical`, `recursive`, `intent` |
| memory | `allocate`, `deallocate`, `allocated`, `move_alloc`, `size` |
| intrinsic functions | `iand`, `ior`, `ieor`, `ishft`, `mod`, `min`, `max`, `abs`, `int`, `ichar`, `achar`, `index` |
| input and output | external procedures `get_byte`, `put_byte`, `put_error_byte` |

## Rules that keep F1 simple

1. Allocatable arrays are module variables or components of module variables or dummy
   arguments. A local allocatable is rejected, so nothing has to be freed at the end of a
   procedure.
2. A derived type with allocatable components is not assigned as a whole and not the element of an
   allocatable array. It is never `intent(out)`, and neither is an allocatable argument. Nothing is then
   freed without a visible statement.
3. Functions have no side effects. The order of evaluation then does not matter, and `.and.`
   needs no shortcut. A condition that protects an index is a separate `if`.
4. No arithmetic beyond the range of its type. F1 does not check it, gfortran does with
   `-fsanitize=signed-integer-overflow`.
5. A module is used only after its text. The files are joined in the order of a list.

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
same output with gfortran 16, Flang 23 and LFortran. Every file is also compiled with `gfortran -std=f2008 -Wall -Werror`, Flang and LFortran.
