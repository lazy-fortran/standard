# Small

Subset of Fortran 2023, without anything newer than Fortran 2008, in which F1, the second compiler of [FortOS](https://github.com/lazy-fortran/fortos), is written and which F0
translates. Small is chosen so that its translator can be written in assembly. Everything here has its
standard meaning. What is not listed is rejected.

```fortran
program count_lines
  implicit none
  external :: get_byte, put_byte, put_error_byte
  integer, parameter :: line_end = 10
  integer :: byte, lines
  lines = 0
  call get_byte(byte)
  do while (byte >= 0)
    if (byte == line_end) lines = lines + 1
    call get_byte(byte)
  end do
  call put_text('lines: ')
  call put_number(lines)
contains
  subroutine put_text(text)
    character(len=*), intent(in) :: text
    integer :: i
    do i = 1, len(text)
      call put_byte(ichar(text(i:i)))
    end do
  end subroutine put_text

  recursive subroutine put_number(n)
    integer, intent(in) :: n
    if (n > 9) call put_number(n / 10)
    call put_byte(ichar('0') + mod(n, 10))
  end subroutine put_number
end program count_lines
```

## Elements

| Area | In Small |
|---|---|
| program | one `program` with `implicit none`, declarations, statements, `contains`, internal procedures, `end program NAME` |
| types | `integer` with 32 bits, `character(len=1)` |
| arrays | one dimension of constant size, first index 1: `integer :: a(100)`, `character(len=1) :: line(limit)` |
| constants | `parameter` with a number, a number with `-`, or a character |
| dummy arguments | `integer` and `character(len=1)` with `intent(in)`, `intent(out)`, `intent(inout)`. `character(len=*), intent(in)` |
| text | a constant in quotes or such a dummy argument, as an actual argument. In the procedure `s(i:i)` and `len(s)` |
| procedures | `subroutine`, `function` of type integer with `result`, both with `recursive` in front where needed |
| external procedures | `external :: get_byte, put_byte, put_error_byte`, called as subroutines with one integer |
| statements | assignment, `call`, `if` with `then`, `else if`, `else`, `if` with one statement, `do`, `do while`, `exit`, `cycle`, `return`, `stop` with an optional number |
| arithmetic | `+`, `-`, `*`, `/`, `mod`, `iand`, `ior`, `ieor`, `ishft`, `ichar`, `achar` |
| conditions | `==`, `/=`, `<`, `<=`, `>`, `>=` for integers and for characters, `.and.`, `.or.`, `.not.`, parentheses. Only in `if` and `do while` |

`get_byte(b)` gives the next byte of the input or -1 at the end. `put_byte(b)` writes to the output, `put_error_byte(b)` to the error output.

## Rules

1. Lower case outside of comments and text. One statement per line, continued with `&` at the end of the line.
   Names have at most 63 characters. Words that begin a statement and names of functions in the table are not used as names of variables.
2. All declarations of a unit stand before its first statement. `end` is followed by a space and the kind of block, for procedures and the program also by the name.
3. An array is used by element only. It is not an argument.
4. The variable of `do` is an integer without index that is no dummy argument. The step is a number or constant, with `-` allowed.
   At most 8 loops stand inside each other, and a procedure has at most 14 arguments.
5. Conditions are evaluated completely. One that protects an index is a separate `if`.
6. Functions have no side effects. The order of evaluation then does not matter.
7. No result outside the range of 32 bits.

F0 checks the types of all expressions and the number of arguments. It checks neither rules 5 to 7 nor indices. gfortran does, with
`-std=f2008 -Wall -Werror -fcheck=all -fsanitize=signed-integer-overflow`.

## Differences from Core

Core adds modules, derived types, `logical`, 64-bit integers, allocatable arrays, strings and `select case`. See [core.md](core.md).
