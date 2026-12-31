# Fortran 2023 with common extensions

Many programs use forms that no standard has or that were deleted. gfortran accepts them with its default
`-std=gnu`, other compilers accept nearly all of them. The dialect `gnu` lets our tools read these programs. Programs of
this organisation do not use it.

## Syntax

| Form | Standard form |
|---|---|
| `real*8`, `integer*4`, `logical*1` | `real(real64)`, `integer(int32)`, `logical(...)` |
| `complex*16`, `double complex` | `complex(real64)`, the number after `*` counts the bytes of both parts |
| `write (*, *), a` and `read (5, *), a` | `write (*, *) a` and `read (5, *) a` |
| `convert=`, `carriagecontrol=` and `share=` in `open` and `inquire`, the last two only with `-fdec` | none |
| `assign 10 to i`, `goto i` | `select case`, a procedure pointer |
| `parameter a = 1`, without parentheses | `parameter (a = 1)` |
| `integer i /1/` | `integer :: i = 1` |
| `static`, `automatic` as attribute and as statement | `save`, a local variable without `save` |
| `byte` | `integer(int8)` |
| `unsigned`, `unsigned(int64)`, `1u`, `1u_8` | none, see below |
| `type *, a` | `print *, a` |
| `4habcd` | `'abcd'`. As a number it has the bytes of the text, with blanks at the end |
| `pointer (p, a(10))` | `c_f_pointer`: `p` is an integer with the address of `a` |
| `%val(x)`, `%ref(x)`, `%loc(x)` | a `value` argument, a normal argument, `c_loc(x)` |
| `associate (a(0:n) => b)`, where `b` can be a dummy argument `b(..)` | `a => b` or a pointer `p(0:n) => b` |
| arithmetic `if`, `pause`, a `do` loop that ends with any labelled statement or shares it | deleted features |

The rules are in [`fortran_languages.f90`](../src/fortran_languages.f90), procedure `gnu`.

## Intrinsic procedures

The table in [`gnu_intrinsics.f90`](../src/gnu_intrinsics.f90) has the arguments and the result of each procedure. The test
`test_gnu_intrinsics` compares it with gfortran.

| Name | Standard form |
|---|---|
| `dcmplx`, `complex`, `dconjg`, `dfloat`, `dreal`, `dimag` | `cmplx`, `cmplx`, `conjg`, `real`, `real`, `aimag` |
| `imag`, `imagpart`, `realpart` | `aimag`, `aimag`, `real` |
| `dasinh`, `dacosh`, `datanh`, `derf`, `derfc`, `dgamma` | `asinh`, `acosh`, `atanh`, `erf`, `erfc`, `gamma` |
| `algama`, `dlgama`, `lgamma` | `log_gamma` |
| `besj0`, `besj1`, `besjn`, `besy0`, `besy1`, `besyn`, each also with `d` in front | `bessel_j0`, `bessel_j1`, `bessel_jn`, `bessel_y0`, `bessel_y1`, `bessel_yn` |
| `zabs`, `zcos`, `zexp`, `zlog`, `zsin`, `zsqrt`, each also with `cd` in place of `z` | `abs`, `cos`, `exp`, `log`, `sin`, `sqrt` |
| `int2`, `int8` | `int` with a kind |
| `uint`, `umaskl`, `umaskr`, `selected_unsigned_kind` | `int`, `maskl`, `maskr`, `selected_int_kind` for integers without sign |
| `isnan` | `ieee_is_nan` |
| `cotan`, `cotand`, `dcotan`, `dcotand` | `1/tan`, `1/tand` |
| `dacosd`, `dasind`, `datand`, `datan2d`, `dcosd`, `dsind`, `dtand` | `acosd`, `asind`, `atand`, `atan2d`, `cosd`, `sind`, `tand` |
| `lnblnk` | `len_trim` |
| `sizeof`, `loc` | `c_sizeof`, `c_loc` |
| `and`, `or`, `xor`, `lshift`, `rshift` | `iand`, `ior`, `ieor`, `shiftl`, `shifta` |
| `etime`, `dtime`, `second`, `mclock`, `mclock8` | `cpu_time` |
| `time`, `time8`, `secnds`, `fdate`, `ctime`, `idate`, `itime`, `gmtime`, `ltime` | `date_and_time`, `system_clock` |
| `iargc`, `getarg`, `getenv`, `system` | `command_argument_count`, `get_command_argument`, `get_environment_variable`, `execute_command_line` |
| `exit`, `abort`, `flush` | `stop`, `error stop`, the statement `flush` |
| `rand`, `irand`, `ran`, `srand` | `random_number`, `random_seed` |
| `fgetc`, `fputc`, `fget`, `fput`, `fseek`, `ftell` | `access='stream'` with `pos=` |
| `malloc`, `free` | `allocate`, `deallocate` |
| `access`, `chdir`, `chmod`, `getcwd`, `link`, `symlnk`, `rename`, `unlink`, `umask`, `stat`, `lstat`, `fstat` | none |
| `fnum`, `isatty`, `ttynam`, `getpid`, `getuid`, `getgid`, `getlog`, `hostnm`, `kill`, `sleep`, `signal`, `alarm` | none |
| `ierrno`, `gerror`, `perror`, `backtrace` | none |

## Integers without sign

`unsigned(k)` has the values 0 to 2**(8k) - 1, and its operations are modulo 2**(8k). It has the kinds of `integer`.

- An operation or an assignment has only unsigned operands or none. Procedures convert: `uint(a [, kind])` from any number,
  `int`, `real` and `cmplx` back.
- `-u` is 2**(8k) - u.
- Array indices, kinds, sizes, limits of loops and counts of shifts are integers with sign.
- Bit functions, `mod`, `min`, `max`, `sum`, `maxval`, `matmul`, `random_number`, `transfer` and `select case` work as for `integer`.
- `iso_fortran_env` has `uint8` to `uint64`, `iso_c_binding` has `c_unsigned`, `c_uint8_t` and the like.

## Rules that are relaxed

- The variable of a `do` loop can be real.
- The arguments of `min`, `max`, `mod`, `modulo`, `sign`, `iand`, `ior` and `ieor` can have different kinds.
