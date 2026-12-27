# Fortran 2023 with common extensions

Many programs use forms that no standard has or that were deleted. gfortran accepts them with its default
`-std=gnu`, other compilers accept nearly all of them. The dialect `gnu` lets our tools read these programs. Programs of
this organisation do not use it.

## Syntax

| Form | Standard form |
|---|---|
| `real*8`, `integer*4`, `logical*1` | `real(real64)`, `integer(int32)`, `logical(...)` |
| `complex*16`, `double complex` | `complex(real64)`, the number after `*` counts the bytes of both parts |
| `write (*, *), a` | `write (*, *) a` |
| `convert=` in `open` | none |
| arithmetic `if`, `pause`, a `do` loop that ends with any labelled statement or shares it | deleted features |

The rules are in [`fortran_languages.f90`](../src/fortran_languages.f90), procedure `gnu`.

## Intrinsic procedures

| Name | Standard form |
|---|---|
| `dcmplx`, `dconjg`, `dfloat`, `dreal`, `dimag` | `cmplx`, `conjg`, `real`, `real`, `aimag` with `real64` |
| `imag`, `imagpart`, `realpart` | `aimag`, `aimag`, `real` |
| `isnan` | `ieee_is_nan` |
| `sizeof` | `c_sizeof` |
| `and`, `or`, `xor`, `lshift`, `rshift` | `iand`, `ior`, `ieor`, `shiftl`, `shifta` |
| `etime`, `second`, `fdate`, `time` | `cpu_time`, `date_and_time`, `system_clock` |
| `iargc`, `getarg`, `getenv`, `system` | `command_argument_count`, `get_command_argument`, `get_environment_variable`, `execute_command_line` |
| `exit`, `abort`, `flush` | `stop`, `error stop`, the statement `flush` |
| `getcwd`, `chdir`, `getpid`, `hostnm`, `sleep`, `rename`, `unlink` | none |

## Rules that are relaxed

- The variable of a `do` loop can be real.
- The arguments of `min`, `max`, `mod`, `modulo`, `sign`, `iand`, `ior` and `ieor` can have different kinds.
