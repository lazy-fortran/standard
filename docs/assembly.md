# Seed format, A1 and A2

The three languages below Fortran in the chain of [FortOS](https://github.com/lazy-fortran/fortos). Each is a superset of the previous
one except for the differences named. The text is ASCII. `!` starts a comment that ends with the line.
Numbers are hexadecimal in lower case. An error ends the translation with status 1. A1 and A2 also
show the offending text.

## Program format

A translator writes the bytes of its input and nothing else. A program of the chain starts at its first byte and runs at any address. Register `t0`
then holds the address of a table with five addresses of 8 bytes:

| Offset | Operation | Argument in `t0` | Result in `t0` |
|---|---|---|---|
| 0 | read byte | | byte, or -1 at the end |
| 8 | write byte | byte | unchanged |
| 10 | write error byte | byte | unchanged |
| 18 | memory | number of bytes | address of zeroed memory, which may also hold code |
| 20 | stop | status | does not return |

The operations keep `t1` to `t7` and the stack pointer. Of the other x86-64 registers they keep `rbx` and `rbp`. A program that returns stops with status 0. The code is read-only.
On RISC-V they keep `x8`, `x9`, `x26` and `x27`, and the return address is on the stack as on x86-64. A program starts at a multiple of 4 there.
The same program runs under Linux, where a starter supplies the table, and without an operating system, where the start code does.

## Seed format

Pairs of digits, one pair per byte, separated by spaces, tabs or line ends.

## A1

| Form | Meaning |
|---|---|
| `48` | one byte |
| `:name` | the name stands for the present position |
| `>name` | x86-64: 4 bytes, lowest first: position of the name minus the position behind these 4 bytes |
| | RISC-V: the last 3 bytes of the instruction `jal`. The first one stands before it: `6f` jumps, `ef` calls |

A name ends at a space, tab or line end, is defined once and may be used before its definition. Space, tab and line end separate the forms.

## A2

One statement per line. Bytes, `:name` and, for every processor, the 4 bytes of `>name` as in A1 for x86-64, bytes also several per line. In addition:

- `"text"` writes the characters between the quotes. There is no escape character.
- An instruction with its operands, separated by spaces.

Registers are `t0` to `t7`, each with 64 bits. A number has up to 16 digits where 64 bits are allowed, otherwise up to 8 digits, read
as 32 bits with sign: `fffffff8` is -8. `a`, `b` are registers, `n` numbers.

| Instruction | Meaning |
|---|---|
| `set a n` | a = n, 64 bits |
| `copy a b` | a = b |
| `add a b`, `subtract a b`, `multiply a b` | a = a + b, a - b, a * b |
| `add_number a n` | a = a + n |
| `divide a b`, `remainder a b` | quotient toward zero, remainder with the sign of a |
| `and a b`, `or a b`, `xor a b` | bit by bit |
| `shift_left a b`, `shift_right a b` | shift by b, 0 to 3f, filled with zeros |
| `extend32 a` | the low 32 bits with sign |
| `equal a b`, `less a b`, `less_equal a b` | a = 1 if a == b, a < b, a <= b with sign, else 0 |
| `load8 a b n`, `load32 a b n`, `load64 a b n` | a = memory at b + n. 8 bits without, 32 bits with sign |
| `store8 a b n`, `store32 a b n`, `store64 a b n` | memory at b + n = low bits of a |
| `address a name` | a = address of the name |
| `jump name` | |
| `jump_equal a b name`, `jump_not_equal`, `jump_less`, `jump_less_equal` | jump if a == b, a /= b, a < b, a <= b with sign |
| `jump_is a n name`, `jump_is_not a n name` | jump if a == n, a /= n |
| `jump_outside a b name`, `jump_outside_number a n name` | jump unless 0 <= a < b, or 0 <= a < n. b and n are not negative. The name stands before instructions that end the program |
| `call name`, `call_address a`, `return` | |
| `jump_address a` | on RISC-V to the next multiple of 4, so an address behind a text is allowed |
| `push a`, `pop a` | 8 bytes on the stack, which grows downwards |
| `stack_to a`, `stack_from a` | a = stack pointer, stack pointer = a |
| `reserve n`, `drop n` | stack pointer minus n, plus n |
| `zeros n` | n bytes 0 |

A2 has no macros, constants, expressions or included files.

The language is the same for every processor, so a text without bytes as instructions, such as the output of F0 and F1, can be translated for each.

On x86-64, `t0` to `t7` are `r8` to `r15`. `divide`, `remainder`, shifts and comparisons change `rax`, `rcx` and `rdx`. Instructions
that A2 does not know, such as those for page tables, are written as bytes.

On RISC-V with 64 bits (RV64IM), `t0` to `t7` are `x18` to `x25`. The other instructions change `x1` and `x5` only. Instructions and names stand at multiples
of 4, and A2 inserts zeros before them. Jumps and calls reach 1 MB in both directions, beyond that is an error. Division by zero gives -1 as quotient
and `a` as remainder, where x86-64 stops the program.
