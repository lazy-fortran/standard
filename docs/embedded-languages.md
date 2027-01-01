# Embedded languages

Libraries of Lazy Fortran in which ordinary Fortran expressions and calls describe something else: a grammar, a formula, a circuit, an
equation, an interface. Every such program is standard Fortran and needs no grammar of its own. This page defines what it means. The linked
documents of the projects have the details.

| Project | Describes | Form | Result | Details |
|---|---|---|---|---|
| [fortgram](#fortgram) | grammars of programming languages | operators on `grammar` | another grammar | [README](https://github.com/lazy-fortran/fortgram#readme) |
| [fortsym](#fortsym) | formulas | operators and functions on `expr_t` | derivatives, decisions, Fortran and CUDA source | [guide](https://lazy-fortran.github.io/fortsym/page/user/index.html) |
| [FortHDL](#forthdl) | digital circuits | operators on `signal`, components as types | simulation, Verilog | [README](https://github.com/lazy-fortran/forthdl#readme), [design](https://github.com/lazy-fortran/forthdl/blob/main/doc/design.md) |
| [FortFEM](#fortfem) | weak forms of differential equations | operators on `form_expr_t` | matrices, solution | [guide](https://lazy-fortran.github.io/fortfem/page/user/index.html) |
| [FortUI](#fortui) | user interfaces | calls inside a frame procedure | window, terminal, web page | [guide](https://github.com/lazy-fortran/fortui/blob/main/docs/GUIDE.md) |

Types for numbers, texts and labelled arrays with operators of their own are not listed, because their expressions have a value and describe nothing
further. [Subsets, directives and text formats](#subsets-directives-and-text-formats) are no embedded languages and stand at the end.

Operators keep the precedence of Fortran whatever they mean. From strong to weak: `**`, then `*` `/`, then `+` `-` (also as a sign), `//`, comparisons,
`.not.`, `.and.`, `.or.`, `.eqv.` `.neqv.`, and last defined operators between two operands such as `.only.`.

## fortgram

An expression of type `grammar` denotes the list of all ways to read each syntax rule, in the notation of the Fortran standard.
State: in work, Fortran is the only language described so far.

```fortran
use fortgram, only: grammar, operator(-), operator(.only.)
use fortran_languages, only: fortran
type(grammar) :: core

core = fortran(2018) - 'POINTER image-selector' .only. ['loop-control = WHILE ( scalar-logical-expr )']
```

`core` is Fortran 2018 without pointers and coindexed objects, in which `do while` is the only loop with a control. `-` comes before `.only.`.

| Expression | Meaning |
|---|---|
| `fortran(2018)` | rules of this edition, from [`fortran_languages`](../src/fortran_languages.f90) of this repository |
| `g + lines`, `g + h` | the ways of both |
| `g - 'name WORD'` | `g` without these rules, words and signs, without what needs them and what nothing needs any more. An optional part that needs them is dropped alone |
| `g - lines` | `g` without exactly these ways, and without what then has no way left or is not needed any more |
| `g .only. lines` | the rules named in `lines` are read in these ways only |

- **Combination:** a grammar is always the left operand. `lines` is an array of texts `'rule = text'`. A single text is allowed only behind `-` and then lists names.
- **Evaluation:** each operator makes a new grammar at once. Removing or restricting what does not exist stops the program.
- **Result:** a value that `check` tests, `changes` compares and FortFront turns into the table of its parser.
- **Limits:** syntax only, no constraints. An array constructor such as `[character(len=60) :: ...]` cuts longer lines without a message.

## fortsym

An expression of type `expr_t` denotes a formula, stored as a tree with exact numbers.

```fortran
use fortsym
type(expr_t) :: x, y, f

call symbols('x y', x, y)
f = sin(x*y)**2 + rat(1, 3)*x
write (*, '(a)') kernel('f_and_slope', [f, diff(f, x)], args=[x, y], outputs='f dfdx')
```

This prints a pure subroutine `f_and_slope(x, y, f, dfdx)` that computes `sin(x*y)` once for both results.

| Expression | Meaning |
|---|---|
| `call symbols('x y', x, y)`, `sym('x')`, `x = 'x'` | symbol. Equal names are the same symbol. `x = 'a+b'` is one symbol with this name |
| `num(2)`, `rat(1, 3)` | exact numbers |
| `+` `-` `*` `/` `**`, `sin`, `exp`, `sqrt`, ... | formula. Only exact numbers are calculated: `2*3*x` is `6*x`, but `x - x` stays a sum |
| `a == b`, `a /= b` | `logical`: same structure. `(x + 1)**2 == x**2 + 2*x + 1` is false |
| `zero_test(a - b)` | decision about the value: zero, not zero or unknown |
| `equal(a, b)`, `less(a, b)` | equation and inequality as formulas |
| `diff(f, x)`, `subs(f, x, a)` | derivative, `x` replaced by `a` |

- **Combination:** formulas, default integers and `real64` numbers on either side, elementwise for arrays. Formulas have no `<`, and `==` takes no number.
- **Evaluation:** operators build the tree. Mathematics happens in calls such as `diff`, `simplify` and `zero_test`.
- **Result:** formulas, text, LaTeX, or source that needs no fortsym.
- **Limits:** Fortran evaluates its own constants first, so `x**(1/2)` is `x**0`. Write `x**rat(1, 2)`. `0.1d0*x` keeps the rounded number, `rat(1, 10)*x` the exact one
  ([more](https://lazy-fortran.github.io/fortsym/page/user/gotchas.html)). Symbols without an explicit arena, the store of the trees, belong to one thread.

## FortHDL

A `signal` denotes 1 to 64 wires of the circuit that is under construction. Operators add gates.

```fortran
use forthdl
type(signal) :: a, b
type(register) :: s
type(circuit) :: c

call begin_circuit('mean')
a = input('a', 8)
b = input('b', 8)
s = register('s', 9)
s%next = extend(a, 9) + extend(b, 9)
call output('mean', s%bits(8, 1))
call end_circuit(c)
call write_verilog(c, 'mean.v')
```

One clock cycle after `a` = 200 and `b` = 100, `mean` is 150.

| Expression | Meaning |
|---|---|
| `input('a', 8)`, `register('s', 9)`, `wire('w', 8)` | named source, store that changes at the clock edge, value used before it is known |
| `a + b`, `a - b` | sum and difference modulo 2^width |
| `.and.` `.or.` `.neqv.` `.not.` | logic on every bit |
| `a == b`, `a < b` | `signal` of 1 bit. Comparison without sign, with sign for `signed(a) < signed(b)` |
| `a//b`, `a%bits(7, 0)` | joined and selected bits |
| `merge(a, b, condition)` | selection. Both values always exist |
| `s%next = a`, `w%value = a` | connects hardware, once for each register or wire |
| `a = b` for signals | `a` now stands for what `b` stands for, no hardware |
| `type, extends(component)` with `build` | part of a circuit, its ports are its components. `place` builds it |

- **Combination:** equal widths. A default integer is allowed on the right of `+`, `-` and comparisons and as one of the values of `merge`, and takes the width of the other operand.
  There is no `*`, and `if (a == b)` does not compile, because the result is a signal. `if` and `do` of Fortran decide which hardware is built.
- **Evaluation:** calls and operators build the circuit between `begin_circuit` and `end_circuit`. The first mistake stops the program at its line.
- **Result:** simulation step by step with `interpreter`, a Fortran module for fast simulation, or Verilog.
- **Limits:** one circuit at a time, one clock, a synchronous reset, one write port per memory.

## FortFEM

An expression of type `form_expr_t` denotes an integral over the domain with one trial function u and one test function v. An equation of two such
forms is a boundary value problem. State: research code, [incomplete](#limits-of-solve).

```fortran
use fortfem_core, only: mesh_t, function_space_t, dirichlet_bc_t, unit_square_mesh
use fortfem_feec
use fortfem_kinds, only: dp
type(mesh_t) :: mesh
type(function_space_t) :: Vh
type(trial_function_t) :: u
type(test_function_t) :: v
type(function_t) :: f, uh
type(dirichlet_bc_t) :: bc
type(form_expr_t) :: a, L

mesh = unit_square_mesh(20)
Vh = function_space(mesh, 'Lagrange', 1)
u = trial_function(Vh)
v = test_function(Vh)
f = constant(1.0_dp)
a = inner(grad(u), grad(v))*dx + 10.0_dp*inner(u, v)*dx
L = f*v*dx
bc = dirichlet_bc(Vh, 0.0_dp)
uh = function(Vh)
call solve(a == L, uh, bc)
```

`uh` approximates the solution of −Δu + 10u = 1 on the unit square with u = 0 on the boundary. Its largest value is 0.0468.

| Expression | Meaning |
|---|---|
| `trial_function(Vh)`, `test_function(Vh)` | u and v. Forms keep this role, not the name of the variable |
| `grad(u)`, `curl(w)`, `div(w)` | derivative of a trial or test function, `curl` and `div` for vector functions |
| `inner(p, q)` | pointwise product of a trial and a test expression, or of a vector source and a vector test function |
| `f*v` | source: a function made by `constant` times a test function, in this order |
| `c*form`, `form*c` | multiple, `c` of type `real(dp)` |
| `k*form` | coefficient `k` with one value per cell, for vector functions |
| `form*dx` | integral over the domain |
| `a + b` | sum of two forms, both with `dx` or both without |
| `a == L` | equation of type `form_equation_t`, no comparison |

- **Combination:** there is no `-` and no `/`. A difference is `a + (-1.0_dp)*b`. `u*v` does not compile, the product is `inner(u, v)`.
- **Evaluation:** operators record the form. `solve` or a procedure such as `compile_vector_form_csc` checks and assembles it. A form can therefore compile and then
  be rejected, such as one without `dx`.
- **Result:** coefficients of the solution in `uh%values`, or a matrix.

### Limits of solve

For scalar equations, `solve` uses the form only with Lagrange elements of degree 1 on triangles. With degree 2 or on quadrilaterals it reads only whether the left side
contains `grad`, and then solves −Δu = 1 whatever the coefficients and the right side are. A term with one value per cell, such as `k*inner(u, v)*dx`, is left out of a
scalar equation without a message.

## FortUI

A call such as `button` inside the frame procedure denotes one control of the interface. The order of the calls is the layout.
State: experimental, names can change.

```fortran
subroutine settings()
    call text('Settings', style=UI_TITLE)
    call row_begin(8.0)
    if (button('save', 'Save')) call save_document()
    if (slider('volume', 0, 100, volume)) call volume_changed()
    call row_end()
    do k = 1, size(enabled)
        if (checkbox('option', enabled(k), 'Option '//ui_str(k), key=k)) call preferences_changed()
    end do
end subroutine settings
```

`call ui_init('auto', 900, 640, 'Settings')` and `call ui_run(settings)` show it. `ui_init` by name is in `fortui_backends`, all other names are in `fortui`.

| Call | Meaning |
|---|---|
| `text(...)` | output |
| `button(id, label)` | control. True in the one frame after it was pressed |
| `slider(id, low, high, value)`, `checkbox(id, value, label)` | control for a variable of the program. True if the user has just changed it |
| `row_begin` ... `row_end`, `column_begin` ... `column_end` | arrangement of the controls between them |
| `id`, `key=k` | identity of the control from frame to frame. `key` tells controls with the same `id` apart |

- **Combination:** ordinary `if`, `do` and procedures. A pair of `begin` and `end` has to be closed in the same frame. A second control with the same identity is left out.
- **Evaluation:** in every frame from the start. Values stay in variables of the program, focus and scrolling in FortUI.
- **Result:** the same program runs in a window, a terminal, a browser and, for tests, without a screen.
- **Limits:** no operators and no value for a control, so an interface cannot be stored or combined as an expression. In a browser, `ui_run` returns at once, so the variables have to live in a module.

## Common conventions

| Convention | Followed by |
|---|---|
| a name for the result is a text beside the Fortran variable: `symbols('x', x)`, `input('a', 8)`, `button('save', ...)` | fortsym, FortHDL, FortUI |
| operators only build, a later call computes or writes | fortsym, FortHDL, FortFEM |
| Fortran rejects wrong combinations of types, the library all other mistakes while the program runs | all |
| loops and conditions of Fortran generate the description | all |
| generated source starts with `Generated by NAME. Do not edit.` | fortsym, FortHDL |

## Differences

| | fortgram | fortsym | FortHDL | FortFEM |
|---|---|---|---|---|
| `a + b` | ways of both | sum | sum modulo 2^width | sum of integrals |
| `a - b` | remove `b` and what needs it | difference | difference modulo 2^width | missing |
| `a == b` | missing | `logical`, same structure | signal of 1 bit | equation to solve |
| integer as operand | no | both sides | right side | no, only `real(dp)` |
| new name | rule in a text | `symbols`, `sym`, `x = 'x'` | `input`, `register`, `wire` | none, u and v are fixed |
| text on the right | rules or names | `x = 'x'` makes a symbol, no operator takes a text | no | no |
| mistake | stops at the operator | result of the call, or stop | stops at the operator, or is collected | stops in `solve`, or status |
| state outside the variables | none | current arena | circuit under construction | none |
| names of types | `grammar` | `expr_t` | `signal` | `form_expr_t` |

## Subsets, directives and text formats

These describe something too, but not through types and operators of Fortran.

| Form | Read by | Kind | Defined in |
|---|---|---|---|
| kernel program | fortgen | subset of Fortran | [below](#kernel-programs) |
| procedure to differentiate | fortad | subset of Fortran, no types, operators or directives of its own | [supported Fortran](https://lazy-fortran.github.io/fortad/page/user/support.html) |
| `!$fo require(...)`, `ensure`, `invariant`, `assume`, `must_use`, `unsafe` | FortFront, fortcheck | comment directives | [Safe Fortran](safe-fortran.md#contracts) |
| `!$fo language(2008)` | FortFront, ffc | comment directive in the first line | [FortFront](https://github.com/lazy-fortran/fortfront#readme) |
| derivative rule `'deos($1, $2)'` | fortad | template in a text | [derivative rules](https://lazy-fortran.github.io/fortad/page/user/library.html) |
| template with `instantiate` | fortplate | Fortran 2028 | [fortplate](https://github.com/lazy-fortran/fortplate#readme) |
| kernel IR | fortgen | text format | [Kernel IR v1](https://lazy-fortran.github.io/fortgen/page/user/reference/kernel-ir-v1.html) |
| intermediate representation of the compilers | fortback | text format | [fortback](https://github.com/lazy-fortran/fortback/blob/main/docs/ir.md) |

### Kernel programs

A kernel program is a module of procedures that advance one particle, cell or sample. Compiled as it is, it gives the reference result. fortgen turns it into Fortran for a block
of vector lanes and into C++ for CUDA or Metal.

```fortran
pure subroutine push(x, v, t, wall)
    real(sp), intent(inout) :: x, v
    real(sp), intent(in) :: t, wall
    x = x + t*v
    if (x > wall) then
        x = 2.0_sp*wall - x
        v = -v
    end if
end subroutine push
```

With `t` and `wall` as `uniform` arguments, which all lanes share, the lanes version has the arguments `x(lanes)`, `v(lanes)`, `t`, `wall`, and the branch becomes a selection.

- **Combination:** the [list of accepted elements](https://lazy-fortran.github.io/fortgen/page/user/reference/kernel-programs.html). Anything else is an error with its line.
- **Evaluation:** `parse_program`, `flatten_program` and `emit_program_lanes` or `emit_program_device` run in a generator, before the program that uses the result is compiled.
- **Limits:** loops have step 1, powers positive constant exponents. A loop without a counter is written `do while`. `.eqv.` and `.neqv.` are read as strong as `.or.`,
  weaker in Fortran, so they need brackets beside `.or.`.
