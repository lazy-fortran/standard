# Fortrust

**Status:** an experiment on paper from December 2026, not planned. Our code stays standard Fortran, and the checks from step 1 work on it in
[fortcheck](https://github.com/lazy-fortran/fortcheck). Fortrust would extend [LFortran Infer](lfortran-infer.md) and give [Safe Fortran](safe-fortran.md) the force of a language.

Fortrust is Fortran in which the compiler excludes memory errors, data races and forgotten errors. It has traits, variants and error values, and no
lifetimes, no reference types and no garbage collector.

## Main idea

Fortran already has the ownership model of Rust. It states the rules and leaves them to the programmer.

| Rust | Fortran | Checked by compilers today |
|---|---|---|
| `Box<T>`, `Vec<T>`: one owner, freed at the end of the scope | `allocatable` | freeing |
| move | `move_alloc` | no |
| `&T`, `&mut T` as arguments | `intent(in)`, `intent(inout)` | `intent` |
| no `&mut` beside another reference | a changed argument must not be used under another name | no |
| `Option<T>` | `allocatable`, `optional` | no |
| borrow for a few statements | `associate` | no |
| `Fn` argument | internal procedure as argument | interface |
| `Send`, `Sync`, rayon | `do concurrent` with `local`, `shared`, `reduce` | no |

Rust needs lifetimes because a reference can be returned and stored. A Fortran argument cannot, unless a `pointer` is involved. Without `pointer`, a
borrow ends with the call or the `associate` block, and nothing has to be annotated. [Second-class references](https://borretti.me/article/second-class-references/)
is the name of this model, and Hylo and Ada have forms of it.

**Our code fits already.** 33 of our 57 Fortran projects declare no pointer in `src/`. Of the other 24, fortsym has nearly half of all pointers, most of them to
one arena.

## Place among the languages

```text
Fortran 2023  →  2028 draft  →  LFortran Standard  →  LFortran Infer  →  Fortrust
```

| Language | Adds |
|---|---|
| Fortran 2028 draft | templates |
| LFortran Standard | sane defaults, stricter rules, templates in braces |
| LFortran Infer | `:=`, scripts without `program`, arrays that take a new shape |
| Fortrust | safety rules, variants, errors, traits, contracts, `unsafe` |

Fortrust takes over both layers:

| Taken over | Effect in Fortrust |
|---|---|
| `real` and `1.0` have 8 bytes, `integer` has 4, `dp` is known | `x = 0.1` has full precision without a suffix |
| `intent(in)` where no intent is given | a procedure changes only what it announces |
| no implicit types, interfaces or conversions of arguments | every call is checked, which the safety rules need |
| indices checked | in every build. `--fast` removes only checks that are proven unnecessary |
| templates in braces, declarations between statements | the same braces as for traits |
| `x := expr` declares `x` | everywhere, see [Short programs](#short-programs) |
| bare statements are a program | everywhere |
| `x = expr` declares an unknown `x` | only in scripts and interactive use |
| `a = [a, x]` gives `a` a new shape | everywhere. Rules 2 and 3 exclude that something still uses the old memory |

A valid program of LFortran Infer that also keeps the [safety rules](#rules-without-new-syntax) is a Fortrust program with the same meaning.

The 8-byte `real` changes the meaning compared with ISO Fortran. The translator to Fortran 2018 therefore writes every kind. In nine of our projects, 38 of about 37,000 `real`
declarations have no kind.

## Evidence

Fourteen small programs, one error each, in Fortran and Rust (December 2026, gfortran 16.2, rustc 1.100, fortcheck of 28 December):

| Error | gfortran | fortcheck | rustc |
|---|---|---|---|
| value given on one way only | - | strict | rejected |
| allocated on one way only | - | strict | rejected |
| pointer used after its target is freed | - | reported | rejected |
| pointer to a local variable returned | warning | reported | rejected |
| array used after `move_alloc` | - | reported | rejected |
| `call push(l, l%item(1))`, and `push` moves `l%item` | - | reported | rejected |
| argument is a module variable that the procedure frees | - | reported | rejected |
| pointer stored in a component, target freed | - | only "pointer" | rejected |
| type with `final` copied, freed twice | - | reported | rejected |
| OpenMP loop reads what another iteration writes | - | reported | rejected |
| `x(1:5)` changed, `x(k:k+4)` read in one call | - | strict | rejected |
| one variant forgotten in `select case` | warning | strict | rejected |
| status never read before the program ends | - | reported | warning |
| integer overflow | - | strict | stops in debug builds |

*Reported* is the default level of fortcheck, *strict* its level for unproven places. fortcheck names the error in 13 of 14, 8 of them by default. Before step 1 of
the [order of work](#order-of-work) it was 7. For the pointer in a component, *strict* demands a marker with a reason. rustc rejects 12.

Two further results matter for the design:

- `v%push(v%items(3))` with the vector of fortstd reads freed memory when the vector grows. The program printed -1838820433 instead of 3. fortcheck
  reports it. No call of this form was found in our sources.
- *strict* lists many places in code that was not written for it: 9,543 in the 18,000 lines of FortFront, 8,954 of them without integer overflow.

## Language

### Rules without new syntax

A Fortrust file is LFortran Infer that keeps these rules. They are simple and fixed, so every compiler accepts the same programs.

1. A variable has a value, and an allocatable is allocated, on every way to its use. `if (allocated(x))` counts as evidence.
2. A variable that a call or an `associate` block may change is not reachable there under a second name. Module variables count. `(x)` passes a copy.
   If only the indices decide, as for `x(1:5)` and `x(k:k+4)`, the program compares them once before the call.
3. An `associate` name freezes the memory of its variable until the end of the block.
4. `pointer`, `target`, `c_ptr` and calls to C stand only in [unsafe](#unsafe-code) code. Pointers to procedures of modules are free.
5. A type with `final` is not copied by `=`. It moves with `move_alloc`.
6. An iteration of `do concurrent` writes only its own elements, its `local` variables and `reduce` variables. OpenMP is unsafe.
7. `integer :: n = 0` in a procedure needs the word `save`.
8. Index and integer overflow stop the program in every build. The check is left out where it is proven unnecessary.

Rules 1 to 7 decide while translating, except for the comparison in rule 2. A program that keeps them, declares its
variables, and gives the kind of every real number and the intent of every argument means the same in every Fortran compiler.

### Short programs

This is a complete program:

```fortran
try x := read_grid('grid.txt')
mean := sum(x)/size(x)
do i := 1, size(x)
  if (x(i) > 2*mean) print *, i, x(i)
end do
```

- `:=` declares a variable with the type of the right side. In a module, an unknown name with `=` stays an error, so a typing mistake never creates a variable.
- `do i := 1, n` declares `i` for the loop alone. `stat := e` declares the error variable of a call: `x := read_grid(path, stat := e)`. Both are new compared with LFortran Infer.
- `name := variable` works for every argument with `intent(out)` and for the results of statements: `open (newunit := u, file=path, iostat := code)`.
- Arguments, results and components always have written types. So a reader sees every interface, and each procedure is translated alone.
- A variable or import that nothing uses is an error, as in Go. Interactive use does not demand it.
- An error that reaches the end of a script is printed with its place, and the program ends with a status other than 0.
- `fo run file` translates and starts a program in one step.

### Variants

The enumeration type of Fortran 2023 gets values:

```fortran
enumeration type :: shape
  enumerator :: circle(radius), box(width, height), empty
  real :: radius, width, height
end enumeration type

select case (s)
case (circle(r))
  area = pi*r**2
case (box(w, h))
  area = w*h
case (empty)
  area = 0
end select
```

A `select case` over an enumeration type names every enumerator or has `case default`. `r`, `w` and `h` are names as in `associate`. A value can only be read in the
case that has it. 184 of our source files select by a component named `kind`, 444 times in all. These are the candidates.

### Errors

```fortran
enumeration type :: grid_error
  enumerator :: missing(path), bad_line(number)
  character(len=:), allocatable :: path
  integer :: number
end enumeration type

function read_grid(path) result(x) error(grid_error)
  ...
  if (n < 1) error return bad_line(3)
```

The caller passes the error on or looks at it:

```fortran
try x = read_grid(path)                ! returns the same error to the caller

x = read_grid(path, stat=e)            ! type(grid_error), allocatable :: e
if (allocated(e)) then
  select case (e)
  case (missing(name))
    ...
```

- `error(...)` stands beside `result(...)`, and `error return` beside `error stop`. The first ends a procedure with an expected failure, the second a program with a bug.
- `stat=` is the word that `allocate` uses. An error that is not allocated means success, so no type `Result` is needed.
- A call without `try` and without `stat=` is rejected. So is the use of `x` before `e` was checked. Go permits both mistakes.
- `try` stands at the beginning of the statement, so every way out of a procedure is visible.
- If the error types differ, `try` wraps the inner error when exactly one enumerator of the outer type takes it, for example `grid(cause)`. Otherwise the caller uses `stat=`.

Translated by hand to Fortran 2018, a program with both forms gives the right output with gfortran, Flang and LFortran. The way without an error costs
3.5 ns per call, against 3.4 ns with an integer status. fo alone has 736 lines that only pass a status on.

### Traits

The syntax is that of [Traits for Fortran](https://github.com/difference-scheme/Traits-for-Fortran), reduced to what containers and algorithms need:

```fortran
abstract interface :: ordered
  function less(a, b) result(r)
    pass, intent(in) :: a
    type(itself), intent(in) :: b
    logical :: r
  end function less
end interface ordered

subroutine sort{ordered :: T}(x)
  type(T), intent(inout) :: x(:)
```

| Taken | Left out at first |
|---|---|
| traits with procedures and operators, `itself` | associated types, traits as parameters |
| `implements`, only in the module of the trait or of the type | implementations for all types with a property |
| `{T}` for procedures and types, chosen from the arguments | generic methods, structural conformance |
| `class(ordered)` for a choice while the program runs | new forms of inheritance |

Generic code may copy a `T`, so a type with `final` is not accepted for it. `{ordered, moved :: T}` accepts such types and permits only `move_alloc`.

A generic body is checked once against its traits, never again for each type. The templates of the 2028 draft stay valid and share the mechanism in
the compiler. New code uses traits.

### Contracts

Yes, contracts belong in, as a small core. Rust lacks them, and they carry knowledge across a call, which removes checks inside loops.

```fortran
subroutine axpy(a, x, y)
  real, intent(in) :: a, x(:)
  real, intent(inout) :: y(:)
  require (size(x) == size(y))
```

- `require`, `ensure` and `invariant` mean the same as the comments `!$fo require(...)` of Safe Fortran, which stay for ordinary Fortran.
- A condition that is disproved is an error. One that is proven costs nothing. Any other is checked while the program runs. It is never silently assumed.
- **A prover never decides whether a program is valid.** It only removes checks. A better prover makes programs faster and never changes the language.
- `ensure` may use `old(n)`, the value at entry, since containers need it.
- A condition may call `pure` functions, so a slow and plain version of an algorithm can be the contract of the fast one. Test builds run it.
- A type can have an `invariant`. It holds whenever a procedure of its module returns, and callers rely on it:

  ```fortran
  type :: list
    private
    integer, allocatable :: item(:)
    integer :: n = 0
    invariant (allocated(item) .and. n >= 0 .and. n <= size(item))
  end type list
  ```

- Procedures of a trait have contracts too. Every implementation has to keep them.
- `assume` is unsafe. Quantifiers, proofs of termination and symbolic derivation stay in [Synthesis](lfortran-synthesis.md).

**Comparison with Rattle.** [Rattle](https://github.com/anthropics/rattle), a research preview of Anthropic from 17 December 2026, is Rust with proofs down to the machine code.
Contracts by reference function, invariants of types and contracts of traits follow it.

| | Rattle | Fortrust |
|---|---|---|
| unproven index or overflow | the verified build fails | checked while the program runs |
| build without proofs | safe code can corrupt memory | all checks stay |
| contracts and proofs | in AnTT, a second language with dependent types | conditions in Fortran, no written proofs |
| lines of proof for each line of code in its large examples | 1.8 to 8.1, without specifications | 0 |
| guarantee | the whole specification, on a model of x86-64 Linux | memory, races and errors, contracts where proven or checked |

### Unsafe code

```fortran
unsafe ('the window owns this memory until close_window')
  call c_f_pointer(address, pixels, [width, height])
end unsafe
```

The reason is mandatory. `fo` lists all such places. Pointer components are allowed in types whose module has private components and an unsafe block that uses them.

## Left out

| From | Left out | Instead |
|---|---|---|
| Rust | lifetimes, `&`, `Box`, `Rc`, `RefCell` | arguments, `associate`, `allocatable` |
| Rust | `Option`, `Result`, `unwrap` | `allocated`, `error(...)`, `try` |
| Rust | macros, `derive` | `==` and copying work for every type without `final`, once defined in the language |
| Rust | `async`, closures that outlive their scope | `do concurrent`, internal procedures |
| Rust | overflow that wraps in release builds | a stop, and named functions that wrap |
| Rattle | a proof language, linear types, a verified compiler | contracts with checks, `final`, several compilers with equal output |
| Go | `nil`, errors that can be ignored, garbage collector | rules 1 and 4, `try` |

From Go come `:=`, the short definition, one format, fast translation, errors that are plain values and no unused names.

**Candidates:** tasks and channels as in Go. A task gets its arguments as values or by `move_alloc`, so rules 1 to 6 already exclude races. They start as a library in fortstd.

**Limit for size:** the additions to LFortran Infer are variants, errors, traits, contracts and `unsafe`. A sixth needs a program of ours that cannot be written well without it.

## Costs

- **Graphs and arenas.** Shared nodes become numbers in an array. A stale number then finds the wrong element without a memory error. Numbers with a
  generation, as in `handle_table_t` of fortstd, detect this.
- **No returned references.** `map%at(key)` returns a copy, or the caller passes a procedure. If copies turn out to be slow, a function may return a part
  of its argument for use inside one statement or `associate`. This is the first candidate for a later addition.
- **Effects in interfaces.** Rule 2 needs to know which module variables a procedure changes. The module interface must carry this. A procedure called through an argument or
  a trait may change no module variable unless its interface says so. This is the least tested part of the proposal.

## Place in the toolchain

| Project | Part |
|---|---|
| standard | this definition, as a dialect of `lfortran_infer()` in `fortran_languages.f90`, chosen by `!$fo language(fortrust)` |
| FortFront | syntax, traits, variants, and rules 1 to 7, because a compiler has to reject what breaks them |
| fortcheck | proofs for indices, overflow and contracts |
| ffc | translation, checks while the program runs |
| translator to Fortran 2018 | Fortrust for gfortran, Flang and LFortran. It uses the printer that FortFront plans |

This moves the analysis of values and aliasing (`value_flow`, `effects`, `aliasing`, 3,200 lines) from fortcheck to FortFront. FortFront, ffc and F1 stay in F1, so the
chain from machine code does not depend on Fortrust.

## Order of work

Each step is useful without the next.

1. **Rules on ordinary Fortran.** Done in fortcheck: type-bound procedures, sections, iterations of parallel loops, `final`, variants, overflow. A pointer in a
   component keeps its marker, because safe Fortrust has no pointers.
2. **Trial.** Convert fortstd and one program of more than 3,000 lines to rules 1 to 8. Count changed lines, copies and unsafe places. **Stop here if more than 2 % of the
   lines need an unsafe place or time grows by more than 10 %.**
3. **Errors and variants**, translated to Fortran 2018. First user: the 736 lines in fo.
4. **Contracts** as statements, with checks in ffc.
5. **Traits**, after the templates in ffc and once the syntax upstream is settled. The [prototype in LFortran](https://github.com/lfortran/lfortran/pull/14331) is an open draft.

No public claim to be as safe as Rust before the [conditions of Safe Fortran](https://github.com/lazy-fortran/fo/issues/479) hold.

## Decisions

| Question | Recommendation | Reason |
|---|---|---|
| Language or only checks? | language, with rules that also hold for ordinary Fortran | errors and variants cannot be comments |
| Unproven index or contract | check while the program runs | rejecting it, as *strict* does, makes the prover part of the language |
| `require` | keep the word | the 2028 draft has `require name{...}` for templates. The parenthesis separates them, but one word has two meanings |
| Declaration by `x = expr` | only in scripts and interactive use | in modules a typing mistake would create a variable |
| Name | Fortrust | search for trademarks before a release |
