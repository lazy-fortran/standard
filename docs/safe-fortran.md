# Safe Fortran

Safe Fortran is standard Fortran in which every memory error and data race is excluded: by proof, by a check while the
program runs, or by a marked place that a person has judged. It is a subset, not a dialect. Every program in it is an
ordinary Fortran program with the same meaning, and any compiler builds it. Contracts and markers are comments.

## Rules

A program is safe if each of these holds for every execution.

| Rule | Without it |
|---|---|
| a variable has a value before it is read | result depends on old memory |
| an allocatable array is allocated when used and not allocated twice | crash |
| an index is inside its array, a substring inside its text | other data is changed |
| a variable changed through one dummy argument is not used through another or as a module variable during the call | result depends on the compiler |
| a pointer has a living target, which is freed once | crash, changed data |
| parallel iterations do not write the same element | result depends on chance |
| integer arithmetic stays in its range | wrong size or index |
| an error status is read | failure passes unnoticed |

The Fortran standard already demands most of them of the programmer. Safe Fortran makes them checkable. The
[analysis](https://github.com/lazy-fortran/fortfront/blob/old-compiler/docs/architecture/SAFETY_ANALYSIS.md) describes the method, the message codes
and the comparison with Rust and Go.

## Levels

| Level | Demands | Checked by | For |
|---|---|---|---|
| standard | valid Fortran | any compiler | foreign and old code |
| checked | no certain violation | `fo lint`, the default | libraries and applications |
| strict | every rule proven for every site, otherwise the site is marked | `fo lint --strict`, [not complete yet](#state) | code others rely on: compilers and kernel in [Core](core.md), later the base libraries |

Strict code has no `goto`, `entry` or alternate return, because the analysis cannot follow them. [Core](core.md) is the
natural language for this level: it has neither pointers nor calls to C and frees its memory by rule.

At the levels *standard* and *checked*, the run-time checks of the compiler, such as `gfortran -fcheck=all`, remain necessary in tests.

## Unsafe places

```fortran
!$fo unsafe(pointer): the list is owned by this module and freed in close_list
```

The kinds are `pointer`, `global` for module variables that several procedures change, `omp` for parallel regions, and `ffi` for
everything outside of Fortran. The reason is mandatory. `fo lint --unsafe-inventory` counts the places.

**C and assembly are always unsafe.** There is no safe subset of C here. Calls to C stand in modules named `*_ffi` with the marker `ffi`,
and one wrapper module gives the rest of the program a Fortran interface whose contract states what the foreign code expects.

## Contracts

```fortran
subroutine solve(m, lda, a, info)
  !$fo require(lda >= max(1, m))
  !$fo ensure(info >= 0)
```

| Directive | Meaning |
|---|---|
| `!$fo require(expression)` | true at every call. Checked at the calls, assumed inside |
| `!$fo ensure(expression)` | true at every return. Checked inside, assumed after the call |
| `!$fo invariant(expression)` | true at this statement in every pass of a loop |
| `!$fo assume(expression)` | assumed without proof. `fo lint --guard` reports every new one |
| `!$fo must_use(argument)` | the caller has to read this status |

Expressions use integers, `size`, `min`, `max`, comparisons and logical operators. The analysis decides simple ones, the solver z3 the others.
A contract that neither decides is reported and never counted as proven.

A proven contract holds for all inputs and replaces the tests of the same statement: refused arguments, sizes, index ranges,
states. Tests remain for everything a contract does not state:

| Question | Evidence |
|---|---|
| can this call break memory or a stated condition? | strict level and contracts |
| is a formula transformed correctly? | derivation with [Synthesis](lfortran-synthesis.md) or fortsym |
| is the stated condition the intended one? | reading, tests against an independent result |
| does a method converge, does a model describe nature? | tests, convergence studies, measurements |
| does compiled code do what the source says? | independent compilers with equal output |

Directives are comments and work in every Fortran. The [Synthesis](lfortran-synthesis.md) proposal has contracts as statements with `requires` and `ensures`. Both mean
the same where they overlap.

## State

| Part | State |
|---|---|
| analysis, contracts, markers, level *checked* | in use |
| level *strict* | first version, incomplete. An index, substring or product about which the analysis knows nothing is not reported yet ([issue](https://github.com/lazy-fortran/fortfront/issues/3175)), so passing is no proof. Many possible findings in larger programs are false alarms |
| the same analysis on the new front end, every place either proven or reported | planned in [fortcheck](https://github.com/lazy-fortran/fortcheck/blob/main/PLAN.md) |
| run-time check by ffc where a proof is missing | planned |
| proof that the analysis itself is right | none |
