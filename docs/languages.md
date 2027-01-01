# Languages of Lazy Fortran

Every language that the projects of this organisation define, accept or generate, and what it builds on.
The linked definition is binding.

```text
A1  →  A2                                               assembly
F0  ⊂  F1  ⊂  Fortran 2008  →  2018  →  2023            standard Fortran
                                         │
                                         ├─ gnu                  forms of old programs
                                         │
                                     2028 draft
                                         │
                                     LFortran Standard           stricter rules, generics
                                         │
                                     LFortran Infer              inferred types
```

`⊂`: every program of the left language is one of the right language with the same meaning. `→` between editions: the next standard, which keeps nearly all of
the one before. F0 and F1 use nothing that is deleted or obsolescent, so their programs are valid in Fortran 2008, 2018 and 2023.

## Definitions

A1, A2, F0 and F1 each name a compiler and exactly the language that it accepts. They are defined beside the compiler.

| Language | Is | Defined in | Written in it |
|---|---|---|---|
| A1, A2 | assembly | [fortseed](https://github.com/lazy-fortran/fortseed/blob/main/docs/assembly.md) | A2, F0 |
| F0 | subset of Fortran that a compiler in assembly can translate | [fortseed](https://github.com/lazy-fortran/fortseed/blob/main/docs/f0.md) | first compilers of all languages: F1, C1, G1 … |
| F1 | F0 with records, texts, allocatable arrays | [ffc](https://github.com/lazy-fortran/ffc/blob/main/docs/f1.md) | ffc, FortFront |
| Fortran 1956 to 2023 | standards | ISO, ANSI and IBM documents, [syntax](../src/fortran_languages.f90) | programs, translated by [ffc](https://github.com/lazy-fortran/ffc/blob/main/docs/fortran.md#state) |
| Fortran 2028 | draft | J3/26-007r1, [syntax](../src/fortran_languages.f90) | templates, expanded by [fortplate](https://github.com/lazy-fortran/fortplate) |
| gnu | Fortran 2023 with common extensions | [gnu.md](gnu.md) | existing programs |
| LFortran Standard | stricter Fortran 2028 | [lfortran-standard.md](lfortran-standard.md) | programs |
| LFortran Infer | LFortran Standard with inferred types | [lfortran-infer.md](lfortran-infer.md) | scripts, notebooks |

C1, G1 and the first compilers of other languages follow the same rule in their [repositories](https://github.com/lazy-fortran/fortseed#languages).

**[Safe Fortran](safe-fortran.md)** is no further language but a property of a program: every memory error and data race is excluded. `fo lint --strict` checks it, not yet completely.

## Embedded languages

Some libraries give ordinary Fortran a meaning of its own through types, operators and calls, for example grammars, formulas and circuits. They are no languages of the table,
because their programs are standard Fortran. [embedded-languages.md](embedded-languages.md) defines them.

## Extensions

An extension adds to one language of the table and is not a language of its own.

| Extension | Added to | State | Defined in |
|---|---|---|---|
| traits, `{T}` generics of procedures | LFortran Standard | proposal | [traits-proposal.md](traits-proposal.md) |
| contracts for shape and rank, explicit broadcasting | LFortran Standard | proposal | [arrays-proposal.md](arrays-proposal.md) |
| Synthesis: symbolic derivation, contracts, proof obligations | LFortran Infer | proposal | [lfortran-synthesis.md](lfortran-synthesis.md) |
| interface signatures of modules | all with modules | proposal, no syntax | [module-interface-signatures.md](module-interface-signatures.md) |

## Rules

1. A subset takes its meaning from the ISO standard. Its document lists what is accepted and adds
   nothing.
2. A dialect or extension states each difference from the language it builds on.
3. Definition first: a compiler accepts new syntax after it is defined.
4. What a definition does not list is rejected.
