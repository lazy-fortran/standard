# Languages of Lazy Fortran

Every language that the projects of this organisation define, accept or generate, and what it builds on.
The linked definition is binding for the compilers.

```text
bytes
  └─ A1          bytes with labels
       └─ A2     assembly                        machine side, not Fortran
════════════════════════════════════════════════════════════════════════
Small  ⊂  Core  ⊂  Fortran 2008  →  Fortran 2018  →  Fortran 2023        standard Fortran
                                                          │
                                          Fortran 2028 working draft
                                                          │
                                          LFortran Standard   --std=lf   stricter rules, generics
                                                          │
                                          LFortran Infer      --infer    inferred types
                                                          │
                                          Synthesis           proposal   derivation and proofs
```

`⊂` means that every valid program of the left language is a valid program of the right one with the
same meaning. `→` is the next standard. It keeps nearly all of its predecessor: Fortran 2018 deletes the arithmetic `if`
and the `do` loop without `end do` or `continue`. Small and Core use nothing deleted or obsolescent, so their programs are valid
in Fortran 2008, 2018 and 2023. The older languages follow each other in the same way
from FORTRAN of 1956 on.

## Definitions

| Language | Kind | Builds on | Defined in | Translated by | Used for |
|---|---|---|---|---|---|
| seed format | bytes with comments | | [assembly.md](assembly.md#seed-format) | seed | A1 |
| A1 | bytes with labels | seed format | [assembly.md](assembly.md#a1) | A1 | A2 |
| A2 | assembly for x86-64 | A1 | [assembly.md](assembly.md#a2) | A2 | F0, hardware code, output of F0 and F1 |
| Small | subset of Fortran | Fortran 2008 to 2023 | [small.md](small.md) | F0, any Fortran compiler | F1 |
| Core | subset of Fortran | Small, Fortran 2008 to 2023 | [core.md](core.md) | F1, ffc, any Fortran compiler | kernel of FortOS, new ffc and FortFront |
| Fortran 1956 to 2023 | standard | predecessor | ISO, ANSI and IBM documents, [syntax](../src/fortran_languages.f90) | ffc, by [stages](https://github.com/lazy-fortran/ffc/blob/main/PLAN.md) | programs |
| gnu | dialect | Fortran 2023 | [gnu.md](gnu.md) | FortFront | checks of existing programs |
| Fortran 2028 | working draft | Fortran 2023 | J3/26-007r1, [syntax](../src/fortran_languages.f90) | templates by [fortplate](https://github.com/lazy-fortran/fortplate) | generic libraries |
| LFortran Standard | stricter dialect | Fortran 2028 | [lfortran-standard.md](lfortran-standard.md) | FortFront, ffc | programs |
| LFortran Infer | dialect | LFortran Standard | [lfortran-infer.md](lfortran-infer.md) | FortFront, ffc | scripts, notebooks |

F0, F1, A1, A2 and the seed are programs of [FortOS](https://github.com/lazy-fortran/fortos). A1 and A2 name
both the language and its translator. F0 translates Small, F1 translates Core.

## Extensions

An extension adds to one language of the table and is not a language of its own.

| Extension | Added to | State | Defined in |
|---|---|---|---|
| traits, `{T}` generics of procedures | LFortran Standard | proposal | [traits-proposal.md](traits-proposal.md) |
| contracts for shape and rank, explicit broadcasting | LFortran Standard | proposal | [arrays-proposal.md](arrays-proposal.md) |
| Synthesis: symbolic derivation, contracts, proof obligations | LFortran Infer | proposal | [lfortran-synthesis.md](lfortran-synthesis.md) |
| interface signatures of modules | all with modules | proposal, no syntax | [module-interface-signatures.md](module-interface-signatures.md) |

## Checks and modes without new syntax

| Name | Meaning |
|---|---|
| [Safe Fortran](safe-fortran.md) | subset of standard Fortran and Lazy Fortran without memory errors and data races, in three levels. Contracts and markers are comments, C counts as unsafe |
| preprocessor | mode of ffc for `.F90` files, applied before Fortran is read |
| C | mode of [ffc](https://github.com/lazy-fortran/ffc/blob/main/DESIGN.md) for C files with its own grammar, planned. Not part of Fortran and not defined here |

## Rules

1. A subset takes its meaning from the ISO standard. Its document lists what is accepted and adds
   nothing.
2. A dialect or extension states each difference from the language it builds on.
3. Definition first: a compiler accepts new syntax after it stands here.
4. What a definition does not list is rejected with the line.
