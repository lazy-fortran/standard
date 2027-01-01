# Fortran and its languages

The syntax of all Fortran from 1956 to the draft of 2028 as standard Fortran code, and the definitions of the languages of
[Lazy Fortran](https://github.com/lazy-fortran) that build on it. The definitions are binding for the compilers
[FortFront](https://github.com/lazy-fortran/fortfront), [ffc](https://github.com/lazy-fortran/ffc) and those of
FortOS.

## Syntax rules

[`src/fortran_rules.f90`](src/fortran_rules.f90) has every way to read a syntax rule since Fortran 90, with the first and the last edition
that contains it. It is made from the free drafts of the standards. [`src/fortran_languages.f90`](src/fortran_languages.f90) makes the
languages from it with [fortgram](https://github.com/lazy-fortran/fortgram):

```fortran
g = fortran(2018)                                                ! an edition
g = fortran(1977) - 'CHARACTER PARAMETER SAVE if-construct'      ! an older one: the next one without what that added
g = fortran(2008) - (OLD_FORMS//COARRAYS//POINTERS)              ! a subset
g = lfortran() + dialect('infer', ['program-unit = script', ...])
```

| Language | Rules from |
|---|---|
| `fortran(1956)` | manual of FORTRAN for the IBM 704 |
| `fortran(1958)` | FORTRAN II, manual for the IBM 709 and 7090 |
| `fortran(1966)`, `fortran(1977)` | the two ANSI standards |
| `fortran(1990)` to `fortran(2023)` | last free draft of each ISO standard, read by a program |
| `fortran(2028)` | current draft, read by a program |
| `lfortran()` | [LFortran Standard](docs/lfortran-standard.md): Fortran 2028 with templates in braces |
| `lfortran_infer()` | [LFortran Infer](docs/lfortran-infer.md): scripts and `:=` |

```sh
fpm run show_language -- 2018                       # all rules, also: gnu, lfortran, infer
fpm run show_language -- 2018 2023                  # what Fortran 2023 adds and takes away
fpm test                                            # deleted and new features, missing and unused rules
drafts/download.sh FOLDER                           # the texts are not part of this repository
tools/make_rules.sh FOLDER                          # the rules from the texts of the drafts
```

FortFront makes the table of its parser from these languages and tests it with about 2,000 programs. The rules are syntax only. The constraints
of the standards are not in them.

## Definitions

[docs/languages.md](docs/languages.md) shows all languages and what each builds on.

| Document | Content |
|---|---|
| [gnu](docs/gnu.md) | Fortran 2023 with common extensions |
| [Safe Fortran](docs/safe-fortran.md) | rules against memory errors and data races, levels, contracts |
| [LFortran Standard](docs/lfortran-standard.md), [Infer](docs/lfortran-infer.md) | stricter dialect, inferred types |
| [LFortran Design](docs/lfortran-design.md), [Rationale](docs/design-rationale.md) | overview and reasons |
| [Embedded languages](docs/embedded-languages.md) | grammars, formulas, circuits, equations and interfaces written in standard Fortran |
| [Traits](docs/traits-proposal.md), [Arrays](docs/arrays-proposal.md), [Synthesis](docs/lfortran-synthesis.md), [Module interfaces](docs/module-interface-signatures.md) | proposals |

The ANTLR grammars and Python tools that were here before are in the tag
[`antlr-grammars`](https://github.com/lazy-fortran/standard/tree/antlr-grammars).

## License

[MIT](LICENSE)
