# Fortran Standard Specifications

> **Note**: This project is experimental and subject to major changes.

This repository contains:
1. **Syntax rules of Fortran 90 to 2028 as standard Fortran**, made from the free drafts, see [below](#syntax-rules)
2. **ANTLR4 grammars** for all Fortran standards from 1957 to 2028 (working draft). The rules above replace them step by step
3. **LFortran extensions**: F2028 generics base, inline instantiation, and infer mode
4. **Specifications** for LFortran Standard and LFortran Infer mode
5. **Bootstrap languages** of [FortOS](https://github.com/lazy-fortran/fortos): A1 and A2 (bytes and assembly), Small and Core (subsets valid in Fortran 2008 to 2023)

[docs/languages.md](docs/languages.md) shows all of them and what each builds on.

It is the Lazy Fortran ecosystem source of truth for intended language behavior.
Implementation work in `fortfront`, `ffc`, `fortrun`, and `fortnb` should align
with these specifications instead of inventing separate dialect rules.

## Syntax rules

[`src/fortran_rules.f90`](src/fortran_rules.f90) has every way to read a syntax rule, with the first and the last edition that contains it.
[`src/fortran_languages.f90`](src/fortran_languages.f90) makes the languages from them with [fortgram](https://github.com/lazy-fortran/fortgram):

```fortran
g = fortran(2018)                                   ! an edition: 1956, 1958, 1966, 1977, 1990, 1995, 2003, 2008, 2018, 2023, 2028 (draft)
g = fortran(2008) - (OLD_FORMS//COARRAYS//POINTERS) .only. ['attr-spec = ALLOCATABLE']
```

```sh
fpm run show_language -- 2018                       # all rules, also: core, lfortran
fpm run show_language -- 2018 2023                  # what Fortran 2023 adds and takes away
fpm test                                            # deleted and new features, missing and unused rules
drafts/download.sh FOLDER                           # the drafts are not part of this repository
tools/make_rules.sh FOLDER                          # the rules from the texts of the drafts
```

[FortFront](https://github.com/lazy-fortran/fortfront) makes the table of its parser from these languages.

## Standards Hierarchy

```
ISO Fortran 2023 (ISO/IEC 1539-1:2023)
    |
    v
Fortran 2028 Working Draft (J3/26-007)
    |
    v
LFortran Standard (--std=lf)
    |   - Fortran 2028 base + LFortran extensions
    |   - Inline instantiation: `name{T}(...)` and `name^(T)(...)`
    |   - Stricter defaults (bounds checking ON, implicit none)
    |   - 8-byte reals, 4-byte integers
    |
    v
LFortran Infer (--infer)
    - Type inference (`:=` and first assignment with `--infer`)
    - Automatic array reallocation
    - Interactive REPL mode
```

## Ecosystem Alignment

- `fortfront` should treat this repo as the target for Lazy Fortran/Inferred
  source semantics and document any temporary divergence.
- `ffc` should compile the subset defined here, starting with a small executable
  scalar subset.
- `fortrun` and `fortnb` should not define separate language behavior; they
  should delegate parsing/compilation to FortFront/`ffc`.

## Implementation Status

The grammar documents are intended to be complete for the tracked standards and
extensions. Ordinary statements are still missing in several grammars ([#770](https://github.com/lazy-fortran/standard/issues/770)). This table tracks repository parser/grammar coverage;
semantic/runtime behavior is tracked separately and is out of scope for this
parser repository.

Status source of truth:
- [Implementation Notes: Grammar Status](docs/implementation-notes.md#grammar-status)
- [Implementation Notes: Fortran 2028 Delta Audit](docs/implementation-notes.md#fortran-2028-delta-audit-j326-007)
- [LFortran Design: Deferred Trait Items (Semantic Phase)](docs/lfortran-design.md#deferred-trait-items-semantic-phase)

| Standard | Grammar | Tests | Key Features |
|----------|---------|-------|--------------|
| FORTRAN 1957 | Complete | Yes | Arithmetic IF, DO loops, FORMAT I/O |
| FORTRAN II | Complete | Yes | SUBROUTINE, FUNCTION, COMMON |
| FORTRAN 66 | Complete | Yes | First ANSI standard, LOGICAL/COMPLEX |
| FORTRAN 77 | Complete | Yes | CHARACTER, IF-THEN-ELSE, PARAMETER |
| Fortran 90 | Complete | Extensive | Free-form, modules, derived types, arrays |
| Fortran 95 | Complete | Yes | FORALL, PURE/ELEMENTAL |
| Fortran 2003 | Complete | Extensive | OOP, C interop, PDTs, IEEE |
| Fortran 2008 | Complete | Yes | Coarrays, submodules, DO CONCURRENT |
| Fortran 2018 | Complete | Yes | Teams, events, atomics |
| Fortran 2023 | Complete | Yes | Conditional expressions, TYPEOF/CLASSOF |
| Fortran 2028 (WD) | Complete | Yes | TEMPLATE/REQUIREMENT/REQUIRE(S)/INSTANTIATE facility |
| LFortran | Complete | Yes | F2028 base + inline instantiation (`{}` and `^()`); traits syntax (`implements`, `sealed`, `initial`) |
| LFortran Infer | Complete | Yes | Type inference (`:=`, `--infer`), global scope |

## Quick Start

```bash
# Clone
git clone https://github.com/lazy-fortran/standard.git
cd standard

# Build grammars
make all

# Run tests
make test
```

### Prerequisites
- Python 3 with `antlr4-python3-runtime` and `pytest`
- ANTLR 4 (CI uses the 4.13.2 complete jar:
  `make all ANTLR4="java -jar antlr-4.13.2-complete.jar"`)
- Git

## Documentation

| Document | Description |
|----------|-------------|
| [Languages](docs/languages.md) | All languages and extensions, and what each builds on |
| [Seed format, A1, A2](docs/assembly.md) | Bytes and assembly of the FortOS chain |
| [Small](docs/small.md), [Core](docs/core.md) | Subsets for bootstrapping, valid in Fortran 2008, 2018 and 2023 |
| [LFortran Standard](docs/lfortran-standard.md) | Stricter Fortran dialect specification (F2028 base) |
| [LFortran Infer](docs/lfortran-infer.md) | Type inference and infer mode specification |
| [LFortran Synthesis](docs/lfortran-synthesis.md) | Synthesis: symbolic derivation, contracts, proof obligations, verified generation (proposal) |
| [Traits Proposal](docs/traits-proposal.md) | Traits, nominal conformance, and `{T}` procedure generics |
| [Arrays Proposal](docs/arrays-proposal.md) | `shape(...)`/rank contracts, checked broadcasting, array contracts |
| [Module Interface Signatures](docs/module-interface-signatures.md) | Stable module interface signatures for incremental builds |
| [External Sources](docs/external-sources.md) | Sync policy for Traits repo + Fortran 2028 draft |
| [Design Rationale](docs/design-rationale.md) | Explains key design decisions |
| [Implementation Notes](docs/implementation-notes.md) | Status and known limitations |

## Directory Structure

```
standard/
├── docs/               # Specifications and documentation
├── grammars/src/       # ANTLR4 grammar files (.g4)
├── syntax/             # Syntax rules of Fortran 2023 as a table, the source of the parser of FortFront
├── tests/              # Test suites by standard
├── tools/              # Semantic validators
└── validation/         # Reference corpora, standards PDFs, and validation tooling
```

## Grammar Inheritance

Each grammar extends its predecessor, defining only NEW features:

```
FORTRAN 1957 -> FORTRAN II -> FORTRAN 66 -> FORTRAN 77
                                                 |
                                            Fortran 90
                                                 |
                              Fortran 95 -> 2003 -> 2008 -> 2018 -> 2023 -> 2028
                                                                              |
                                                                      LFortran -> Infer
```

## License

[MIT License](LICENSE)

## Related Projects

- [LFortran](https://lfortran.org) - Modern Fortran compiler
- [J3 Generics](https://github.com/j3-fortran/generics) - Fortran 202Y generics proposal
- [Traits for Types (J3/20-109)](https://github.com/j3-fortran/fortran_proposals/blob/master/proposals/traits/20-109.txt) - Trait proposal track reflected in the LFortran grammar
- [Traits-for-Fortran](https://github.com/difference-scheme/Traits-for-Fortran) - Community traits/generics design document
