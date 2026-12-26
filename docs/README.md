# Documentation

## Specifications

| Document | Description |
|----------|-------------|
| [languages.md](languages.md) | All languages and extensions, and what each builds on |
| [assembly.md](assembly.md) | Seed format, A1 and A2: bytes and assembly of the FortOS chain |
| [small.md](small.md) | Small: subset of Fortran 2008 in which F1 is written |
| [core.md](core.md) | Core: subset of standard Fortran in which the FortOS kernel and ffc are written |
| [lfortran-standard.md](lfortran-standard.md) | LFortran Standard: stricter Fortran dialect (F2028 base) |
| [lfortran-infer.md](lfortran-infer.md) | LFortran Infer: type inference mode |
| [safe-fortran.md](safe-fortran.md) | Safe Fortran: rules, levels, unsafe places, contracts |
| [lfortran-synthesis.md](lfortran-synthesis.md) | LFortran Synthesis: symbolic derivation, contracts, proof obligations, verified generation (proposal #756) |
| [traits-proposal.md](traits-proposal.md) | Traits proposal: `implements`, `sealed`, `initial`, `{T}` |
| [arrays-proposal.md](arrays-proposal.md) | Arrays proposal: `shape(...)`/rank contracts, checked broadcasting |
| [module-interface-signatures.md](module-interface-signatures.md) | Stable module interface signatures for fast incremental compilation (#753) |
| [external-sources.md](external-sources.md) | External source sync policy and commands |

## Design

| Document | Description |
|----------|-------------|
| [design-rationale.md](design-rationale.md) | Why we made these design choices |
| [lfortran-design.md](lfortran-design.md) | Feature overview and standardizer |

## Reference

| Document | Description |
|----------|-------------|
| [implementation-notes.md](implementation-notes.md) | Grammar status and known limitations |
| [fixed_form_support.md](fixed_form_support.md) | Fixed-form Fortran validation |

## Status Source of Truth

Use these sections for canonical implementation status in this repository:

- [README: Implementation Status](../README.md#implementation-status)
- [implementation-notes.md: Grammar Status](implementation-notes.md#grammar-status)
- [implementation-notes.md: Fortran 2028 Delta Audit](implementation-notes.md#fortran-2028-delta-audit-j326-007)
- [lfortran-design.md: Deferred Trait Items (Semantic Phase)](lfortran-design.md#deferred-trait-items-semantic-phase)
