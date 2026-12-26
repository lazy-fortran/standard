# Rules for work on this repository

- A definition stands here before a compiler accepts the syntax. A dialect states each difference from the language it builds on.
- `src/fortran_rules.f90` is made by `tools/make_rules.sh`. Do not change it by hand. Mistakes in a text of the standard are corrected in
  `src/fortran_languages.f90`, with the reason.
- A new edition gets its draft in `drafts/download.sh` and its year in `tools/make_rules.sh` and `fortran_languages.f90`.
- Standards and manuals are never added to the repository, only their address and checksum. Constraints are written in our own words.
- Only Fortran and small shell scripts. Tests: `fpm test`. After a change of the rules, also `make syntax-rules` and `make test` in FortFront.
- Definitions are short: a table or a rule, then an example where the rule needs one.
- Commit messages: `type(scope): summary`. Stage paths explicitly.
