# Roadmap

Done: the syntax of all editions from 1956 to the draft of 2028, Core and LFortran Infer as Fortran code, used by FortFront.

1. Follow the draft of Fortran 2028. `drafts/download.sh` reports a newer one.
2. The text of the drafts by [fortpdf](https://github.com/lazy-fortran/fortpdf), so that the way from the PDF to the rules is Fortran only.
3. The numbered constraints as a table in our own words, with the check in FortFront that covers each one.
4. Programs for each edition that a compiler has to accept or to reject, with the number of the rule: a public test of conformity.
5. C: syntax of C99, C11 and C23 from the free drafts N1256, N1570 and N3220, the directives of the preprocessor included, and the extensions of GNU that programs in use need
   as a grammar of our own. Whether C89 has a free draft is open. The C mode of [ffc](https://github.com/lazy-fortran/ffc) uses them once its present parser has built GCC and Linux.
6. Small and the generics of LFortran Standard as languages in `fortran_languages.f90`, when a compiler accepts them.

Generic library code uses the templates of the Fortran 2028 draft, expanded by [fortplate](https://github.com/lazy-fortran/fortplate) into
Fortran 2018. ffc implements these templates first. Traits and the other
[proposals](https://github.com/lazy-fortran/standard/issues) follow on the same mechanism once they are accepted: precise meaning, valid and
invalid examples, compatibility with standard Fortran.
