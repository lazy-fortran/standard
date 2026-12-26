#!/bin/sh
# Writes src/fortran_rules.f90 from the drafts: make_rules.sh FOLDER, which has 1990.txt to 2028.txt, the text of each draft in the columns
# of its pages, with a line "== page N ==" in front of each page. fortgram stands beside this repository and is built.
set -eu
here=$(cd "$(dirname "$0")/.." && pwd)
texts=$1
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
(cd "$here/../fortgram" && fpm install --prefix "$work" >&2)
set --
for year in 1990 1995 2003 2008 2018 2023 2028; do
    "$work/bin/rules_from_text" < "$texts/$year.txt" > "$work/$year"
    set -- "$@" $year "$work/$year"
done
"$work/bin/merge_editions" fortran "$@" > "$work/rules"
mv "$work/rules" "$here/src/fortran_rules.f90"
