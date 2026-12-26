#!/bin/sh
# Downloads the free drafts of the Fortran standards, from which the syntax rules are taken: download.sh [FOLDER]
# The drafts are not part of this repository and must not be added to it. Each file is checked against its SHA-256.
set -eu
folder=${1:-$HOME/data/standards}
j3=https://j3-fortran.org/doc/year
wg5=https://wg5-fortran.org
newest=26-007r1          # of the next edition

while read -r year address sum; do
    file=$folder/fortran$year/fortran$year.pdf
    if ! echo "$sum  $file" | sha256sum -c --status 2> /dev/null; then
        mkdir -p "$(dirname "$file")"
        curl -sSfL --retry 3 -o "$file.part" "$address"
        if ! echo "$sum  $file.part" | sha256sum -c --status; then
            echo "Fortran $year: another file than expected at $address, kept as $file.part" >&2
            exit 1
        fi
        mv "$file.part" "$file"
    fi
    echo "Fortran $year: $file"
done << EOF
90 $wg5/N001-N1100/N692.pdf 6324773ee652c8890d2c60dfa1831afcd01ef2b1ad029c1fe99c4218095bd6af
95 $wg5/N1151-N1200/N1191.pdf f4aadfca62dc523a567a2c6b2eec36499744b1ec239525d6ad5c15d277404801
2003 $j3/04/04-007.pdf 264d147d67d1c68518123d8e1d1062ceb986b78cbeefe91d0b0bd7d9c26109f0
2008 $j3/10/10-007r1.pdf e60aa8f23e44e7f1e50463347053cf7b2d3e704ceed2976e0db3746225b62ba9
2018 $j3/18/18-007r1.pdf 949c5fae12613b530037e2d9a5e63f403d4c68c2f0a06835bf623356f56b26af
2023 $j3/23/23-007r1.pdf 78a264bc92c7cbce6e204b5a6da257d3e36fea608a851e45d020650f31cfbc43
2028 $j3/26/$newest.pdf df976073cb78b9dec204a042fdefc061660cb0f7fb33e13cef6fb790575381c6
EOF

# A draft gets revisions r1, r2, ... The next year begins a new series
year=${newest%%-*} revision=${newest##*r}
for name in "$year-007r$((revision + 1))" "$((year + 1))-007"; do
    if curl -sfIL -o /dev/null "$j3/${name%%-*}/$name.pdf"; then
        echo "A newer draft of the next edition exists: $name. Enter it in this script" >&2
    fi
done
