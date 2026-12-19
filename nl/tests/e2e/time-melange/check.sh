# Extra check (run.sh: bash check.sh <nl>, from this directory): the twin oracle. The report
# (the forms body names below) is time-both's byte for byte, and the first lines of this case's expected.txt (as many as
# time-both's) are time-both/expected.txt, which the native build produced: the shared lines agree across targets.
# The shared part: the top-level forms from `(fn instant-of` through `(fn lines`, compared by text, since the
# files carry no marker lines; body fails when either named form is missing; a form after the last named
# one is not compared
body() { awk -v a="^[(]fn instant-of( |$)" -v b="^[(]fn lines( |$)" '$0 ~ a { on = 1 } on { print } on && $0 ~ b { last = 1 } last && $0 == "" { exit } END { if (!last) exit 1 }' "$1"; }
b1=$(body main.nl) && b2=$(body ../time-both/main.nl) && [ "$b1" = "$b2" ] || { echo "the report differs from time-both's"; exit 1; }
n=$(wc -l < ../time-both/expected.txt)
[ "$n" -gt 0 ] || { echo "time-both/expected.txt is empty"; exit 1; }
head -n "$n" expected.txt | diff ../time-both/expected.txt - || { echo "the shared lines differ from time-both's"; exit 1; }
[ "$(wc -l < expected.txt)" -gt "$n" ] || { echo "no melange-only lines"; exit 1; }
