# Extra check (run.sh: bash check.sh <nl>, from this directory): the program (the forms body names below) is
# examples/ui-clock.nl's byte for byte, so the page this case runs under node is the one the example's Ui.Test
# tests cover natively.
# The shared part: the top-level forms from `(type world` through `(fn program`, compared by text, since the
# files carry no marker lines; body fails when either named form is missing; a form after the last named
# one is not compared
body() { awk -v a="^[(]type world( |$)" -v b="^[(]fn program( |$)" '$0 ~ a { on = 1 } on { print } on && $0 ~ b { last = 1 } last && $0 == "" { exit } END { if (!last) exit 1 }' "$1"; }
b1=$(body main.nl) && b2=$(body ../../../../examples/ui-clock.nl) && [ "$b1" = "$b2" ] || { echo "the program differs from examples/ui-clock.nl's"; exit 1; }
