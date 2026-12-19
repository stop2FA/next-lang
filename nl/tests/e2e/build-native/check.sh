# e2e build-native (run.sh: bash check.sh <nl> <out>, from this directory, OCAMLPATH at the nl
# workspace's install tree as run.sh exports it): `nl build --native` builds main.nl into <out>/native, prints the
# executable's absolute path and nothing else, and that executable prints expected.txt. A FILE without --out is a
# usage error (exit 2) and writes nothing.
nl=$1; out=$2
exe=$("$nl" build --native --format text main.nl --out "$out/native") || { echo "nl build --native failed: $exe"; exit 1; }
[ "$exe" = "$(cd "$out/native" && pwd -P)/_build/default/bin/main.exe" ] || { echo "unexpected path: $exe"; exit 1; }
"$exe" | cmp -s - expected.txt || { echo "the built executable's output differs"; exit 1; }
"$nl" build --native main.nl > /dev/null 2>&1; code=$?
[ "$code" = 2 ] || { echo "build --native without --out: exit $code, expected 2"; exit 1; }
exit 0
