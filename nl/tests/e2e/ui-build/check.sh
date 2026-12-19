# Extra check (run.sh: bash check.sh <nl> <out>, from this directory; <out> holds work/main.nl and tree/ of the build):
# --check passes on the fresh tree, reports build/stale-tree after the source is edited, build/tree-modified after a
# built module is touched, and a rebuild leaves a tree whose nl-build.sum verifies.
nl="$1"; out="$2"
cd "$out" || exit 1
build() { "$nl" build --format text --target melange --serve-dir tree --name ui_build work/main.nl; }
"$nl" build --check tree || { echo "fresh tree: --check failed"; exit 1; }
printf '\n(val edited : int 1)\n' >> work/main.nl
r=$("$nl" build --format text --check tree 2>&1); c=$?
[ "$c" = 1 ] && printf '%s' "$r" | grep -q 'build/stale-tree' && printf '%s' "$r" | grep -q 'main.nl' || { echo "stale: exit $c: $r"; exit 1; }
build || { echo "rebuild 1 failed"; exit 1; }
"$nl" build --check tree || { echo "rebuilt tree: --check failed"; exit 1; }
f=$(ls tree/b-*/src/*.mjs | head -n 1)
printf 'x' >> "$f"
r=$("$nl" build --format text --check tree 2>&1); c=$?
[ "$c" = 1 ] && printf '%s' "$r" | grep -q 'build/tree-modified' || { echo "modified: exit $c: $r"; exit 1; }
build || { echo "rebuild 2 failed"; exit 1; }
(cd tree && sha256sum -c --quiet nl-build.sum) || { echo "sha256sum -c failed"; exit 1; }
