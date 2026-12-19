# Extra check (run.sh: bash check.sh <nl>, from this directory): the committed modules are what
# `nl sql-gen` writes from the committed describe documents. Each document is regenerated into a scratch
# directory: describe-order.json yields exactly insertOrder.{nli,ml}; describe-blog.json yields exactly its four
# modules, of which blogPosts.{nli,ml} is committed here; then the committed pairs and the regenerated ones are
# compared with diff -r. The fixtures are also nl/tests/unit/sql/'s (the unit goldens), so the two copies must agree.
nl=$1
export LC_ALL=C
fail() { echo "$1"; exit 1; }
tmp=$(mktemp -d); trap 'rm -rf "$tmp"' EXIT
"$nl" sql-gen --describe describe-blog.json --out "$tmp/blog" --format text > "$tmp/blog.out" 2>&1 || { cat "$tmp/blog.out"; fail "sql-gen describe-blog.json failed"; }
"$nl" sql-gen --describe describe-order.json --out "$tmp/order" --format text > "$tmp/order.out" 2>&1 || { cat "$tmp/order.out"; fail "sql-gen describe-order.json failed"; }
[ "$(ls "$tmp/order" | tr '\n' ' ')" = "insertOrder.ml insertOrder.nli " ] || { ls "$tmp/order"; fail "describe-order.json: expected exactly insertOrder.{ml,nli}"; }
[ "$(ls "$tmp/blog" | tr '\n' ' ')" = "blogPosts.ml blogPosts.nli blogPurge.ml blogPurge.nli blogTagCount.ml blogTagCount.nli blogTouch.ml blogTouch.nli " ] || { ls "$tmp/blog"; fail "describe-blog.json: unexpected modules"; }
mkdir "$tmp/got" "$tmp/want"
cp "$tmp/order/insertOrder.nli" "$tmp/order/insertOrder.ml" "$tmp/blog/blogPosts.nli" "$tmp/blog/blogPosts.ml" "$tmp/got/"
cp insertOrder.nli insertOrder.ml blogPosts.nli blogPosts.ml "$tmp/want/"
diff -r "$tmp/want" "$tmp/got" || fail "the committed modules differ from nl sql-gen's output: regenerate them"
# no third module is committed beside main.nl
[ "$(ls *.nli *.ml | tr '\n' ' ')" = "blogPosts.ml blogPosts.nli insertOrder.ml insertOrder.nli " ] || { ls; fail "unexpected module files in sql-gen/"; }
# the unit goldens are the same files
for f in insertOrder.nli insertOrder.ml blogPosts.nli blogPosts.ml; do cmp -s "$f" "../../unit/sql/gen/$f" || fail "$f differs from nl/tests/unit/sql/gen/$f"; done
for f in describe-blog.json describe-order.json; do cmp -s "$f" "../../unit/sql/$f" || fail "$f differs from nl/tests/unit/sql/$f"; done
