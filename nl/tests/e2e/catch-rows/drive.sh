# e2e catch-rows (run.sh: bash drive.sh <exe>): runs the program from this directory, so the path it unlinks,
# no-such-file-catch-rows, is resolved inside the e2e's own directory (it never exists; nothing is removed).
cd "$(dirname "$0")" || exit 1
[ ! -e no-such-file-catch-rows ] || { echo "no-such-file-catch-rows exists"; exit 1; }
exec "$1"
