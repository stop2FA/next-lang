# e2e eio-fs (run.sh: bash drive.sh <exe>): runs the program in a fresh temporary directory holding link-f, a
# symlink to e2e-fs-tmp/f (the file the program creates), so link-kind? sees a Symlink and kind? its target; the
# directory is removed afterwards whatever the program does.
t=$(mktemp -d "${TMPDIR:-/tmp}/nl-e2e-eio-fs.XXXXXX") || exit 1
trap 'rm -rf "$t"' EXIT
ln -s e2e-fs-tmp/f "$t/link-f" || exit 1
cd "$t" || exit 1
"$1"
