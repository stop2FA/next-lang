# e2e stream-read (run.sh: bash drive.sh <exe>): runs the program twice, with the default Eio backend and with
# EIO_BACKEND=posix (both must behave alike), each time in a fresh temporary directory holding
# data (10 bytes), dir/, late (a fifo this script writes "late" into after 0.3 s), silent (a fifo this script holds
# open for writing and never writes, so a read waits until the program's timeout) and none (a fifo with no writer at
# all, so a read waits until the timeout too). The directories are removed afterwards. The late
# writer is bounded by a timeout of its own (its open of the fifo blocks until a reader comes, which never happens if
# the program dies first), and the processes this script started are killed when it exits, so wait cannot hang.
run() {
  t=$(mktemp -d "${TMPDIR:-/tmp}/nl-e2e-stream-read.XXXXXX") || exit 1
  (
    cd "$t" || exit 1
    printf abcdefghij > data
    mkdir dir
    mkfifo late silent none || exit 1
    exec 3<> silent
    timeout 25 sh -c 'sleep 0.3; printf late > late' &
    writer=$!
    trap 'kill "$writer" 2>/dev/null' EXIT
    "$@"
    code=$?
    wait "$writer" 2>/dev/null
    exit $code
  )
  code=$?
  rm -rf "$t"
  return $code
}
exe=$(realpath "$1")
echo "== default backend"
run timeout 20 "$exe" || exit $?
echo "== EIO_BACKEND=posix"
run env EIO_BACKEND=posix timeout 20 "$exe"
