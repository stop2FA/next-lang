# Extra check (run.sh: bash check.sh <nl>): spec 01 goal 6 on a generated 1000-line module: cold (fresh proof
# cache, SMT included) and warm (proof cache, cold process) `nl check`, then a serve memo hit. Gates are
# 30 s cold (3x the 10 s target) and 4 s warm (2x the 2 s target); the numbers are printed for comparison.
nl=$(realpath "$1")
here=$(pwd)
w=$(mktemp -d); trap 'rm -rf "$w"' EXIT
bash "$here/gen.sh" 125 "$w/big.nl"
[ "$(wc -l < "$w/big.nl")" = 1000 ] || { echo "big.nl is not 1000 lines"; exit 1; }
export XDG_CACHE_HOME="$w/xdg"
cd "$w"
run() {
  local t0 t1
  t0=$(date +%s%N)
  "$nl" check --format json --deterministic big.nl > "$w/$1.out" 2> "$w/$1.err"
  t1=$(date +%s%N)
  ms=$(( (t1 - t0) / 1000000 ))
  grep -q '"ok":true' "$w/$1.out" || { head -c 2000 "$w/$1.out"; cat "$w/$1.err"; echo "$1: not ok"; exit 1; }
}
run cold; cold_ms=$ms
run warm; warm_ms=$ms
[ "$cold_ms" -lt 30000 ] || { echo "cold $cold_ms ms >= 30000"; exit 1; }
[ "$warm_ms" -lt 4000 ] || { echo "warm $warm_ms ms >= 4000"; exit 1; }
command -v jq >/dev/null || { echo "jq not found (required by serve-perf)"; exit 1; }
text=$(jq -Rs . < big.nl)
{
  printf '{"jsonrpc":"2.0","id":1,"method":"open","params":{"file":"big.nl","text":%s}}\n' "$text"
  printf '{"jsonrpc":"2.0","id":2,"method":"check","params":{"files":["big.nl"]}}\n'
  printf '{"jsonrpc":"2.0","id":3,"method":"check","params":{"files":["big.nl"]}}\n'
  printf '{"jsonrpc":"2.0","id":4,"method":"stats","params":{}}\n'
} | timeout 60 "$nl" serve > "$w/serve.out" 2> "$w/serve.err"
[ "$(sed -n '1,3p' "$w/serve.out" | wc -l)" = 3 ] || { cat "$w/serve.out"; echo "fewer than three responses"; exit 1; }
sed -n 4p "$w/serve.out" | grep -q '"hits":1' || { cut -c1-500 "$w/serve.out"; echo "stats: no memo hit"; exit 1; }
echo "cold_ms=$cold_ms warm_ms=$warm_ms"
