# gen.sh N OUT: a deterministic 8N-line module of N eight-line blocks.
n=$1; out=$2
: > "$out"
for i in $(seq 1 "$n"); do
  printf '%s\n' \
    "(fn f$i ((x : {n : int | (and (>= n 0) (<= n 1000))}) (l : (list int))) : {r : int | (>= r $i)}" \
    "  (match l" \
    "    ([] (+ x $i))" \
    "    ((:: h t) (if (> h 0) (+ x $i) (f$i x t)))))" \
    "" \
    "(test \"f$i\" (= (f$i 0 []) $i))" \
    "" \
    "" >> "$out"
done
