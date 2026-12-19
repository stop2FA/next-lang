(open Sexp)

(fn h ((s : t)) : int (match s ((Atom _) 1) ((List _) 2)))

(val k : int (h (Atom "a")))

(open Gen)

(property "opened gen" ((x small-int)) (>= x 0))

(open Yojson.Safe)

(val x : int (match (Int 2) ((Int n) n) (_ 0)))

(test "opened" (and (= k 1) (= x 2)))
