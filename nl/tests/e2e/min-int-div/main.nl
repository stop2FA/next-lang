(val min-int : int (- (neg 4611686018427387903) 1))

(fn wrap ((a : int)) : int (/ a -1))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (^ (Int.to_string (wrap min-int)) (^ " " (^ (if (= (wrap min-int) min-int) "min_int" "other") "\n")))
    (Eio.Stdenv.stdout env)))
