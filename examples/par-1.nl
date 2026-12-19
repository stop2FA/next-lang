(fn score ((s : string)) : int
  (String.length s))

(test "score is the string length" (= (score "alpha") 5))

(test "score of the empty string" (= (score "") 0))

(test-io "Par.map scores in parallel"
  (lambda ((env : Eio.env))
    (=
      (Par.with_pool env
        4
        (lambda ((pool : Par.pool))
          (List.fold_left + 0 (Par.map pool score ["alpha" "beta" "gamma"]))))
      14)))

(fn main ((env : Eio.env)) : unit
  (let ((ws ["alpha" "beta" "gamma"])
        (total
          (Par.with_pool env
            4
            (lambda ((pool : Par.pool)) (List.fold_left + 0 (Par.map pool score ws))))))
    (Eio.Flow.copy_string (Int.to_string total) (Eio.Stdenv.stdout env))))
