(fn hidden_proof_add_two ((o : {o : order | (and (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap))) (<= (len (. o lines)) 1000))}) (a : line) (b : line)) : unit
  (match (add_line o a)
    ((Ok r)
     (match (add_line r b)
       ((Ok s)
        (assert (and (forall ((x : line)) (. s lines) (<= (. x qty) (. o cap)))
                     (= (. s cap) (. o cap))
                     (= (len (. s lines)) (+ 2 (len (. o lines)))))))
       ((Error e) ())))
    ((Error e) ())))
(fn hidden_proof_first_line_capped ((cap : qty) (a : line)) : unit
  (match (add_line (empty_order cap) a)
    ((Ok r)
     (match (. r lines)
       ((:: h t) (assert (<= (. h qty) cap)))
       ([] (assert false))))
    ((Error e) ())))
(fn hidden_proof_total_is_sum ((o : {o : order | (<= (len (. o lines)) 1000)})) :
  {r : int | (and (<= 0 r) (= r (sum ((x : line)) (. o lines) (line_total_m x))))}
  (report_total o))
(fn hidden_proof_total_splits ((cap : qty) (h : line) (t : (list line))) : unit
  (requires (< (len t) 1000))
  (let ((r (report_total {cap cap lines (:: h t)}))
        (rest (report_total {cap cap lines t})))
    (assert (= r (+ (* (. h qty) (. h price)) rest)))))
