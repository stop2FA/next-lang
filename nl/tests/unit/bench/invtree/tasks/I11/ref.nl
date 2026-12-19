(val max_lines : int 1000)

(type cents
  {c : int | (and (<= 0 c) (<= c 1000000000))})

(type qty
  {q : int | (and (<= 1 q) (<= q 1000000))})

(type line
  (record (sku : string) (qty : qty) (price : cents)))

(type order
  (record (cap : qty) (lines : (list line))))

(type add_error
  (| OverCap TooManyLines))

(measure line_total_m ((l : line)) : int (match l ({qty price} (* qty price))))

(measure order_total_m
  ((ls : (list line)))
  :
  int
  (match ls
    ([] 0)
    ((:: l t) (+ (line_total_m l) (order_total_m t)))))

(pred capped ((o : order)) (forall ((x : line)) (. o lines) (<= (. x qty) (. o cap))))

(fn empty_order ((cap : qty)) :
  {o : order | (and (= (. o cap) cap) (= (len (. o lines)) 0) (capped o))}
  {cap cap lines []})

(fn add_line ((o : {o : order | (and (capped o) (<= (len (. o lines)) max_lines))}) (l : line)) :
  (result
    {r :
      order
      |
      (and (capped r)
        (= (. r cap) (. o cap))
        (= (len (. r lines)) (+ 1 (len (. o lines))))
        (<= (len (. r lines)) max_lines))}
    add_error)
  (if (> (. l qty) (. o cap))
    (Error OverCap)
    (if (>= (List.length (. o lines)) max_lines)
      (Error TooManyLines)
      (Ok {o with lines (:: l (. o lines))}))))

(fn line_total ((l : line)) : int
  (ensures (and (= result (* (. l qty) (. l price))) (= result (line_total_m l))))
  (* (. l qty) (. l price)))

(fn order_total ((ls : (list line))) : int
  (requires (<= (len ls) max_lines))
  (ensures
    (and (= result (order_total_m ls)) (<= 0 result) (<= result (* 1000000000000000 (len ls)))))
  (match ls
    ([] 0)
    ((:: l t) (+ (line_total l) (order_total t)))))

(lemma total_eq ((l : (list line)))
  (ensures (= (order_total_m l) (sum ((x : line)) l (line_total_m x))))
  (ensures (<= 0 (order_total_m l)))
  (match l
    ([] ())
    ((:: h t) (total_eq t))))

(fn report_total ((o : {o : order | (<= (len (. o lines)) max_lines)})) :
  {r : int | (and (= r (sum ((x : line)) (. o lines) (line_total_m x))) (<= 0 r))}
  (do (total_eq (. o lines)) (order_total (. o lines))))
