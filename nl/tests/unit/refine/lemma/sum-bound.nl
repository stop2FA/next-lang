(val max_lines : int 1000)

(type cents
  {c : int | (and (<= 0 c) (<= c 1000000000))})

(type qty
  {q : int | (and (<= 1 q) (<= q 1000000))})

(type line
  (record (sku : string) (qty : qty) (price : cents)))

(type line_error
  (| BadQty BadPrice))

(measure line_total_m ((l : line)) : int (match l ({qty price} (* qty price))))

(measure order_total_m
  ((ls : (list line)))
  :
  int
  (match ls
    ([] 0)
    ((:: l t) (+ (line_total_m l) (order_total_m t)))))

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
  (match l
    ([] ())
    ((:: h t) (total_eq t))))

(fn report ((l : (list line))) : {r : int | (= r (sum ((x : line)) l (line_total_m x)))}
  (requires (<= (len l) max_lines))
  (do (total_eq l) (order_total l)))
