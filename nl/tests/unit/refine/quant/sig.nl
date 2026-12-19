(type line (record (qty : int (lint-allow unrefined-int "fixture"))))
(fn early ((ls : {ls : (list line) | (forall ((x : line)) ls (> (. x qty) 0))})) : int 0)
(module M
  (sig
    (val add : (-> (h : {h : line | (<= (. h qty) 5)}) (ls : {ls : (list line) | (forall ((x : line)) ls (<= (. x qty) 5))})
                   {r : (list line) | (forall ((x : line)) r (<= (. x qty) 5))})))
  (fn add ((h : {h : line | (<= (. h qty) 5)}) (ls : {ls : (list line) | (forall ((x : line)) ls (<= (. x qty) 5))}))
    : {r : (list line) | (forall ((x : line)) r (<= (. x qty) 5))}
    (:: h ls)))
(fn client ((h : {h : line | (<= (. h qty) 5)}) (ls : {ls : (list line) | (forall ((x : line)) ls (<= (. x qty) 5))})) : (list line)
  (let ((r (M.add h ls)))
    (do (assert (= (len r) 0)) r)))
