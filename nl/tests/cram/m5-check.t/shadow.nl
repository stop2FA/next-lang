(measure cnt ((xs : (list int))) : int
  (match xs ([] 0) ((:: _ t) (+ 1 (cnt t)))))

(module M
  (sig (val cnt : (-> int int)))
  (fn cnt ((x : int)) : int (+ x 1)))
