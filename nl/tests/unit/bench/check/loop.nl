(fn length ((l : (list a))) : int
  (match l
    ([] 0)
    ((:: _ t) (+ 1 (length t)))))

(fn spin ((n : int)) : int (partial "loop") (spin n))

(val stuck : int (spin 0))
