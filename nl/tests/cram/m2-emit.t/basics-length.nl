(fn length ((l : (list a))) : int
  (match l
    ([] 0)
    ((:: _ t) (+ 1 (length t)))))
