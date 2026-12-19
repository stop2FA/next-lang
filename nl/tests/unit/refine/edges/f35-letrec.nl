(fn f ((u : unit)) : int
  (letrec ((g (n) (if (= n 0) 0 (g (- n 1))))) (/ 10 (g 5))))
