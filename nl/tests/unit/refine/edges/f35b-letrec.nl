(fn f ((l : (list int))) : int
  (letrec ((g (xs) (match xs ([] 0) ((:: _ t) (g t))))) (/ 10 (g l))))
