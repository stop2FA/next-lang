(fn f ((l : (list int))) : int
  (match l ((:: h _) h) ([] (unreachable))))
