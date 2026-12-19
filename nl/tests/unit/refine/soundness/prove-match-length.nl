(fn two ((l : (list int))) : {v : int | (>= v 2)}
  (match l ((:: a (:: b t)) (List.length l)) (_ 2)))
