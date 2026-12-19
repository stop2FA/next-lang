(type (ex a) (gadt (Lit ((n : {n : int | (> n 0)})) (ex int)) (B ((b : bool)) (ex bool))))
(measure sz ((e : (ex a))) : int (match e ((Lit n) n) ((B _) 1)))
