(type nat {v : int | (<= 0 v)})
(fn f ((l : {l : (list int) | (forall ((x : string)) l (> x 0))})) : int 0)
(fn g ((l : {l : (list string) | (>= (sum ((x : int)) l (String.length x)) 0)})) : int 0)
(fn ok ((l : {l : (list int) | (forall ((x : nat)) l (>= x 0))})) : int 0)
