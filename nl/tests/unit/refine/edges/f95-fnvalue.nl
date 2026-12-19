(fn nz ((x : {x : int | (<> x 0)})) : int (/ 10 x))
(fn f ((u : unit)) : (list int) (List.map nz [0]))
