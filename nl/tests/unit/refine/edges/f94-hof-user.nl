(fn app ((g : (-> int int)) (n : int)) : int (g n))
(fn f ((u : unit)) : int (app (lambda ((x : {x : int | (<> x 0)})) (/ 10 x)) 0))
