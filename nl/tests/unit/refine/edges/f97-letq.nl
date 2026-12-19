(fn g ((x : int)) : (result {r : int | (> r 0)} string) (if (> x 0) (Ok x) (Error "no")))
(fn f ((x : int)) : (result int string) (let? ((y (g x))) (Ok (/ 10 (- y 1)))))
