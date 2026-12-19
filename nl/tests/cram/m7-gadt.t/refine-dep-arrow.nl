(type (pp a) (gadt (P ((f : (-> (x : a) {r : int | (= r x)}))) (pp a))))
(val v3 : (pp string) (P (lambda (x) 3)))
(fn mk ((u : unit)) : (pp a) (P (lambda (x) 3)))
