(fn f ((x : int)) : {r : int | (> r 0)} 1)
(module M
  (fn f ((x : int)) : int -5))
(open M)
(fn g ((x : int)) : {r : int | (> r 0)} (f x))
