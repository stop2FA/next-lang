(module Good
  (val k : {v : int | (> v 0)} 1)
  (fn f ((x : int)) : {r : int | (>= r x)} x))

(module Bad
  (val k : int 0)
  (fn f ((x : int)) : int x))

(sig POS
  (val k : {v : int | (> v 0)})
  (val f : (-> (x : int) {r : int | (>= r x)})))

(functor Div ((X : POS))
  (sig (val d : (-> (n : {n : int | (>= n 0)}) int)))
  (fn d ((n : int)) : int (/ n (X.f X.k))))

(module D1 (Div Good))
(module D2 (Div Bad))
