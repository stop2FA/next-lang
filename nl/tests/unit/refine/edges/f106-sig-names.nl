(module M
  (sig (val f : (-> (a : int) (b : {b : int | (> b a)}) int)))
  (fn f ((b : int) (a : {a : int | (> a b)})) : int 0))
(module N
  (sig (val f : (-> (a : int) (b : int) {r : int | (= r a)})))
  (fn f ((b : int) (a : int)) : {r : int | (= r a)} a))
