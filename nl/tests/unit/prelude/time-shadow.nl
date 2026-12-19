(module X
  (module Datetime
    (type (t a) (record (v : a)) (derive show))
    (fn mk ((n : int)) : (t int) {v n}))
  (type r (record (x : (Datetime.t int))) (derive show))
  (fn s ((u : unit)) : string (show-r {x (Datetime.mk 7)})))

(test "the shadowing module's show is derived" (= (X.s ()) "{ x = { v = 7 } }"))
