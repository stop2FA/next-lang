(type line (record (qty : int (lint-allow unrefined-int "fixture"))))
(fn mk ((l : line) (ls : (list line))) : {r : (list line) | (exists ((x : line)) r (= (. x qty) (. l qty)))}
  (:: l ls))
(fn first_big ((ls : (list line)) (k : int)) : bool
  (requires (exists ((x : line)) ls (> (. x qty) k)))
  (match ls
    ([] (do (assert false) false))
    ((:: h t) (> (. h qty) k))))
