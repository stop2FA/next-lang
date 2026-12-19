(fn bad ((n : int)) : {u : unit | false} ())
(fn boom ((n : int)) : {r : int | (= r 1)} (do (bad n) 0))
