(fn tok ((n : int)) : {u : unit | false} ())
(lemma bad ((n : int)) (ensures false) (tok n))
(fn boom ((n : int)) : {r : int | (= r 1)} (do (bad n) 0))
