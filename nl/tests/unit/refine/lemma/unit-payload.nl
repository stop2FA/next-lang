(type w (| (W {u : unit | false})))
(fn mk ((n : int)) : w (W ()))
(fn use ((x : w)) : {r : int | (= r 1)} (match x ((W u) 0)))
