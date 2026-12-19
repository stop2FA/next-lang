(fn f ((u : unit)) : (list int) (List.map (/ 10) [0]))
(test "t" (= (f ()) [1]))
