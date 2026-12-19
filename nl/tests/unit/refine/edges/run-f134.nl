(fn f ((l : (list int))) : int (List.fold_left mod 10 l))
(test "t" (= (f [0]) 1))
