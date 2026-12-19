(fn spin ((n : int)) : int (partial "hangs on purpose") (spin n))

(test "hangs" (= (spin 0) 0))

(test "after the hang" (= 1 1))
