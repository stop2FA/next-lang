(fn add ((x : int) (y : int)) : int
  (+ x y))

(val three : int
  (add 1 2))

(test "add" (= (add 1 2) 3))
