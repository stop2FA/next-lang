(fn length ((l : (list a))) : int
  (match l
    ([] 0)
    ((:: _ t) (+ 1 (length t)))))

(test "length of empty" (= (length []) 0))

(test "length of three" (= (length [1 2 3]) 3))

(test "length of strings" (= (length ["a" "b"]) 2))
