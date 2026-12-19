(sig Half
  (val half : (-> int int)))

(fn half ((n : int)) : int (/ n 2))

(test "half" (= (half 4) 2))
