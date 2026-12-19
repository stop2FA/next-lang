(fn down ((n : int)) : int (decreases n) (requires (>= n 0)) (if (= n 0) 0 (down (- n 1))))
