(fn f ((x : int) (y : {y : int | (= y (Int.abs x))})) : {r : int | (>= r 0)} y)
(fn h ((x : int)) : int (f x (Int.abs x)))
