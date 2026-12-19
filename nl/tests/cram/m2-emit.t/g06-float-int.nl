(fn avg ((a : int) (b : int)) : float
  (/. (+. (Float.of_int a) (Float.of_int b)) 2.0))

(fn sum ((a : int) (b : int)) : int (+ a b))
