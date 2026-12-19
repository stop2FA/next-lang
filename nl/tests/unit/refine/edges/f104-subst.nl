(fn g ((x : int) (y : {y : int | (> y x)})) : int 0)
(fn f ((x : int) (y : {y : int | (> y x)})) : int (g y x))
