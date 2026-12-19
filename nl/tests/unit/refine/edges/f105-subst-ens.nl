(fn g ((x : int) (y : int)) : {r : int | (= r y)} y)
(fn f ((x : int) (y : int)) : {r : int | (= r y)} (g y x))
