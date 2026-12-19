(type (g a) (gadt (G ((x : int)) (g int)))) (type (al a) (g a)) (fn f ((x : (al {k : int | (> k 0)}))) : int 0)
