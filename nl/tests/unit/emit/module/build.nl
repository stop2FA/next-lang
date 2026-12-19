(sig M
  (val quot : (-> int int int))
  (val modulo : (-> int int int))
  (val first : (-> string (option string)))
  (val squares : (-> int (list int))))

(fn quot ((a : int) (b : int)) : int (/ a b))

(fn modulo ((a : int) (b : int)) : int (mod a b))

(fn first ((s : string)) : (option string) (String.sub? s 0 1))

(fn squares ((n : int)) : (list int) (List.init n (lambda ((i : int)) (* i i))))
