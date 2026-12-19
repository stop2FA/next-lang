(fn f ((l : (list int))) : int (match l ((as (:: h t) whole) (/ 1 (- (List.length whole) 1))) ([] 0)))
