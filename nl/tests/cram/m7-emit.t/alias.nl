(type (p a) (tuple a a))
(type (box x) (gadt (C ((x : (p b))) (box (p b))) (D ((n : int)) (box int))))
(fn unb ((v : (box c))) : int (match v ((C _) 0) ((D n) n)))
(val w : (box (p int)) (C (tuple 1 2)))
