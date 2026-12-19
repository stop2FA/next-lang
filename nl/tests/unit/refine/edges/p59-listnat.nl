(type nat {v : int | (<= 0 v)})
(fn f ((l : (list nat))) : (list nat) (List.rev l))
(fn g ((l : (list nat))) : int (List.length l))
(fn h ((l : (list nat))) : (list nat) (List.map (lambda ((x : nat)) (+ x 0)) l))
