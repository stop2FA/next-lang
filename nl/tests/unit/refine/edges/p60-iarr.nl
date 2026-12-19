(type nat {v : int | (<= 0 v)})
(fn f ((l : (list nat))) : (array nat) (Array.of_list l))
