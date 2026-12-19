(fn rebuild ((xs : (list int))) : (list int) (List.fold_right :: xs []))

(fn negs ((xs : (list int))) : (list int) (List.map neg xs))
