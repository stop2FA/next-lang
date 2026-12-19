(type rose (| Leaf (Rose int (list rose))) (derive gen show))

(fn size ((r : rose)) : int
  (match r (Leaf 1) ((Rose _ cs) (+ 1 (List.fold_left (lambda ((acc : int) (c : rose)) (+ acc (size c))) 0 cs)))))

(property "rose is small" ((r gen-rose)) (< (size r) 10000))
