(type tree (| (Leaf int) (Node int (list tree))))

(measure size ((t : tree)) : int
  (match t ((Leaf _) 1) ((Node _ f) (+ 1 (size-forest f)))))

(measure size-forest ((f : (list tree))) : int
  (match f ([] 0) ((:: h r) (+ (size h) (size-forest r)))))
