(measure all_le ((l : (list int)) (k : int)) : bool
  (match l ([] true) ((:: h t) (and (<= h k) (all_le t k)))))

(measure first ((l : (list int))) : int
  (match l ([] 0) ((:: h _) h)))

(measure sorted ((l : (list int))) : bool
  (match l
    ([] true)
    ((:: h t) (and (sorted t) (or (= (List.length t) 0) (<= h (first t)))))))

(fn insert ((x : int) (l : {l : (list int) | (sorted l)}))
  : {v : (list int) | (and (sorted v)
                           (= (len v) (+ 1 (len l)))
                           (or (= (first v) x)
                               (and (> (len l) 0) (= (first v) (first l)))))}
  (match l
    ([] [x])
    ((:: h t)
     (if (<= x h)
         (:: x l)
         (:: h (insert x t))))))
