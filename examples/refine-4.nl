(measure first ((l : (list int))) : int (match l ([] 0) ((:: h _) h)))

(measure sorted
  ((l : (list int)))
  :
  bool
  (match l
    ([] true)
    ((:: h t) (and (sorted t) (or (= (len t) 0) (<= h (first t)))))))

(fn insert ((x : int) (l : {l : (list int) | (sorted l)})) :
  {v :
    (list int)
    |
    (and (sorted v)
      (= (len v) (+ 1 (len l)))
      (or (= (first v) x) (and (> (len l) 0) (= (first v) (first l)))))}
  (match l
    ([] [x])
    ((:: h t) (if (<= x h) (:: x l) (:: h (insert x t))))))

(test "insert into the empty list" (= (insert 3 []) [3]))

(test "insert in the middle" (= (insert 3 [1 2 4 5]) [1 2 3 4 5]))

(test "insert at both ends" (and (= (insert 0 [1 2]) [0 1 2]) (= (insert 9 [1 2]) [1 2 9])))

(test
  "sorted and first run as program functions; first is meaningful only when len > 0, as the head"
  (and (sorted [1 2 2 3]) (not (sorted [2 1])) (= (first [4 5]) 4)))
