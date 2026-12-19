(fn rle ((l : (list char))) : (list (tuple char int))
  (match l
    ([] [])
    ((:: c rest)
      (match (rle rest)
        ([] [(tuple c 1)])
        ((:: (tuple c2 n) tl) (when (= c c2))
          (:: (tuple c (+ n 1)) tl))
        (r (:: (tuple c 1) r))))))
