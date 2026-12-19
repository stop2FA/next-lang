(fn merge ((a : (list int)) (b : (list int))) : (list int)
  (match a
    ([] b)
    ((:: x xs)
      (match b
        ([] a)
        ((:: y ys)
          (if (<= x y)
              (:: x (merge xs b))
              (:: y (merge a ys))))))))
