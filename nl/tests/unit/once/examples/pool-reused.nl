(fn with-conn-1 ((p : Pool.pool) (k : (-> (Pool.conn Pool.out) a))) : a
  (let ((c (Pool.acquire p)))
    (let ((r (k c)))
      (do (Pool.release p c) r))))
