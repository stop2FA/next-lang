(fn keep ((p : Pool.pool)) : (Pool.conn Pool.out)
  (with-conn p (lambda ((c : (Pool.conn Pool.out))) (tuple (Pool.acquire p) c))))
