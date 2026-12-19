(fn remember ((c : (Pool.conn Pool.out))) : (option (Pool.conn Pool.out)) (borrow c)
  (Some c))
