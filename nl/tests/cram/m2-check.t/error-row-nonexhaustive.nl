(fn f ((r : (result int (| NotFound (Invalid string))))) : int
  (match r ((Ok v) v) ((Error NotFound) 0)))
