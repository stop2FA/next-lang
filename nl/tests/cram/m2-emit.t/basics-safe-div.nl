(fn safe_div ((a : int) (b : int)) : (result int string)
  (if (= b 0)
      (Error "div by zero")
      (Ok (/ a b))))
