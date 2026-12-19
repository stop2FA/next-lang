(fn parse-int ((s : string)) : (result int (| (BadInt string)))
  (match (Int.of_string? s)
    ((Some n) (Ok n))
    (None (Error (BadInt s)))))

(fn check-range ((n : int)) : (result int (| (OutOfRange int)))
  (if (and (>= n 1) (<= n 65535)) (Ok n) (Error (OutOfRange n))))

(fn parse-port ((s : string)) : (result int (| (BadInt string) (OutOfRange int)))
  (let? ((n (parse-int s))
         (p (check-range n)))
    (Ok (+ p 1))))
