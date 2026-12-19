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

(fn show ((s : string)) : string
  (match (parse-port s)
    ((Ok p) (^ "ok " (Int.to_string p)))
    ((Error (BadInt b)) (^ "bad int " b))
    ((Error (OutOfRange n)) (^ "out of range " (Int.to_string n)))))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (^ (String.concat "\n" (List.map show ["80" "abc" "70000" "0x10"])) "\n")
    (Eio.Stdenv.stdout env)))
