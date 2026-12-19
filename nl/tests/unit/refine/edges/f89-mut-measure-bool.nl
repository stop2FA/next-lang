(type t (record (mutable left : int)))
(measure pos ((c : t)) : bool (match c ({left} (> left 0))))
(fn f ((c : t)) : int
  (let ((a (pos c)))
    (do (set! (. c left) -5)
        (let ((b (pos c)))
          (if (= a b) 1 (/ 10 0))))))
(fn main ((u : unit)) : int (f {left 5}))
(test "runs" (= (main ()) 1))
