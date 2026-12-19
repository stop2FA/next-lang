(fn g ((b : (mutex int))) : int
  (Mutex.with_lock b (lambda (y) y)))
(fn f ((a : (mutex int)) (b : (mutex int))) : int (lint-allow nested-lock "order: always a, then b")
  (Mutex.with_lock a (lambda (x) (+ x (g b)))))
