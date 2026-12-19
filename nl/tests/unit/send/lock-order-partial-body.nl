(val a : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))
(val b : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 2)))
(fn inner ((k : int) (x : int)) : int
  (+ k (+ x (Mutex.with_lock b (lambda (y) y)))))
(fn f ((_ : unit)) : int
  (Mutex.with_lock a (inner 1)))
