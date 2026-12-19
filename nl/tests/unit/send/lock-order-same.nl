(val a : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 1)))
(fn f ((_ : unit)) : int
  (Mutex.with_lock a (lambda (x) (+ x (Mutex.with_lock a (lambda (y) y))))))
