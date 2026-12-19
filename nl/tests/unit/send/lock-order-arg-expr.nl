(val a : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))
(val b : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 2)))
(fn mk ((_ : unit)) : (sendable (-> int int))
  (let ((k (Mutex.with_lock b (lambda (y) y))))
    (lambda (x) (+ x k))))
(fn f ((_ : unit)) : int
  (Mutex.with_lock a (mk ())))
