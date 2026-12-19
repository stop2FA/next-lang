(val k : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))
(val other : (mutex int) (Mutex.new ~level:30 (lambda ((_ : unit)) 2)))
(fn g ((m : (mutex int))) : int
  (Mutex.with_lock m (lambda (y) y)))
(fn f ((_ : unit)) : int
  (let ((m (Mutex.new ~level:10 (lambda ((_ : unit)) 0))))
    (Mutex.with_lock k (lambda (x) (+ x (g other))))))
