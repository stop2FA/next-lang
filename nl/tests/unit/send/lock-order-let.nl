(fn f ((_ : unit)) : int
  (let ((a (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))
        (b (Mutex.new ~level:10 (lambda ((_ : unit)) 2))))
    (Mutex.with_lock a (lambda (x) (+ x (Mutex.with_lock b (lambda (y) y)))))))
