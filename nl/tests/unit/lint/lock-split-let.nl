(fn f ((m : (mutex int))) : int
  (let ((x (Mutex.with_lock m (lambda (v) v))))
    (Mutex.with_lock m (lambda (v) (+ x v)))))
