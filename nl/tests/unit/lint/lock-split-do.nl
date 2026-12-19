(fn f ((m : (mutex int))) : int
  (let ((r (do (Mutex.with_lock m (lambda (v) ())) 5)))
    (Mutex.with_lock m (lambda (v) r))))
