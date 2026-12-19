(fn f ((a : (mutex int)) (b : (mutex int))) : int
  (let ((wl Mutex.with_lock))
    (wl a (lambda (x) (+ x (wl b (lambda (y) y)))))))
