(fn binder-unused ((m : (mutex int))) : int
  (let ((x (Mutex.with_lock m (lambda (v) v))))
    (+ x (Mutex.with_lock m (lambda (v) v)))))
(fn two-mutexes ((a : (mutex int)) (b : (mutex int))) : int
  (let ((x (Mutex.with_lock a (lambda (v) v))))
    (Mutex.with_lock b (lambda (v) (+ x v)))))
(fn one-swap ((m : (mutex int))) : int
  (Mutex.swap_lock m (lambda (v) (tuple (+ v 1) v))))
