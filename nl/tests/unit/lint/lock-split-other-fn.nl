(fn read ((m : (mutex int))) : int
  (Mutex.with_lock m (lambda (v) v)))
(fn write ((m : (mutex int)) (x : int)) : int
  (Mutex.with_lock m (lambda (v) (+ x v))))
(fn both ((m : (mutex int))) : int
  (write m (read m)))
