(fn f ((m : (mutex int))) : int (lint-allow split-critical-section "the value is a monotone counter")
  (let ((x (Mutex.with_lock m (lambda (v) v))))
    (Mutex.with_lock m (lambda (v) (+ x v)))))
