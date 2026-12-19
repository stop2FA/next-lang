(val a : (mutex int) (Mutex.new ~level:20 (lambda ((_ : unit)) 1)))
(val b : (mutex int) (Mutex.new ~level:10 (lambda ((_ : unit)) 2)))
(fn later ((s : int) (t : int)) : int
  (+ s (+ t (Mutex.with_lock b (lambda (y) y)))))
(fn f ((_ : unit)) : (sendable (-> int int))
  (Mutex.with_lock a (lambda (s) (later s))))
