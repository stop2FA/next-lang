(sig M
  (val f : (-> (mutex int) int)))

(fn f ((m : (mutex int))) : int (Mutex.with_lock m (lambda (n) n)))
