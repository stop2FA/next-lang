(fn get-or-insert ((m : (mutex (Hashtbl.t string int))) (k : string)) : int
  (match (Mutex.with_lock m (lambda (t) (Hashtbl.find? t k)))
    ((Some c) c)
    (None (Mutex.with_lock m (lambda (t) (do (Hashtbl.replace t k 1) 1))))))
