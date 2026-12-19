(fn leak ((m : (mutex (Hashtbl.t string int)))) : (Hashtbl.t string int)
  (Mutex.with_lock m (lambda (tbl) tbl)))
