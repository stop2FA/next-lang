(fn leak2 ((m : (mutex (Hashtbl.t string int))) (k : (domain_local (Hashtbl.t string int)))) : unit
  (Mutex.with_lock m (lambda (tbl) (Par.Dls.set k tbl))))
