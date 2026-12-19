(sig M
  (val lookup : (-> int (option int))))

(val cache : (mutex (Hashtbl.t int int)) (lint-allow unbounded-global-table "test fixture: Guard inlining") (Mutex.new (lambda ((_ : unit)) (Hashtbl.create 16))))

(fn lookup ((k : int)) : (option int)
  (Mutex.with_lock cache (lambda (tbl) (Hashtbl.find? tbl k))))
