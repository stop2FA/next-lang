(val c : (mutex (Bounded.Cache.t int int)) (Mutex.new (lambda (()) (Bounded.Cache.make ~cap:8 ()))))
(fn main ((u : unit)) : int
  (let ((t (Hashtbl.create 4)))
    (do (Hashtbl.replace t 1 2) (Hashtbl.length t))))
