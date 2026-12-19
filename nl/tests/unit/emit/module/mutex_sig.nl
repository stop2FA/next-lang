(sig M
  (val cache : (mutex int)))

(val cache : (mutex int) (Mutex.new (lambda ((u : unit)) 0)))
