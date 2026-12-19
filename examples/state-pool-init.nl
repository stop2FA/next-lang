(type pool
  (record (host : string) (slot : (mutex (option string))) (opened : (atomic int))))

(val pool : (Lazy.t pool)
  (Lazy.cell
    (lambda (()) {host "db.internal" slot (Mutex.new (lambda (()) None)) opened (Atomic.make 0)})))

(fn open-connection ((p : pool)) : string
  (^ (. p host) (^ "#" (Int.to_string (Atomic.fetch_and_add (. p opened) 1)))))

(fn connection ((p : pool)) : string
  (Mutex.swap_lock (. p slot)
    (lambda (s)
      (match s
        ((Some c) (tuple s c))
        (None (let ((c (open-connection p))) (tuple (Some c) c)))))))

(fn opened ((p : pool)) : int
  (Atomic.get (. p opened)))

(test "get-or-create is one critical section: the second call reuses the first call's connection"
  (let ((p (Lazy.force pool))
        (a (connection p))
        (b (connection p)))
    (and (= a b) (= (opened p) 1))))

(test "the pool is built once" (= (. (Lazy.force pool) host) "db.internal"))

(fn main ((env : Eio.env)) : unit
  (let ((p (Lazy.force pool))
        (a (connection p))
        (b (connection p)))
    (Eio.Flow.copy_string
      (String.concat "\n"
        [(^ "first " a) (^ "second " b) (^ "opened " (Int.to_string (opened p))) ""])
      (Eio.Stdenv.stdout env))))
