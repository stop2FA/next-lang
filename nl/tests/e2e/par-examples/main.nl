(fn expensive ((k : string)) : int
  (* 2 (String.length k)))

(fn make-cache ((u : unit)) : (mutex (Hashtbl.t string int))
  (Mutex.new (lambda ((u : unit)) (Hashtbl.create 64))))

(fn lookup-or-compute ((cache : (mutex (Hashtbl.t string int))) (k : string)) : int
  (Mutex.with_lock cache
    (lambda (tbl)
      (match (Hashtbl.find? tbl k)
        ((Some v) v)
        (None (let ((v (expensive k))) (do (Hashtbl.replace tbl k v) v)))))))

(test "lookup-or-compute computes then reuses"
  (let ((c (make-cache ()))) (= (+ (lookup-or-compute c "abc") (lookup-or-compute c "abc")) 12)))

(test-io "two branches share the cache"
  (lambda ((env : Eio.env))
    (=
      (Par.with_pool env
        2
        (lambda ((pool : Par.pool))
          (let ((c (make-cache ())))
            (parallel pool (a (lookup-or-compute c "x")) (b (lookup-or-compute c "y")) (+ a b)))))
      4)))

(fn main ((env : Eio.env)) : unit
  (let
    ((sum
       (Par.with_pool env
         2
         (lambda ((pool : Par.pool))
           (let ((c (make-cache ())))
             (parallel pool
               (a (lookup-or-compute c "x"))
               (b (lookup-or-compute c "y"))
               (+ a b)))))))
    (Eio.Flow.copy_string (Int.to_string sum) (Eio.Stdenv.stdout env))))
