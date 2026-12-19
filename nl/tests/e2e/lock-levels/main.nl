(val config : (mutex (ref int)) (Mutex.new ~level:10 (lambda ((_ : unit)) (ref 5))))
(val cache : (mutex (ref int)) (Mutex.new ~level:20 (lambda ((_ : unit)) (ref 0))))

(fn lookup ((n : int)) : int
  (Mutex.with_lock config
    (lambda (b)
      (let ((base (deref b)))
        (Mutex.with_lock cache
          (lambda (c)
            (let ((v (+ base n)))
              (do (set! c (+ (deref c) v)) v))))))))

(fn say ((env : Eio.env) (s : string)) : unit
  (Eio.Flow.copy_string (^ s "\n") (Eio.Stdenv.stdout env)))

(fn main ((env : Eio.env)) : unit
  (let ((sum (List.fold_left (lambda ((a : int) (b : int)) (+ a b)) 0
               (Par.with_pool env 2
                 (lambda ((pool : Par.pool))
                   (Par.map pool lookup [1 2 3 4])))))
        (total (Mutex.with_lock cache (lambda (c) (deref c)))))
    (do (say env (^ "sum " (Int.to_string sum)))
        (say env (^ "cache " (Int.to_string total))))))
