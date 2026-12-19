(val config : (mutex (ref string))
  (Mutex.new ~level: 10 (lambda ((_ : unit)) (ref "hello"))))

(val cache : (mutex (Bounded.Cache.t string string))
  (Mutex.new ~level: 20 (lambda ((_ : unit)) (Bounded.Cache.make ~cap: 8 ()))))

(fn lookup ((now : Bounded.stamp) (k : string)) : string
  (Mutex.with_lock config
    (lambda (g)
      (let ((greeting (deref g)))
        (Mutex.with_lock cache
          (lambda (c)
            (match (Bounded.Cache.find? c ~now k)
              ((Some v) v)
              (None
                (let ((v (^ greeting (^ " " k))))
                  (let ((_ (Bounded.Cache.add c ~now k v))) v))))))))))

(fn bump ((now : Bounded.stamp) (k : string)) : unit
  (Mutex.with_lock cache
    (lambda (c)
      (match (Bounded.Cache.find? c ~now k)
        ((Some v) (let ((_ (Bounded.Cache.add c ~now k (^ v "!")))) ()))
        (None ())))))

(fn main ((env : Eio.env)) : unit
  (let ((now (Eio.Mono.to-stamp (Eio.Mono.now (Eio.Stdenv.mono-clock env))))
        (a (lookup now "world"))
        (_ (bump now "world"))
        (b (lookup now "world"))
        (c (lookup now "nl")))
    (Eio.Flow.copy_string (String.concat "\n" [a b c ""]) (Eio.Stdenv.stdout env))))
