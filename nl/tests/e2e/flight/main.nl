(fn say ((env : Eio.env) (s : string)) : unit
  (Eio.Flow.copy_string (^ s "\n") (Eio.Stdenv.stdout env)))

(fn n ((a : (atomic int))) : string (Int.to_string (Atomic.get a)))

(fn shown ((r : (result string string))) : string
  (match r ((Ok v) v) ((Error e) (^ "error " e))))

(fn slow ((mono : Eio.mono) (counter : (atomic int)) (r : (result string string))) : (-> unit (result string string))
  (lambda ((_ : unit))
    (let ((_ (Atomic.incr counter)))
      (do (Eio.Mono.sleep mono (Duration.of-ms 10)) r))))

(fn crowd ((fl : (Eio.Flight.t string string string)) (mono : Eio.mono) (counter : (atomic int)) (oks : (atomic int)) (errs : (atomic int))
           (key : string) (r : (result string string))) : unit
  (let ((one (lambda ((_ : unit))
               (match (Eio.Flight.get fl ~now:(Eio.Mono.to-stamp (Eio.Mono.now mono)) key (slow mono counter r))
                 ((Ok _) (Atomic.incr oks))
                 ((Error _) (Atomic.incr errs))))))
    (Eio.Fiber.all [one one one one one])))

(fn get1 ((fl : (Eio.Flight.t string string string)) (mono : Eio.mono) (counter : (atomic int)) (key : string)) : string
  (shown (Eio.Flight.get fl ~now:(Eio.Mono.to-stamp (Eio.Mono.now mono)) key (slow mono counter (Ok (^ "page " key))))))

(fn hit ((r : (option string))) : string
  (match r ((Some v) (^ "hit " v)) (None "miss")))

(fn main ((env : Eio.env)) : unit
  (let ((mono (Eio.Stdenv.mono-clock env))
        (base (Eio.Mono.now (Eio.Stdenv.mono-clock env)))
        (at (lambda ((ms : int)) (Eio.Mono.to-stamp (Eio.Mono.add base (Duration.of-ms ms)))))
        (fl (Eio.Flight.make ~cap:8 ()))
        (renders (Atomic.make 0))
        (oks (Atomic.make 0))
        (errs (Atomic.make 0)))
    (do

      (crowd fl mono renders oks errs "/a" (Ok "page /a"))
      (say env (String.concat "" ["renders " (n renders) " served " (n oks) " in-flight " (Int.to_string (Eio.Flight.in-flight fl))]))
      (say env (get1 fl mono renders "/b"))
      (say env (^ "renders " (n renders)))
      (say env (get1 fl mono renders "/a"))
      (say env (String.concat "" ["renders " (n renders) " length " (Int.to_string (Eio.Flight.length fl))]))

      (let ((ef (Eio.Flight.make ~cap:8 ()))
            (eruns (Atomic.make 0))
            (eoks (Atomic.make 0))
            (eerrs (Atomic.make 0)))
        (do (crowd ef mono eruns eoks eerrs "/e" (Error "boom"))
            (say env (String.concat "" ["errors " (n eerrs) " cached " (Int.to_string (Eio.Flight.length ef)) " computes " (n eruns) " in-flight " (Int.to_string (Eio.Flight.in-flight ef))]))
            (let ((again (Atomic.make 0)))
              (do (say env (get1 ef mono again "/e"))
                  (say env (String.concat "" ["renders " (n again) " cached " (Int.to_string (Eio.Flight.length ef))]))))))

      (let ((df (Eio.Flight.make ~cap:8 ()))
            (druns (Atomic.make 0))
            (dgot (Atomic.make 0))
            (k (lambda ((key : string))
                 (lambda ((_ : unit))
                   (let ((_ (get1 df mono druns key))) (Atomic.incr dgot))))))
        (do (Eio.Fiber.all [(k "x") (k "y") (k "z")])
            (say env (String.concat "" ["distinct computes " (n druns) " got " (n dgot) " length " (Int.to_string (Eio.Flight.length df)) " in-flight " (Int.to_string (Eio.Flight.in-flight df))]))))

      (let ((hf (Eio.Flight.make ~cap:8 ~weight:String.length ~max_weight:8 ()))
            (hruns (Atomic.make 0)))
        (do (say env (shown (Eio.Flight.get hf ~now:(at 0) "small" (slow mono hruns (Ok "abc")))))
            (say env (^ "length " (Int.to_string (Eio.Flight.length hf))))
            (say env (shown (Eio.Flight.get hf ~now:(at 0) "big" (slow mono hruns (Ok "123456789")))))
            (say env (^ "length " (Int.to_string (Eio.Flight.length hf))))
            (say env (shown (Eio.Flight.get hf ~now:(at 0) "big" (slow mono hruns (Ok "123456789")))))
            (say env (String.concat "" ["computes " (n hruns) " length " (Int.to_string (Eio.Flight.length hf))]))))

      (let ((tf (Eio.Flight.make ~cap:8 ~ttl_ms:100 ()))
            (truns (Atomic.make 0)))
        (do (say env (shown (Eio.Flight.get tf ~now:(at 0) "t" (slow mono truns (Ok "v1")))))
            (say env (^ "find@99 " (hit (Eio.Flight.find? tf ~now:(at 99) "t"))))
            (say env (^ "find@100 " (hit (Eio.Flight.find? tf ~now:(at 100) "t"))))
            (say env (shown (Eio.Flight.get tf ~now:(at 200) "t" (slow mono truns (Ok "v2")))))
            (say env (String.concat "" ["computes " (n truns) " length " (Int.to_string (Eio.Flight.length tf))])))))))
