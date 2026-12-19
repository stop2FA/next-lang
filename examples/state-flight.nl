(type render-error
  (| Backend-down))

(val pages : (Eio.Flight.t string string render-error)
  (Eio.Flight.make ~cap: 64 ~weight: String.length ~max_weight: 524288 ~ttl_ms: 3600000 ()))

(val renders : (atomic int)
  (Atomic.make 0))

(fn render ((mono : Eio.mono) (path : string)) : (result string render-error)
  (let ((_ (Atomic.incr renders)))
    (do (Eio.Mono.sleep mono (Duration.of-ms 10)) (Ok (^ "page " path)))))

(fn say ((env : Eio.env) (s : string)) : unit
  (Eio.Flow.copy_string (^ s "\n") (Eio.Stdenv.stdout env)))

(fn fetch ((mono : Eio.mono) (path : string)) : string
  (match
    (Eio.Flight.get pages
      ~now:
      (Eio.Mono.to-stamp (Eio.Mono.now mono))
      path
      (lambda ((_ : unit)) (render mono path)))
    ((Ok h) h)
    ((Error Backend-down) "backend down")))

(fn main ((env : Eio.env)) : unit
  (let ((mono (Eio.Stdenv.mono-clock env))
        (served (Atomic.make 0))
        (one (lambda ((_ : unit)) (let ((_ (fetch mono "/a"))) (Atomic.incr served)))))
    (do (Eio.Fiber.all [one one one one one])
      (say env
        (String.concat ""
          ["renders " (Int.to_string (Atomic.get renders))
            " served "
            (Int.to_string (Atomic.get served))]))
      (let ((_ (fetch mono "/b"))) (say env (^ "renders " (Int.to_string (Atomic.get renders)))))
      (let ((before (Atomic.get renders))
            (_ (fetch mono "/a")))
        (say env (if (= before (Atomic.get renders)) "hit" "rendered"))))))
