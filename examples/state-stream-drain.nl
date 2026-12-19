(val q : (Stream.t int)
  (Stream.make 16))

(fn say ((env : Eio.env) (s : string)) : unit
  (Eio.Flow.copy_string (^ s "\n") (Eio.Stdenv.stdout env)))

(fn produce ((env : Eio.env) (i : int) (left : int)) : unit
  (decreases left)
  (if (<= left 0)
    ()
    (do (if (Stream.try-add? q i) () (say env (^ "busy " (Int.to_string i))))
      (produce env (+ i 1) (- left 1)))))

(fn drain ((env : Eio.env) (mono : Eio.mono) (left : int)) : unit
  (decreases left)
  (if (<= left 0)
    ()
    (let ((v (Eio.Stream.take q)))
      (do (say env (^ "took " (Int.to_string v)))
        (Eio.Mono.sleep mono (Duration.of-ms 10))
        (drain env mono (- left 1))))))

(fn main ((env : Eio.env)) : unit
  (do (produce env 1 20)
    (say env (^ "queued " (Int.to_string (Stream.length q))))
    (Eio.Switch.run
      (lambda ((sw : Eio.sw))
        (Eio.Fiber.fork sw
          (lambda ((u : unit)) (drain env (Eio.Stdenv.mono-clock env) (Stream.length q))))))
    (say env (^ "left " (Int.to_string (Stream.length q))))))
