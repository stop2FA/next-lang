(fn fibers ((u : unit)) : int
  (let ((n (ref 0)))
    (do
      (Eio.Fiber.both (lambda ((u : unit)) (set! n (+ (deref n) 1)))
        (lambda ((u : unit)) (set! n (+ (deref n) 1))))
      (deref n))))

(test-io "both fibers run" (lambda ((env : Eio.env)) (= (fibers ()) 2)))

(test-io "fibers is repeatable" (lambda ((env : Eio.env)) (= (+ (fibers ()) (fibers ())) 4)))
