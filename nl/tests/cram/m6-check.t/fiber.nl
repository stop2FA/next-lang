(fn f ((pool : Par.pool) (p : (Par.promise unit))) : unit
  (Eio.Fiber.both (lambda ((u : unit)) (Par.join pool p)) (lambda ((u : unit)) ())))
