(type cb (-> (-> unit unit) unit))
(module M
  (type cb (-> (sendable (-> unit unit)) unit))
  (fn sp ((g : (sendable (-> unit unit)))) : unit ())
  (fn use2 ((f : cb)) : unit (f (lambda ((u : unit)) ())))
  (fn go ((u : unit)) : unit (use2 sp)))
