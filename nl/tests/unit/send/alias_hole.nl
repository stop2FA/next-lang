(type cb (-> (-> unit unit) unit))
(module M
  (type cb (-> (sendable (-> unit unit)) unit))
  (fn sp ((g : (sendable (-> unit unit)))) : unit ())
  (fn use ((f : cb) (r : (ref int))) : unit (f (lambda ((u : unit)) (set! r 1))))
  (fn go ((r : (ref int))) : unit (use sp r)))
