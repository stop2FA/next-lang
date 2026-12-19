(import Pay (ocaml "nli/payments.nli"))

(type minor
  {v : int | (and (< 0 v) (<= v 100000000))})

(type cart
  (record (order-ref : string) (total : minor)))

(type store
  (record (mutable rows : (list string)) (up : bool)))

(fn save-order ((db : store) (c : cart) (charge-id : string)) : (result unit (| (Storage string)))
  (if (. db up)
    (do (set! (. db rows) (:: (^ (. c order-ref) (^ " " charge-id)) (. db rows))) (Ok ()))
    (Error (Storage "database unavailable"))))

(fn charge-key ((c : cart)) : Idem.key
  (Idem.of-parts [(. c order-ref) "charge"]))

(fn checkout ((cfg : Pay.cfg) (db : store) (c : cart)) :
  (result string
    (| (Refused Pay.pay-err)
      (Unknown Pay.pay-err)
      (Storage string)
      (Capture Pay.pay-err)
      (Stranded string)))
  (let? ((ch (Outcome.to-result (Pay.create cfg (charge-key c) (. c total)))))
    (match (save-order db c (Pay.charge-id ch))
      ((Ok _)
       (match (Pay.confirm cfg ch)
         ((Ok done) (Ok (Pay.receipt done)))
         ((Error e) (Error (Capture e)))))
      ((Error (Storage m))
       (match (Pay.refund cfg ch)
         ((Ok _) (Error (Storage m)))
         ((Error e) (Error (Stranded (^ m (^ "; refund failed: " (Pay.err-text e)))))))))))

(fn report
  ((r :
     (result string
       (| (Refused Pay.pay-err)
         (Unknown Pay.pay-err)
         (Storage string)
         (Capture Pay.pay-err)
         (Stranded string)))))
  :
  string
  (match r
    ((Ok s) (^ "captured " s))
    ((Error (Refused e)) (^ "declined: " (Pay.err-text e)))
    ((Error (Unknown e)) (^ "in doubt, retry with the same key: " (Pay.err-text e)))
    ((Error (Storage m)) (^ "refunded: " m))
    ((Error (Capture e)) (^ "capture failed: " (Pay.err-text e)))
    ((Error (Stranded m)) (^ "stranded: " m))))
