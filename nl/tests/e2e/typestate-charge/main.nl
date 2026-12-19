(module Pay
  (sig
    (type cfg)
    (type pending)
    (type captured)
    (type (charge s) once)
    (type pay-err)
    (val err-text : (-> pay-err string))
    (val create : (-> cfg Idem.key int (Outcome.t (charge pending) pay-err)))
    (val charge-id : (-> (c : (charge pending)) string) (borrow c))
    (val confirm : (-> cfg (charge pending) (result (charge captured) pay-err)))
    (val refund : (-> cfg (charge pending) (result unit pay-err)))
    (val receipt : (-> (charge captured) string))
    (val sandbox : (-> unit cfg))
    (val ledger : (-> cfg string)))
  (type cfg (record (mutable keys : (list string)) (mutable log : (list string))))
  (type pending unit)
  (type captured unit)
  (type (charge s) once (record (cid : string) (minor : int)))
  (type pay-err (record (text : string)))
  (fn err-text ((e : pay-err)) : string (. e text))
  (fn sandbox ((_u : unit)) : cfg {keys [] log []})
  (fn note ((c : cfg) (s : string)) : unit (set! (. c log) (:: s (. c log))))
  (fn ledger ((c : cfg)) : string (String.concat ", " (List.rev (. c log))))

  (fn create ((c : cfg) (k : Idem.key) (minor : int)) : (Outcome.t (charge pending) pay-err)
    (let ((kt (Idem.to-text k))
          (cid (^ "ch-" (Option.value (String.sub? kt 0 8) kt))))
      (if (> minor 50000)
        (Outcome.Refused {text "amount over limit"})
        (if (List.mem kt (. c keys))
          (do (note c (^ "replayed " cid)) (Outcome.Done {cid cid minor minor}))
          (do (set! (. c keys) (:: kt (. c keys)))
              (if (= minor 666)
                (do (note c (^ "authorised " (^ cid " (reply lost)"))) (Outcome.Unknown {text "timeout after write"}))
                (do (note c (^ "authorised " cid)) (Outcome.Done {cid cid minor minor}))))))))
  (fn charge-id ((c : (charge pending))) : string (borrow c) (. c cid))
  (fn confirm ((c : cfg) (ch : (charge pending))) : (result (charge captured) pay-err)
    (match ch
      ({cid minor}
       (if (= minor 4242)
         (do (note c (^ "expired " cid)) (Error {text "hold period expired"}))
         (do (note c (^ "captured " cid)) (Ok {cid cid minor minor}))))))
  (fn refund ((c : cfg) (ch : (charge pending))) : (result unit pay-err)
    (match ch
      ({cid minor}
       (if (= minor 777)
         (Error {text "processor unavailable"})
         (do (note c (^ "released " cid)) (Ok ()))))))
  (fn receipt ((ch : (charge captured))) : string
    (match ch ({cid minor} (^ cid (^ " " (Int.to_string minor)))))))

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

(fn main ((env : Eio.env)) : unit
  (let ((cfg (Pay.sandbox ()))
        (up {rows [] up true})
        (down {rows [] up false}))
    (Eio.Flow.copy_string
      (^ (String.concat "\n"
           [(report (checkout cfg up {order-ref "ord-1" total 1999}))
            (report (checkout cfg down {order-ref "ord-2" total 2500}))
            (report (checkout cfg up {order-ref "ord-3" total 90000}))
            (report (checkout cfg up {order-ref "ord-4" total 666}))
            (report (checkout cfg up {order-ref "ord-4" total 666}))
            (report (checkout cfg up {order-ref "ord-5" total 4242}))
            (report (checkout cfg down {order-ref "ord-6" total 777}))
            (^ "processor: " (Pay.ledger cfg))
            (^ "orders: " (String.concat ", " (List.rev (. up rows))))])
         "\n")
      (Eio.Stdenv.stdout env))))
