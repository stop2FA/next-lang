(module Parts
  (sig
    (type cfg)
    (type supply-err)
    (val err-text : (-> supply-err string))
    (type hold)
    (val hold-ref : (-> hold string))
    (val hold-stock : (-> hold string))
    (type crate once)
    (val unpack : (-> crate string))
    (val price : (-> cfg string (Outcome.t int supply-err)))
    (val reserve : (-> cfg Idem.key string (Outcome.t hold supply-err)))
    (val release : (-> cfg string (Outcome.t unit supply-err)))
    (val collect : (-> cfg string (Outcome.t crate supply-err)))
    (val sandbox : (-> unit cfg))
    (val wire-log : (-> cfg string)))
  (type cfg (record (mutable keys : (list string)) (mutable log : (list string))))
  (type supply-err (record (text : string)))
  (type hold (record (href : string) (st : string)))
  (type crate once (record (serial : string)))
  (fn err-text ((e : supply-err)) : string (. e text))
  (fn hold-ref ((h : hold)) : string (. h href))
  (fn hold-stock ((h : hold)) : string (. h st))
  (fn unpack ((c : crate)) : string (match c ({serial} serial)))
  (fn sandbox ((_u : unit)) : cfg {keys [] log []})
  (fn note ((c : cfg) (s : string)) : unit (set! (. c log) (:: s (. c log))))
  (fn wire-log ((c : cfg)) : string (String.concat "\n" (List.rev (. c log))))
  (fn price ((c : cfg) (part : string)) : (Outcome.t int supply-err)
    (do (note c (^ "PRICE " part))
        (match part
          ("chain" (Outcome.Done 2400))
          ("wheel" (Outcome.Done 9500))
          ("cassette" (Outcome.Done 5200))
          ("derailleur" (Outcome.Done 6500))
          ("tyre" (Outcome.Done 3000))
          ("headset" (Outcome.Done 4100))
          ("bottom-bracket" (Outcome.Done 3800))
          ("saddle" (Outcome.Done 2000))
          ("dynamo" (Outcome.Unknown {text "price list timed out"}))
          (_ (Outcome.Refused {text "no such part"})))))
  (fn reserve ((c : cfg) (k : Idem.key) (part : string)) : (Outcome.t hold supply-err)
    (let ((kt (Idem.to-text k))
          (again (List.mem kt (. c keys))))
      (do (note c (String.concat " " ["HOLD" part "key" (Option.value (String.sub? kt 0 10) kt)]))
          (set! (. c keys) (:: kt (. c keys)))
          (match part
            ("tyre" (if again (Outcome.Done {href "h-tyre" st "in_stock"}) (Outcome.Unknown {text "no reply"})))
            ("headset" (Outcome.Unknown {text "no reply"}))
            ("cassette" (Outcome.Done {href "h-cassette" st "on_order"}))
            ("derailleur" (Outcome.Done {href "h-derailleur" st "discontinued"}))
            ("bottom-bracket" (Outcome.Done {href "h-bb" st "recalled"}))
            ("saddle" (Outcome.Refused {text "trade account paused"}))
            (_ (Outcome.Done {href (^ "h-" part) st "in_stock"}))))))
  (fn release ((c : cfg) (r : string)) : (Outcome.t unit supply-err)
    (do (note c (^ "RELEASE " r)) (Outcome.Done ())))
  (fn collect ((c : cfg) (r : string)) : (Outcome.t crate supply-err)
    (do (note c (^ "COLLECT " r))
        (match r
          ("h-cassette" (Outcome.Refused {text "not delivered"}))
          ("h-bb" (Outcome.Unknown {text "van late"}))
          (_ (Outcome.Done {serial (^ "sn" (Option.value (String.sub? r 1 (- (String.length r) 1)) r))}))))))

(type stock
  (| (In-stock (key "in_stock"))
    (On-order (key "on_order"))
    (Discontinued (key "discontinued"))
    (Unknown string))
  (derive yojson))

(fn stock-of ((s : string)) : stock
  (match (stock-of-yojson (Yojson.Safe.make (Yojson.Safe.String s)))
    ((Ok st) st)
    ((Error _) (Unknown s))))

(fn stock-label ((st : stock)) : string
  (match st
    ((Unknown s) (^ "unrecognised " s))
    (_ (match (Yojson.Safe.view (stock-to-yojson st)) ((Yojson.Safe.String s) s) (_ "?")))))

(type pence
  {p : int | (and (< 0 p) (<= p 250000))})

(type cost
  {c : int | (and (<= 0 c) (<= c 250000))})

(type booked
  (| Booked))

(type quoted
  (| Quoted))

(type waiting
  (| Waiting))

(type ready
  (| Ready))

(type parked
  (| Parked))

(module Bike
  (sig (type (bike s) once)
    (type consent once)
    (type assessed
      once
      (| (Agreed consent) (Over-budget (bike parked) int) (Unpriced (bike booked) string)))
    (type reserved
      once
      (| (Held (bike waiting) stock) (Unavailable (bike parked) string) (Unanswered consent)))
    (val book-in : (-> string string string pence (bike booked)))
    (val assess : (-> Parts.cfg (bike booked) assessed))
    (val reserve : (-> Parts.cfg consent reserved))
    (val fit : (-> Parts.cfg (bike waiting) (result (bike ready) (bike waiting))))
    (val frame-of : (-> (b : (bike s)) string) (borrow b))
    (val collect : (-> (bike ready) string))
    (val on-hold : (-> (bike waiting) string))
    (val hand-back : (-> (bike parked) string))
    (val unbooked : (-> (bike booked) string))
    (val withdraw : (-> consent string)))
  (type (bike s)
    once
    (record (owner : string)
      (frame : string)
      (part : string)
      (budget : pence)
      (price : cost)
      (ref : string)))
  (type consent once (record (approved : (bike quoted)) (margin : int)))
  (type assessed
    once
    (| (Agreed consent) (Over-budget (bike parked) int) (Unpriced (bike booked) string)))
  (type reserved
    once
    (| (Held (bike waiting) stock) (Unavailable (bike parked) string) (Unanswered consent)))
  (fn move ((b : (bike a))) : (bike c)
    (match b
      ({owner frame part budget price ref}
       {owner owner frame frame part part budget budget price price ref ref})))
  (fn priced ((b : (bike a)) (p : cost)) : (bike c)
    (match b
      ({owner frame part budget} {owner owner frame frame part part budget budget price p ref ""})))
  (fn tagged ((b : (bike a)) (r : string)) : (bike c)
    (match b
      ({owner frame part budget price}
       {owner owner frame frame part part budget budget price price ref r})))
  (fn book-in ((owner : string) (frame : string) (part : string) (budget : pence)) : (bike booked)
    {owner owner frame frame part part budget budget price 0 ref ""})
  (fn frame-of ((b : (bike s))) : string (borrow b) (. b frame))
  (fn part-of ((b : (bike s))) : string (borrow b) (. b part))
  (fn ref-of ((b : (bike s))) : string (borrow b) (. b ref))
  (fn budget-of ((b : (bike s))) : int (borrow b) (. b budget))
  (fn hold-key ((b : (bike s))) : Idem.key
    (borrow b)
    (Idem.of-parts [(. b frame) (. b part) "hold"]))
  (fn assess ((cfg : Parts.cfg) (b : (bike booked))) : assessed
    (match (Parts.price cfg (part-of b))
      ((Outcome.Done p)
       (if (and (>= p 0) (<= p 250000))
         (let ((spare (- (budget-of b) p)))
           (if (>= spare 0)
             (Agreed {approved (priced b p) margin spare})
             (Over-budget (priced b p) (- 0 spare))))
         (Unpriced b "price out of range")))
      ((Outcome.Refused e) (Unpriced b (Parts.err-text e)))
      ((Outcome.Unknown e) (Unpriced b (Parts.err-text e)))))
  (fn attempt ((cfg : Parts.cfg) (k : Idem.key) (part : string) (left : {n : int | (>= n 0)})) :
    (Outcome.t Parts.hold Parts.supply-err)
    (decreases left)
    (match (Parts.reserve cfg k part)
      ((Outcome.Done h) (Outcome.Done h))
      ((Outcome.Refused e) (Outcome.Refused e))
      ((Outcome.Unknown e) (if (> left 0) (attempt cfg k part (- left 1)) (Outcome.Unknown e)))))
  (fn reserve ((cfg : Parts.cfg) (c : consent)) : reserved
    (match c
      ({approved margin}
       (match (attempt cfg (hold-key approved) (part-of approved) 2)
         ((Outcome.Done h)
          (match (stock-of (Parts.hold-stock h))
            (Discontinued
              (let
                ((note (match (Parts.release cfg (Parts.hold-ref h))
                         ((Outcome.Done _) "hold released")
                         ((Outcome.Refused _) "release refused")
                         ((Outcome.Unknown _) "release unconfirmed"))))
                (Unavailable (move approved) (^ "discontinued, " note))))
            (st (Held (tagged approved (Parts.hold-ref h)) st))))
         ((Outcome.Refused e) (Unavailable (move approved) (Parts.err-text e)))
         ((Outcome.Unknown _) (Unanswered {approved approved margin margin}))))))
  (fn fit ((cfg : Parts.cfg) (b : (bike waiting))) : (result (bike ready) (bike waiting))
    (match (Parts.collect cfg (ref-of b))
      ((Outcome.Done crate) (Ok (tagged b (Parts.unpack crate))))
      ((Outcome.Refused _) (Error b))
      ((Outcome.Unknown _) (Error b))))
  (fn card ((b : (bike s)) (what : string)) : string
    (match b
      ({owner frame price ref}
       (String.concat ""
         [frame " ("
           owner
           ") "
           what
           (if (= price 0) "" (^ ", price " (Int.to_string price)))
           (if (= ref "") "" (^ ", ref " ref))]))))
  (fn collect ((b : (bike ready))) : string (card b "ready to collect"))
  (fn on-hold ((b : (bike waiting))) : string (card b "on the stand"))
  (fn hand-back ((b : (bike parked))) : string (card b "handed back unrepaired"))
  (fn unbooked ((b : (bike booked))) : string (card b "still booked in"))
  (fn withdraw ((c : consent)) : string
    (match c
      ({approved margin}
       (^ (card approved "awaits the supplier") (^ ", margin " (Int.to_string margin)))))))

(fn settle ((cfg : Parts.cfg) (r : Bike.reserved)) : string
  (match r
    ((Bike.Held w st)
     (match (Bike.fit cfg w)
       ((Ok b) (Bike.collect b))
       ((Error w2) (^ (Bike.on-hold w2) (^ ", part " (stock-label st))))))
    ((Bike.Unavailable p why) (^ (Bike.hand-back p) (^ ": " why)))
    ((Bike.Unanswered c) (^ "supplier silent: " (Bike.withdraw c)))))

(fn service ((cfg : Parts.cfg) (owner : string) (frame : string) (part : string) (budget : pence)) :
  string
  (match (Bike.assess cfg (Bike.book-in owner frame part budget))
    ((Bike.Agreed c) (settle cfg (Bike.reserve cfg c)))
    ((Bike.Over-budget p short)
     (^ (Bike.hand-back p) (^ ": over budget by " (Int.to_string short))))
    ((Bike.Unpriced b why) (^ "no price (" (^ why (^ "): " (Bike.unbooked b)))))))

(fn main ((env : Eio.env)) : unit
  (let ((cfg (Parts.sandbox ()))
        (k (Idem.to-text (Idem.of-parts ["fr-106" "tyre" "hold"]))))
    (Eio.Flow.copy_string
      (^ (String.concat "\n"
           [(stock-label (stock-of "on_order"))
            (stock-label (stock-of "recalled"))
            (^ "hold key length " (Int.to_string (String.length k)))
            (if (= k (Idem.to-text (Idem.of-parts ["fr-106" "chain" "hold"]))) "one key per frame" "one key per frame and part")
            (service cfg "ana" "fr-101" "chain" 5000)
            (service cfg "bo" "fr-102" "wheel" 6000)
            (service cfg "cy" "fr-103" "hub" 4000)
            (service cfg "dee" "fr-104" "cassette" 8000)
            (service cfg "ana" "fr-105" "derailleur" 7000)
            (service cfg "bo" "fr-106" "tyre" 4000)
            (service cfg "cy" "fr-107" "headset" 4500)
            (service cfg "dee" "fr-108" "dynamo" 3000)
            (service cfg "eve" "fr-109" "bottom-bracket" 4000)
            (service cfg "ana" "fr-110" "saddle" 2500)
            "-- supplier --"
            (Parts.wire-log cfg)])
         "\n")
      (Eio.Stdenv.stdout env))))
