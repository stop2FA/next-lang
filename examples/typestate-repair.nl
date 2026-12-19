(import Parts (ocaml "nli/parts.nli"))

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
