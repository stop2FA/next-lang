(type minute {m : int | (and (<= 0 m) (<= m 10080))})

(type batch
  (record (flour : Decimal.ticks) (hydration : Decimal.bp) (hours : Decimal.micros))
  (derive show eq yojson))

(fn ready-at ((mixed : minute) (rest : minute)) : minute
  (requires (<= (+ mixed rest) 10080))
  (+ mixed rest))

(fn water-for ((flour : Decimal.ticks) (h : Decimal.bp)) : int
  (requires (and (<= 5000 h) (<= h 10000)))
  (ensures (and (<= 0 result) (<= result flour)))
  (Decimal.mul-bp-ticks flour h))

(fn oven-slot ((ready : minute) (free : minute)) :
  (option {v : int | (and (<= ready v) (<= v (+ ready 45)))})
  (if (<= free ready) (Some ready) (if (<= free (+ ready 45)) (Some free) None)))

(fn proofer-cost ((kwh : Decimal.micros) (tariff : Decimal.ticks)) : Decimal.cents
  (Decimal.notional kwh tariff))

(fn shown-flour ((s : string)) : string
  (match (Decimal.parse-ticks? s)
    ((Some w) (Decimal.to-string-ticks w))
    (None "refused")))

(fn shown-hours ((s : string)) : string
  (match (Decimal.parse-micros? s)
    ((Some h) (Decimal.to-string-micros h))
    (None "refused")))

(fn slot ((ready : minute) (free : minute)) : string
  (match (oven-slot ready free)
    ((Some v) (^ "bake at minute " (Int.to_string v)))
    (None "no slot")))

(fn parse-json ((s : string)) : Yojson.Safe.t
  (match (Yojson.Safe.from-string s)
    ((Ok j) j)
    ((Error _) (Yojson.Safe.make Yojson.Safe.Null))))

(fn decoded ((s : string)) : string
  (match (batch-of-yojson (parse-json s))
    ((Ok b) (show-batch b))
    ((Error (Json_error m)) (^ "Error: " m))))

(fn main ((env : Eio.env)) : unit
  (let ((b {flour 12500 hydration 7000 hours 1500000}))
    (Eio.Flow.copy_string
      (^ (String.concat "\n"
           [(show-batch b)
            (Decimal.format (water-for (. b flour) (. b hydration)) 4)
            (shown-hours "1.5")
            (shown-flour "1.25001")
            (shown-flour "0.6")
            (Int.to_string (ready-at 390 90))
            (slot 480 450)
            (slot 480 525)
            (slot 480 526)
            (Decimal.to-string-cents (proofer-cost 1800000 2750))
            (Yojson.Safe.to-string (batch-to-yojson b))
            (decoded "{\"flour\":\"0.6000\",\"hydration\":\"0.75\",\"hours\":\"2\"}")
            (decoded "{\"flour\":\"0.60001\",\"hydration\":\"0.75\",\"hours\":\"2\"}")])
         "\n")
      (Eio.Stdenv.stdout env))))

(test "an hour and a half of proof parses exactly"
  (= (Decimal.parse-micros? "1.5") (Some 1500000)))

(test "ready-at reaches the last minute of the week"
  (= (ready-at 10000 80) 10080))

(test "water-for at full hydration is the flour weight"
  (= (water-for 6000 10000) 6000))
