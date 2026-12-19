(type minute
  {m : int | (and (<= 0 m) (<= m 10080))})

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

(test "seventy per cent water on 1.25 kg of flour is 0.875 kg" (= (water-for 12500 7000) 8750))

(test "a dough mixed at 06:30 with a 90-minute rest is ready at 08:00" (= (ready-at 390 90) 480))

(test "a flour weight with five fraction digits is refused"
  (= (Decimal.parse-ticks? "1.25001") None))

(test "a dough held 30 minutes for the oven" (= (oven-slot 480 510) (Some 510)))

(test "an oven already free bakes the dough when it is ready" (= (oven-slot 480 450) (Some 480)))

(test "1.8 kWh at 0.2750 a kWh costs 0.49"
  (= (Decimal.to-string-cents (proofer-cost 1800000 2750)) "0.49"))

(test "past 45 minutes of overproof there is no slot" (= (oven-slot 480 526) None))
