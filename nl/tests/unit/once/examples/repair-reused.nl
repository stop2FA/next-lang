(fn reserve-then-withdraw ((cfg : Parts.cfg) (c : Bike.consent)) : string
  (^ (settle cfg (Bike.reserve cfg c)) (Bike.withdraw c)))
