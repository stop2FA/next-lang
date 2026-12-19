(fn stamp ((here : (Tz.t Tz.local)) (i : Instant.t)) : string
  (Datetime.to-basic (Datetime.in-zone here i)))
