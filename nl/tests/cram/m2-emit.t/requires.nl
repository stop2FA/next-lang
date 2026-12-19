(require yojson)

(fn pos-sub ((a : int) (b : int)) : int
  (requires (>= a b))
  (- a b))
