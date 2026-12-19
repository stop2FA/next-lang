(fn h ((l : (list int))) : int
  (requires (forall ((x : string)) l (> (String.length x) 0)))
  0)
