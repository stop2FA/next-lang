(fn tick ((n : int)) : int (partial "event loop") n)
(fn f ((n : int)) : int (requires (> (tick n) 0)) n)
