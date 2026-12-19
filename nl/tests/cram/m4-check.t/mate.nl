(fn loop ((n : int)) : int (partial "event loop") (step n))

(fn step ((n : int)) : int (loop n))
