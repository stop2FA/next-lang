(fn trimmed-length ((s : string)) : int
  (-> s String.trim String.length))

(fn bump ((n : int)) : int
  (-> n (+ 1) (* 2)))
