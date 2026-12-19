(type counter (record (mutable count : int)))

(fn bump! ((r : counter)) : int
  (do (set! (. r count) (+ (. r count) 1)) (. r count)))

(fn both ((r : counter)) : (tuple int int) (tuple (bump! r) (. r count)))
