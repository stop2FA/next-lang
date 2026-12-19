(fn scale ((n : int)) : int
  (do (assume (> n 0)) (/ 100 n)))

(fn first ((a : (array int)) (l : (list int))) : int
  (if (> (Array.length a) 1) (+ (Array.get! a 0) (+ (Array.get! a 1) (List.length l))) 0))
