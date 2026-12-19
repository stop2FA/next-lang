(fn sum-from ((v : (array int)) (i : {i : int | (and (<= 0 i) (<= i (alen v)))})) : int
  (decreases (- (alen v) i))
  (if (= i (Array.length v))
      0
      (+ (Array.get! v i) (sum-from v (+ i 1)))))

(measure sum-of ((l : (list int))) : int
  (match l ([] 0) ((:: h t) (+ h (sum-of t)))))

(type (nelist a) {l : (list a) | (> (len l) 0)})

(fn mean ((xs : (nelist int))) : int
  (let ((s (sum-of xs)) (n (List.length xs)))
    (/ s n)))

(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string
    (String.concat "\n" [(Int.to_string (sum-from (Array.of_list [1 2 3 4]) 1)) (Int.to_string (mean [2 4 9])) ""])
    (Eio.Stdenv.stdout env)))
