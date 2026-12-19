(module S (fn get ((x : string)) : int (+ (String.length x) 100)))
(open S)
(fn use ((x : string)) : int (late x))
(fn late ((x : string)) : int (get x))
(fn main ((env : Eio.env)) : unit
  (Eio.Flow.copy_string (^ (Int.to_string (use "a")) "\n") (Eio.Stdenv.stdout env)))
