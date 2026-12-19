(module S (fn get ((x : string)) : int (String.length x)))
(fn use ((x : string)) : int (late x))
(open S)
(fn late ((x : string)) : int (get x))
