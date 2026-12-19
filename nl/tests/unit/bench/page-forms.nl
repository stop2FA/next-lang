(fn both ((a : bool) (b : bool)) : bool (and a b))
(fn either ((a : bool) (b : bool)) : bool (or a b))
(fn negate ((a : bool)) : bool (not a))

(fn cons-int ((x : int) (xs : (list int))) : (list int) (:: x xs))
(fn append-int ((xs : (list int)) (ys : (list int))) : (list int) (@ xs ys))
(fn pair-up ((a : int) (b : string)) : (tuple int string) (tuple a b))

(type point (record (x : int) (y : int)))
(fn make-point ((a : int)) : point {x a y 2})
(fn move-point ((p : point)) : point {p with x 3})
(fn point-x ((p : point)) : int (. p x))

(fn sorted ((l : (list int))) : (list int) (List.stable_sort compare l))
(fn doubled ((l : (list int))) : (list int) (List.map (lambda ((x : int)) (* x 2)) l))
(fn len-of ((s : string)) : int (String.length s))
(fn show-int ((n : int)) : string (Int.to_string n))
(fn bump ((o : (option int))) : (option int) (Option.map (lambda ((x : int)) (+ x 1)) o))

(fn first? ((l : (list int))) : (option int) (List.hd? l))
(fn chr? ((n : int)) : (option char) (Char.chr? n))

(fn join ((l : (list string))) : string (^ (String.concat "," l) "!"))
(fn up ((s : string)) : string (String.map (lambda ((c : char)) c) s))
(fn chars ((s : string)) : (list char) (String.to_list s))
(fn unchars ((l : (list char))) : string (String.of_list l))

(val arr : (array int) (Array.of_list [1 2]))
(fn filled ((n : int)) : (array int) (Array.make n 0))
(fn at? ((a : (array int)) (i : int)) : (option int) (Array.get? a i))
(fn size-of ((a : (array int))) : int (Array.length a))

(fn quotient ((a : int) (b : int)) : (option int) (div? a b))

(fn checked-len ((l : (list int))) : int
  (do (assert (>= (len l) 0)) (List.length l)))

(fn count-down ((n : {n : int | (>= n 0)}) (fuel : {fuel : int | (>= fuel 0)})) : int
  (decreases fuel)
  (if (= fuel 0) n (count-down n (- fuel 1))))
