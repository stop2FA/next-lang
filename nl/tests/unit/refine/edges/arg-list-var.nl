(type pos {v : int | (> v 0)})
(fn use ((l : (list (-> (x : int) pos)))) : int (match l ((:: g _) (/ 10 (g 5))) ([] 1)))
(fn main ((h : (-> (x : int) int))) : int (use [h]))
(test "t" (= (main (lambda ((x : int)) 0)) 1))
