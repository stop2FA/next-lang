(type (nelist a)
  {l : (list a) | (> (len l) 0)})

(fn head! ((l : (nelist a))) : a
  (match l
    ((:: h _) h)
    ([] (unreachable))))

(test "head! of one element" (= (head! [1]) 1))

(test "head! of several" (= (head! ["a" "b" "c"]) "a"))

(test "head! of nested lists" (= (head! [[] [1]]) []))
