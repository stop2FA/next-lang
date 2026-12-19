(type (nelist a) {l : (list a) | (> (len l) 0)})

(fn head! ((l : (nelist a))) : a
  (match l
    ((:: h _) h)
    ([] (unreachable))))
