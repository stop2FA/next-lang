(type instr (| (Push int) Add Mul Dup Pop))

(fn exec ((is : (list instr)) (st : (list int))) : (result (list int) string)
  (match is
    ([] (Ok st))
    ((:: i rest)
      (match i
        ((Push n) (exec rest (:: n st)))
        (Add
          (match st
            ((:: a (:: b t)) (exec rest (:: (+ a b) t)))
            (_ (Error "underflow"))))
        (Mul
          (match st
            ((:: a (:: b t)) (exec rest (:: (* a b) t)))
            (_ (Error "underflow"))))
        (Dup
          (match st
            ((:: a t) (exec rest (:: a (:: a t))))
            (_ (Error "underflow"))))
        (Pop
          (match st
            ((:: _ t) (exec rest t))
            (_ (Error "underflow"))))))))

(fn run ((is : (list instr))) : (result (list int) string)
  (exec is []))
