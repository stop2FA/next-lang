(val fl : (Eio.Flight.t string int string) (Eio.Flight.make ~cap:8 ()))
(fn f ((now : Bounded.stamp)) : (result int string)
  (Eio.Flight.get fl ~now "a" (lambda (()) (Eio.Flight.get fl ~now "b" (lambda (()) (Ok 1))))))
