(module M
  (sig
    (type u)
    (type (t a) (gadt (C ((x : u)) (t u)) (D ((b : bool)) (t bool))))
    (val mk : (-> int u)))
  (type u int)
  (type (t a) (gadt (C ((x : u)) (t u)) (D ((b : bool)) (t bool))))
  (fn mk ((n : int)) : u n))

(fn f ((e : (M.t a))) : int (match e ((M.C _) 1) ((M.D _) 2)))

(fn g ((e : (M.t M.u))) : int (match e ((M.C _) 1) (_ 2)))

(val v : int (+ (+ (f (M.C (M.mk 1))) (f (M.D true))) (g (M.C (M.mk 2)))))
