(import P (ocaml "paid_stub.nli"))
(fn f ((s : string)) : (result string string)
  (P.chat ~quota:(Quota.make ~limit:5) s))
