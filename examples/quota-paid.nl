(import Paid (ocaml "nli/paid_stub.nli"))

(fn main ((env : Eio.env)) : unit
  (let ((q (Quota.make ~limit: 7))
        (out (Eio.Stdenv.stdout env))
        (show
          (lambda ((r : (result string string)))
            (match r
              ((Ok s) (^ "ok " s))
              ((Error e) (^ "error " e))))))
    (let ((line
            (lambda ((q : Quota.t) (t : string))
              (^ t (^ " remaining " (^ (Int.to_string (Quota.remaining q)) "\n")))))
          (a (line q (show (Paid.chat ~quota: q "a"))))
          (b (line q (show (Paid.chat ~quota: q "b"))))
          (c (line q (show (Paid.chat ~quota: q "c"))))
          (_ (Quota.reset q))
          (d (line q (show (Paid.chat ~quota: q "d")))))
      (Eio.Flow.copy_string (^ a (^ b (^ c d))) out))))
