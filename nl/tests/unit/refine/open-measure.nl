(module M
  (type t (record (n : int)))
  (measure size ((x : t)) : int (match x ({n} n))))
(open M)
(type box (| (B t)))
(measure bsize ((b : box)) : int (match b ((B x) (size x))))
(fn f ((x : t)) : unit
  (let ((b (B x)))
    (assert (= (bsize b) (size x)))))
