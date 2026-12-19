(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))
(fn f ((r : (maker (ref int)))) : unit (let (({mk} r)) (let ((c (mk (ref 0)))) ())))
