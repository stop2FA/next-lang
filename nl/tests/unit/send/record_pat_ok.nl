(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))
(fn f ((u : unit)) : unit (let ((r {mk Atomic.make})) (match r ({mk} (let ((c (mk 0))) ())))))
