(type (maker a) (record (mk : (-> (sendable a) (atomic a)))))
(fn f ((r : (maker (ref int)))) : unit (match r ({mk} (let ((c (mk (ref 0)))) ()))))
