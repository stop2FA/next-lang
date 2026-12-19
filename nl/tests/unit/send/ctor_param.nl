(type (mb a) (| (MB (-> (sendable a) (atomic a)))))
(fn f ((b : (mb (ref int)))) : unit (match b ((MB m) (let ((c (m (ref 0)))) ()))))
