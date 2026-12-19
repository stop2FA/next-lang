(type (mb a) (| (MB (-> (sendable a) (atomic a)))))
(fn f ((u : unit)) : unit (let ((b (MB Atomic.make))) (match b ((MB m) (let ((c (m 0))) ())))))
