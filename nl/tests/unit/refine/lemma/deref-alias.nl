(val gref : (ref int) (ref 0))
(lemma peek ((n : int)) (ensures true) (let ((r gref)) (let ((v (deref r))) ())))
