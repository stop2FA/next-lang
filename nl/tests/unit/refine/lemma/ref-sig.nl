(val zero : int 0)
(sig S (val fs : (list (-> int int))))
(functor F ((B : S)) (lemma bad ((n : int)) (ensures true) (let ((k (List.fold_right Option.map B.fs (Some 0)))) ())))
