(sig T (val nel : (-> int (option (Nel.t int)))))
(module Nel (type (t a) (| (One a))) (fn one ((x : a)) : (t a) (One x)))
(fn nel ((x : int)) : (option (Nel.t int)) (Some (Nel.one x)))
