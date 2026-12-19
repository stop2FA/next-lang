(module Nel
  (sig
    (type (t a))
    (val make : (-> (list a) (option (t a))))
    (val head : (-> (t a) a))
    (val to_list : (-> (t a) (list a))))
  (type (t a) (record (hd : a) (tl : (list a))))
  (fn make ((l : (list a))) : (option (t a))
    (match l
      ([] None)
      ((:: h rest) (Some {hd h tl rest}))))
  (fn head ((n : (t a))) : a
    (. n hd))
  (fn to_list ((n : (t a))) : (list a)
    (:: (. n hd) (. n tl))))
