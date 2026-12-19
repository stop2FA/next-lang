(sig M
  (type outcome (| (Output string) (Rejected (record (stdout : string) (stderr : string))) (Unavailable string)))
  (val show : (-> outcome string))
  (val reject : (-> string string outcome)))

(type outcome (| (Output string) (Rejected (record (stdout : string) (stderr : string))) (Unavailable string)))

(fn show ((o : outcome)) : string
  (match o
    ((Output s) s)
    ((Rejected {stdout stderr}) (String.concat "" [stdout stderr]))
    ((Unavailable p) p)))

(fn reject ((out : string) (err : string)) : outcome
  (Rejected {stderr (String.concat "" [err "!"]) stdout (String.concat "" [out "?"])}))
