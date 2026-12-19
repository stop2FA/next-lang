(fn parse_seg ((seg : string)) : (result (tuple string string) string)
  (match (String.split_on_char '=' seg)
    ([k v] (Ok (tuple k v)))
    (_ (Error seg))))

(fn parse_all ((segs : (list string))) : (result (list (tuple string string)) string)
  (match segs
    ([] (Ok []))
    ((:: h t)
      (let? ((p (parse_seg h))
             (rest (parse_all t)))
        (Ok (:: p rest))))))

(fn parse_kv ((s : string)) : (result (list (tuple string string)) string)
  (if (= (String.length s) 0)
      (Ok [])
      (parse_all (String.split_on_char ';' s))))
