(type plain (| (Unknown int) A) (derive yojson))

(fn j ((s : string)) : Yojson.Safe.t (Yojson.Safe.make (Yojson.Safe.String s)))

(test "(Unknown int) is an ordinary constructor"
  (match (plain-of-yojson (Yojson.Safe.make (Yojson.Safe.List [(j "Unknown") (Yojson.Safe.make (Yojson.Safe.Int 2))])))
    ((Ok (Unknown 2)) true) (_ false)))
(test "an unknown tag is an error"
  (match (plain-of-yojson (Yojson.Safe.make (Yojson.Safe.List [(j "composted")])))
    ((Error (Json_error m)) (= m "plain: unknown constructor composted")) (_ false)))
(test "a bare string is not a tag here"
  (match (plain-of-yojson (j "composted")) ((Error (Json_error m)) (= m "plain: expected constructor")) (_ false)))
