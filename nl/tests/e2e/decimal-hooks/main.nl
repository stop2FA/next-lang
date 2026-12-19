(type sample (record (mass : Decimal.micros) (rate : Decimal.ticks)) (derive show eq compare hash yojson sexp))

(fn parse ((s : string)) : Yojson.Safe.t
  (match (Yojson.Safe.from-string s)
    ((Ok j) j)
    ((Error _) (Yojson.Safe.make Yojson.Safe.Null))))

(fn dec ((s : string)) : string
  (match (sample-of-yojson (parse s))
    ((Ok l) (String.concat " " [(show-sample l) (Int.to_string (. l mass)) (Int.to_string (. l rate))]))
    ((Error (Json_error m)) (^ "Error: " m))))

(fn b ((x : bool)) : string (Bool.to-string x))

(fn main ((env : Eio.env)) : unit
  (let ((l {mass 500000 rate 234500}))
    (Eio.Flow.copy_string
      (^ (String.concat "\n"
           [(show-sample l)
            (Yojson.Safe.to-string (sample-to-yojson l))
            (dec "{\"mass\":\"0.500000\",\"rate\":\"23.4500\"}")
            (dec "{\"mass\":12,\"rate\":0.1}")
            (dec "{\"mass\":1.005,\"rate\":1}")
            (dec "{\"mass\":\"0.0000001\",\"rate\":1}")
            (dec "{\"mass\":null,\"rate\":1}")
            (dec "{\"mass\":-1,\"rate\":1}")
            (match (sample-of-sexp (Sexp.List [(Sexp.List [(Sexp.Atom "mass") (Sexp.Atom "1.5")]) (Sexp.List [(Sexp.Atom "rate") (Sexp.Atom "2")])]))
              ((Ok x) (show-sample x))
              ((Error (Sexp_error m)) m))
            (Sexp.to-string (sample-to-sexp l))
            (b (equal-sample l {mass 500000 rate 234500}))
            (Int.to_string (compare-sample l {mass 500001 rate 0}))])
         "\n")
      (Eio.Stdenv.stdout env))))
