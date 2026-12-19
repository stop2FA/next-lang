(type tray
  (| (Sown (key "sown")) (Pricked-out (key "pricked_out")) (Sprouted int (key "sprouted")) (Unknown string))
  (derive yojson sexp eq))

(fn j ((s : string)) : Yojson.Safe.t (Yojson.Safe.make (Yojson.Safe.String s)))

(test "unknown arm, yojson" (match (tray-of-yojson (j "composted")) ((Ok (Unknown t)) (= t "composted")) (_ false)))
(test "unknown arm, yojson, still decodes keys" (match (tray-of-yojson (j "pricked_out")) ((Ok Pricked-out) true) (_ false)))
(test "unknown arm, yojson, tagged list"
  (match (tray-of-yojson (Yojson.Safe.make (Yojson.Safe.List [(j "sprouted") (Yojson.Safe.make (Yojson.Safe.Int 3))])))
    ((Ok (Sprouted 3)) true) (_ false)))
(test "unknown arm encodes the carried string" (= (Yojson.Safe.to-string (tray-to-yojson (Unknown "composted"))) "\"composted\""))
(test "a payload constructor as a bare string is an error"
  (match (tray-of-yojson (j "sprouted")) ((Error (Json_error m)) (= m "tray: wrong number of arguments for Sprouted")) (_ false)))
(test "a non-string tag is not caught"
  (match (tray-of-yojson (Yojson.Safe.make (Yojson.Safe.Int 1))) ((Error (Json_error m)) (= m "tray: expected constructor")) (_ false)))
(test "unknown arm, sexp" (match (tray-of-sexp (Sexp.Atom "composted")) ((Ok (Unknown t)) (= t "composted")) (_ false)))
(test "unknown arm, sexp, list" (match (tray-of-sexp (Sexp.List [(Sexp.Atom "sprouted") (Sexp.Atom "4")])) ((Ok (Sprouted 4)) true) (_ false)))
(test "unknown arm encodes, sexp" (match (tray-to-sexp (Unknown "composted")) ((Sexp.Atom a) (= a "composted")) (_ false)))
(test "round trip of the arm" (match (tray-of-yojson (tray-to-yojson (Unknown "x_y"))) ((Ok u) (equal-tray u (Unknown "x_y"))) ((Error _) false)))
(test "keyed payload constructor round trips, yojson"
  (= (Yojson.Safe.to-string (tray-to-yojson (Sprouted 3))) "[\"sprouted\",3]"))
(test "keyed payload constructor decodes back, yojson"
  (match (tray-of-yojson (tray-to-yojson (Sprouted 3))) ((Ok (Sprouted 3)) true) (_ false)))
(test "keyed payload constructor round trips, sexp"
  (match (tray-of-sexp (tray-to-sexp (Sprouted 3))) ((Ok (Sprouted 3)) true) (_ false)))
(test "keyed payload constructor encodes under its key, sexp"
  (match (tray-to-sexp (Sprouted 3)) ((Sexp.List [(Sexp.Atom t) (Sexp.Atom n)]) (if (= t "sprouted") (= n "3") false)) (_ false)))
