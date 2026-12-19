(type germination
  (| (Sown (key "sown")) (Pricked-out (key "pricked_out")) (Sprouted (key "sprouted"))
     (Dormant (key "dormant")) (Composted (key "composted")))
  (derive yojson sexp gen eq))

(fn j ((s : string)) : Yojson.Safe.t (Yojson.Safe.make (Yojson.Safe.String s)))

(test "sexp encodes and decodes a key"
  (match (germination-to-sexp Pricked-out)
    ((Sexp.Atom a)
     (if (= a "pricked_out")
       (match (germination-of-sexp (Sexp.Atom "pricked_out")) ((Ok Pricked-out) true) (_ false))
       false))
    (_ false)))

(test "yojson decodes a key" (match (germination-of-yojson (j "dormant")) ((Ok Dormant) true) (_ false)))

(test "yojson: the constructor name is not a tag once keyed"
  (match (germination-of-yojson (j "Pricked-out"))
    ((Error (Json_error m)) (= m "germination: unknown constructor Pricked-out"))
    (_ false)))

(test "encode: a keyed nullary constructor is its bare key"
  (= (Yojson.Safe.to-string (germination-to-yojson Composted)) "\"composted\""))

(property "germination round trip through JSON text" ((g gen-germination))
  (match (Yojson.Safe.from-string (Yojson.Safe.to-string (germination-to-yojson g)))
    ((Ok x) (match (germination-of-yojson x) ((Ok h) (equal-germination g h)) ((Error _) false)))
    ((Error _) false)))
(property "germination round trip, sexp" ((g gen-germination))
  (match (germination-of-sexp (germination-to-sexp g)) ((Ok h) (equal-germination g h)) ((Error _) false)))
(property "germination round trip, yojson" ((g gen-germination))
  (match (germination-of-yojson (germination-to-yojson g)) ((Ok h) (equal-germination g h)) ((Error _) false)))
